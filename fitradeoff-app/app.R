library(shiny)
library(ggplot2)
library(gridExtra)

# -----------------------------
# Helper functions
# -----------------------------

fmt_num <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("—")
  sprintf("%.2f", x)
}

# -----------------------------
# UI
# -----------------------------

ui <- fluidPage(
  shinyjs::useShinyjs(),
  titlePanel("FITradeoff Intracriteria Elicitation"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Criterion Setup"),
      
      textInput("crit_name", "Criterion Name:", value = "Accuracy"),
      
      selectInput("utility_type", "Utility function type:",
                  choices = c("Continuous increasing", "Continuous decreasing")),
      
      numericInput("low_val", "Lowest attribute value:", value = 80),
      numericInput("high_val", "Highest attribute value:", value = 100),
      
      actionButton("start_elicitation", "Start Elicitation", class = "btn-warning"),
      hr(),
      
      uiOutput("status_text_ui"),
      hr(),
      
      actionButton("reset_elicitation", "Reset Elicitation", class = "btn-danger")
    ),
    
    mainPanel(
      # Question, interval diagram and answer area moved here (above the plot)
      wellPanel(
        uiOutput("question_ui"),
        plotOutput("interval_graphic", height = "160px"),
        uiOutput("elicitation_ui")
      ),
      
      h4("Utility Function"),
      plotOutput("value_plot", height = "350px"),
      br(),
      h5("Five-Point Summary"),
      tableOutput("points_table"),
      br(),
      h5("Elicitation Log"),
      verbatimTextOutput("elicitation_log")
    )
  )
)

# -----------------------------
# Server
# -----------------------------

server <- function(input, output, session) {
  
  # ---------- Single-criterion state ----------
  state <- reactiveValues(
    initialized = FALSE,
    crit_name = "",
    utility_type = "Continuous increasing",
    x0 = NA_real_,
    x_star = NA_real_,
    R = NA_real_,
    stage = "x0.5",
    is_done = FALSE,
    # Active bracket (used for SR/CCA/CCB math)
    x_lo = NA_real_,
    x_up = NA_real_,
    x_R = NA_real_,
    # Stage anchors (fixed, used only for display)
    stage_lo = NA_real_,
    stage_up = NA_real_,
    answers_history = character(0),
    x05 = NA_real_,
    x025 = NA_real_,
    x075 = NA_real_,
    x05_source = NA_character_,
    x025_source = NA_character_,
    x075_source = NA_character_,
    log_messages = character(0)
  )
  
  add_log <- function(msg) {
    timestamp <- format(Sys.time(), "%H:%M:%S")
    state$log_messages <- c(state$log_messages, paste0("[", timestamp, "] ", msg))
    if (length(state$log_messages) > 50) {
      state$log_messages <- tail(state$log_messages, 50)
    }
  }
  
  initialize_elicitation <- function() {
    state$crit_name <- input$crit_name
    state$utility_type <- input$utility_type
    
    # Direction mapping – updated strings
    if (state$utility_type == "Continuous increasing") {
      state$x0 <- input$low_val      # worst = lowest
      state$x_star <- input$high_val  # best = highest
    } else { # "Continuous decreasing"
      state$x0 <- input$high_val      # worst = highest
      state$x_star <- input$low_val   # best = lowest
    }
    state$R <- abs(state$x_star - state$x0)
    
    state$stage <- "x0.5"
    state$is_done <- FALSE
    state$answers_history <- character(0)
    state$x05 <- NA_real_
    state$x025 <- NA_real_
    state$x075 <- NA_real_
    state$x05_source <- NA_character_
    state$x025_source <- NA_character_
    state$x075_source <- NA_character_
    state$log_messages <- character(0)
    
    # Active bracket
    state$x_lo <- state$x0
    state$x_up <- state$x_star
    state$x_R <- (state$x_lo + state$x_up) / 2
    
    # Stage anchors (fixed for display)
    state$stage_lo <- state$x0
    state$stage_up <- state$x_star
    
    state$initialized <- TRUE
    
    add_log(paste("Starting elicitation for criterion:", state$crit_name))
    add_log(paste("Type:", state$utility_type, "| Range:", fmt_num(state$x0), "to", fmt_num(state$x_star)))
    
    shinyjs::disable("start_elicitation")
    shinyjs::disable("crit_name")
    shinyjs::disable("utility_type")
    shinyjs::disable("low_val")
    shinyjs::disable("high_val")
  }
  
  observeEvent(input$start_elicitation, {
    initialize_elicitation()
  })
  
  # ---------- Reset button ----------
  observeEvent(input$reset_elicitation, {
    # Reset all state variables
    state$initialized <- FALSE
    state$crit_name <- ""
    state$utility_type <- "Continuous increasing"
    state$x0 <- NA_real_
    state$x_star <- NA_real_
    state$R <- NA_real_
    state$stage <- "x0.5"
    state$is_done <- FALSE
    state$x_lo <- NA_real_
    state$x_up <- NA_real_
    state$x_R <- NA_real_
    state$stage_lo <- NA_real_
    state$stage_up <- NA_real_
    state$answers_history <- character(0)
    state$x05 <- NA_real_
    state$x025 <- NA_real_
    state$x075 <- NA_real_
    state$x05_source <- NA_character_
    state$x025_source <- NA_character_
    state$x075_source <- NA_character_
    state$log_messages <- character(0)
    
    # Re-enable inputs
    shinyjs::enable("start_elicitation")
    shinyjs::enable("crit_name")
    shinyjs::enable("utility_type")
    shinyjs::enable("low_val")
    shinyjs::enable("high_val")
    
    # Clear radio button
    updateRadioButtons(session, "preference", selected = character(0))
  })
  
  # ---------- Helper functions for elicitation logic ----------
  sr_met <- function(lo, up, x0, x_star) {
    R <- abs(x_star - x0)
    if (R == 0) return(TRUE)
    abs(up - lo) <= 0.15 * R
  }
  
  needs_cca <- function(x0, x05, x_star) {
    if (any(is.na(c(x0, x05, x_star)))) return(FALSE)
    abs(x05 - x0) > 0.20 * abs(x_star - x0)
  }
  
  needs_ccb <- function(x0, x05, x_star) {
    if (any(is.na(c(x0, x05, x_star)))) return(FALSE)
    abs(x_star - x05) > 0.20 * abs(x_star - x0)
  }
  
  # ---------- Question text output ----------
  output$question_ui <- renderUI({
    if (!state$initialized || state$is_done) return(NULL)
    safe_fmt <- function(x) {
      if (is.na(x)) return("—")
      fmt_num(x)
    }
    # Use stage anchors for display
    lo <- state$stage_lo
    up <- state$stage_up
    mid <- state$x_R
    
    if (state$stage == "x0.5") {
      qtext <- paste0("Considering criterion '", state$crit_name, "', comparing ILO = [", safe_fmt(lo), ", ", safe_fmt(mid),
                      "] and IUP = [", safe_fmt(mid), ", ", safe_fmt(up), "], ",
                      "what brings a greater increase in value: from ", safe_fmt(lo), " to ", safe_fmt(mid),
                      " or from ", safe_fmt(mid), " to ", safe_fmt(up), "?")
    } else if (state$stage == "x0.25") {
      qtext <- paste0("Now focus on Interval A [", safe_fmt(lo), ", ", safe_fmt(mid), "]. ",
                      "Which increment brings a greater increase: from ", safe_fmt(lo), " to ", safe_fmt(mid),
                      " or from ", safe_fmt(mid), " to ", safe_fmt(up), "?")
    } else if (state$stage == "x0.75") {
      qtext <- paste0("Now focus on Interval B [", safe_fmt(lo), ", ", safe_fmt(mid), "]. ",
                      "Which increment brings a greater increase: from ", safe_fmt(lo), " to ", safe_fmt(mid),
                      " or from ", safe_fmt(mid), " to ", safe_fmt(up), "?")
    } else {
      qtext <- "Comparing intervals..."
    }
    h5(qtext, style = "font-size: 14px;")
  })
  
  # ---------- Stage‑anchored interval graphic ----------
  output$interval_graphic <- renderPlot({
    req(state$initialized, !state$is_done)
    req(!any(is.na(c(state$stage_lo, state$x_R, state$stage_up))))
    
    min_v <- state$stage_lo
    mid_v <- state$x_R
    max_v <- state$stage_up
    global_range <- abs(max_v - min_v)
    gap <- global_range * 0.005
    padding <- global_range * 0.05
    
    # Data for the two coloured intervals (ILO & IUP)
    interval_df <- data.frame(
      xmin = c(min_v, mid_v + gap),
      xmax = c(mid_v - gap, max_v),
      ymin = 0.3,
      ymax = 0.7,
      interval = c("ILO (Lower)", "IUP (Upper)"),
      stringsAsFactors = FALSE
    )
    
    ggplot() +
      # Background grey track
      geom_rect(aes(xmin = min_v, xmax = max_v, ymin = 0.3, ymax = 0.7),
                fill = "#EAEAEA", color = "#CCCCCC", linetype = "dashed", size = 0.3) +
      # Coloured intervals
      geom_rect(data = interval_df,
                aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = interval),
                color = "#333333", size = 0.5) +
      scale_fill_manual(name = NULL,
                        values = c("ILO (Lower)" = "#F8766D", "IUP (Upper)" = "#00BFC4")) +
      # Visual split notch
      geom_polygon(aes(x = c(mid_v - gap * 3, mid_v - gap, mid_v - gap * 3),
                       y = c(0.4, 0.5, 0.6)),
                   fill = "#FFFFFF", color = "#333333", size = 0.3) +
      geom_vline(xintercept = c(min_v, max_v), color = "#999999", size = 0.8) +
      scale_x_continuous(breaks = c(min_v, mid_v, max_v),
                         limits = c(min_v - padding, max_v + padding)) +
      scale_y_continuous(limits = c(0, 1)) +
      theme_minimal() +
      theme(
        axis.title = element_blank(),
        axis.text.y = element_blank(),
        panel.grid = element_blank(),
        axis.line.x = element_line(color = "#666666"),
        axis.ticks.x = element_line(color = "#666666"),
        axis.text.x = element_text(size = 11, color = "#111111", face = "bold"),
        legend.position = "bottom",
        legend.direction = "horizontal",
        legend.key.size = unit(0.6, "lines"),
        legend.text = element_text(size = 9),
        legend.margin = margin(0, 0, 0, 0),
        legend.box.margin = margin(0, 0, 0, 0)
      )
  })
  
  # ---------- Elicitation UI (radio buttons + submit) ----------
  output$elicitation_ui <- renderUI({
    if (!state$initialized) {
      return(p("Click 'Start Elicitation' to begin."))
    }
    if (state$is_done) {
      return(
        div(
          h4(strong("✅ Elicitation completed!"), style = "color: green;"),
          p("You can now review the results below.")
        )
      )
    }
    tagList(
      radioButtons("preference", "Choose one:",
                   choices = list("Lower interval (ILO)" = "ILO",
                                  "Upper interval (IUP)" = "IUP",
                                  "Indifferent (IIND)" = "IIND"),
                   selected = character(0)),
      actionButton("submit_pref", "Submit preference", class = "btn-primary"),
      p(tags$small(paste("Question", length(state$answers_history) + 1,
                         "| Active span:", fmt_num(abs(state$x_up - state$x_lo)))))
    )
  })
  
  # ---------- Submit preference ----------
  observeEvent(input$submit_pref, {
    req(state$initialized, !state$is_done, input$preference)
    pref <- input$preference
    pref_label <- switch(pref, "ILO" = "Lower", "IUP" = "Upper", "IIND" = "Indifferent")
    
    state$answers_history <- c(state$answers_history, pref)
    add_log(paste("Stage", state$stage, ": Chose", pref_label))
    
    old_x_R <- state$x_R
    
    # Update the active bracket (for math) – x_lo/x_up move
    if (pref == "ILO") {
      state$x_up <- state$x_R
    } else if (pref == "IUP") {
      state$x_lo <- state$x_R
    }
    
    # Recompute the divider from the active bracket
    if (pref != "IIND") {
      state$x_R <- (state$x_lo + state$x_up) / 2
    }
    
    current_sr <- sr_met(state$x_lo, state$x_up, state$x0, state$x_star)
    
    if (pref == "IIND" || current_sr) {
      if (state$stage == "x0.5") {
        if (length(state$answers_history) >= 1) {
          first_ans <- state$answers_history[1]
          last_ans <- state$answers_history[length(state$answers_history)]
          if (first_ans == last_ans && first_ans %in% c("ILO", "IUP")) {
            state$x05 <- if (first_ans == "ILO") state$x_up else state$x_lo
            state$x05_source <- "Interval limit (first/last answer rule)"
          } else {
            state$x05 <- state$x_R
            state$x05_source <- "Reference value (midpoint)"
          }
        } else {
          state$x05 <- state$x_R
          state$x05_source <- "Reference value"
        }
        add_log(paste("x0.5 =", fmt_num(state$x05)))
        
        # CCA check
        if (needs_cca(state$x0, state$x05, state$x_star)) {
          state$stage <- "x0.25"
          state$x_lo <- state$x0
          state$x_up <- state$x05
          state$x_R <- (state$x_lo + state$x_up) / 2
          state$stage_lo <- state$x0
          state$stage_up <- state$x05
          state$answers_history <- character(0)
          add_log("Entering x0.25 elicitation")
        } else {
          state$x025 <- NA_real_
          state$x025_source <- "Not elicited (linearity assumed, interval ≤20% R)"
          add_log("x0.25 not elicited (CCA satisfied)")
          if (needs_ccb(state$x0, state$x05, state$x_star)) {
            state$stage <- "x0.75"
            state$x_lo <- state$x05
            state$x_up <- state$x_star
            state$x_R <- (state$x_lo + state$x_up) / 2
            state$stage_lo <- state$x05
            state$stage_up <- state$x_star
            state$answers_history <- character(0)
            add_log("Entering x0.75 elicitation")
          } else {
            state$x075 <- NA_real_
            state$x075_source <- "Not elicited (linearity assumed, interval ≤20% R)"
            state$is_done <- TRUE
            add_log("x0.75 not elicited (CCB satisfied)")
            add_log("Criterion complete!")
          }
        }
      } else if (state$stage == "x0.25") {
        state$x025 <- state$x_R
        state$x025_source <- "Elicited"
        add_log(paste("x0.25 =", fmt_num(state$x025)))
        if (needs_ccb(state$x0, state$x05, state$x_star)) {
          state$stage <- "x0.75"
          state$x_lo <- state$x05
          state$x_up <- state$x_star
          state$x_R <- (state$x_lo + state$x_up) / 2
          state$stage_lo <- state$x05
          state$stage_up <- state$x_star
          state$answers_history <- character(0)
          add_log("Entering x0.75 elicitation")
        } else {
          state$x075 <- NA_real_
          state$x075_source <- "Not elicited (linearity assumed, interval ≤20% R)"
          state$is_done <- TRUE
          add_log("x0.75 not elicited (CCB satisfied)")
          add_log("Criterion complete!")
        }
      } else if (state$stage == "x0.75") {
        state$x075 <- state$x_R
        state$x075_source <- "Elicited"
        add_log(paste("x0.75 =", fmt_num(state$x075)))
        state$is_done <- TRUE
        add_log("Criterion complete!")
      }
    }
    
    updateRadioButtons(session, "preference", selected = character(0))
  })
  
  # ---------- Outputs ----------
  output$status_text_ui <- renderUI({
    if (!state$initialized) {
      return(p("Awaiting configuration..."))
    }
    if (state$is_done) {
      warning_msg <- NULL
      if (!is.na(state$x05) && state$R > 0) {
        if (state$x05 <= state$x0 + 0.05 * state$R) {
          warning_msg <- div(
            p(strong("⚠️ Important:"), "The midpoint x⁰·⁵ is very close to the worst value (", 
              fmt_num(state$x0), "). The DM has extremely concave preferences - even tiny improvements provide 50% of the total value.",
              style = "color: #d9534f; font-size: 13px; background-color: #fcf8e3; padding: 8px; border-radius: 4px; border-left: 4px solid #d9534f;")
          )
        } else if (state$x05 >= state$x_star - 0.05 * state$R) {
          warning_msg <- div(
            p(strong("⚠️ Important:"), "The midpoint x⁰·⁵ is very close to the best value (", 
              fmt_num(state$x_star), "). The DM has extremely convex preferences - only near-perfect performance is valued.",
              style = "color: #d9534f; font-size: 13px; background-color: #fcf8e3; padding: 8px; border-radius: 4px; border-left: 4px solid #d9534f;")
          )
        }
      }
      return(
        div(
          p(strong("✅ Elicitation completed!"), style = "color: green; font-size: 16px;"),
          p("Final points: ", 
            strong(paste(
              if(!is.na(state$x05)) paste("x⁰·⁵ =", fmt_num(state$x05)),
              if(!is.na(state$x025)) paste("x⁰·²⁵ =", fmt_num(state$x025)),
              if(!is.na(state$x075)) paste("x⁰·⁷⁵ =", fmt_num(state$x075)),
              sep = " | "
            ))
          ),
          if (!is.null(warning_msg)) warning_msg
        )
      )
    }
    
    # During elicitation
    warning_msg <- NULL
    if (!is.na(state$x_R) && state$R > 0 && length(state$answers_history) > 1) {
      if (state$x_R <= state$x0 + 0.05 * state$R) {
        warning_msg <- div(
          p(strong("⚠️ Warning:"), "Your preferences are leading to an extreme result. The reference value (", 
            fmt_num(state$x_R), ") is very close to the worst value (", fmt_num(state$x0), 
            "). This means you value even tiny improvements very highly.",
            style = "color: #d9534f; font-size: 13px; background-color: #fcf8e3; padding: 8px; border-radius: 4px; border-left: 4px solid #d9534f;")
        )
      } else if (state$x_R >= state$x_star - 0.05 * state$R) {
        warning_msg <- div(
          p(strong("⚠️ Warning:"), "Your preferences are leading to an extreme result. The reference value (", 
            fmt_num(state$x_R), ") is very close to the best value (", fmt_num(state$x_star), 
            "). This means only near-perfect performance is valued.",
            style = "color: #d9534f; font-size: 13px; background-color: #fcf8e3; padding: 8px; border-radius: 4px; border-left: 4px solid #d9534f;")
        )
      }
    }
    
    tagList(
      p(sprintf(
        "Stage: %s | Active bracket: [%s, %s] | Divider: %s | Questions: %d",
        state$stage,
        fmt_num(state$x_lo),
        fmt_num(state$x_up),
        fmt_num(state$x_R),
        length(state$answers_history)
      ), style = "font-size: 14px;"),
      if (!is.null(warning_msg)) warning_msg,
      if (length(state$answers_history) > 0 && state$R > 0) {
        p(sprintf(
          "Progress: %d%% of stopping rule | Active span: %s (target: %s)",
          min(100, round(100 * (1 - abs(state$x_up - state$x_lo) / (0.15 * state$R)), 0)),
          fmt_num(abs(state$x_up - state$x_lo)),
          fmt_num(0.15 * state$R)
        ), style = "font-size: 12px; color: #666;")
      }
    )
  })
  
  output$value_plot <- renderPlot({
    req(state$initialized)
    plot_df <- data.frame(
      x = c(state$x0, state$x025, state$x05, state$x075, state$x_star),
      v = c(0, 0.25, 0.50, 0.75, 1)
    )
    plot_df <- plot_df[!is.na(plot_df$x), ]
    if (nrow(plot_df) >= 2) {
      plot_df <- plot_df[order(plot_df$x), ]
      p <- ggplot(plot_df, aes(x, v)) +
        geom_point(size = 4, color = "darkred") +
        scale_y_continuous(limits = c(0,1), breaks = seq(0,1,0.25)) +
        labs(x = "Criterion value", y = "u(x)",
             title = paste("Utility function —", state$utility_type)) +
        theme_minimal()
      if (nrow(plot_df) >= 3) p <- p + geom_line(linewidth = 1.2, color = "darkblue")
      p + geom_text(aes(label = sprintf("u=%.2f\n(%.2f)", v, x)),
                    vjust = ifelse(plot_df$v < 0.5, -0.8, 1.3), size = 3)
    } else {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "Not enough points", size = 6, color = "gray50") +
        theme_void()
    }
  })
  
  output$points_table <- renderTable({
    req(state$initialized)
    data.frame(
      Point = c("x0 (Worst)", "x0.25", "x0.50", "x0.75", "x* (Best)"),
      Consequence = c(fmt_num(state$x0), fmt_num(state$x025), fmt_num(state$x05), fmt_num(state$x075), fmt_num(state$x_star)),
      "u(x)" = c("0.00", "0.25", "0.50", "0.75", "1.00"),
      Status = c("Fixed", state$x025_source, state$x05_source, state$x075_source, "Fixed"),
      stringsAsFactors = FALSE, check.names = FALSE
    )
  })
  
  output$elicitation_log <- renderText({
    paste(state$log_messages, collapse = "\n")
  })
  
}

shinyApp(ui = ui, server = server)