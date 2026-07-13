library(shiny)
library(shinydashboard)
library(lpSolve)
library(ggplot2)
library(shinyjqui)

# =========================================================================
# 1. APPLICATION USER INTERFACE (UI)
# =========================================================================
ui <- dashboardPage(
  dashboardHeader(title = "UTA Sensitivity Engine"),
  dashboardSidebar(
    sidebarMenu(id = "tabs",
                menuItem("1. Load Problem & Set Ranges", tabName = "perf_tab", icon = icon("table")),
                menuItem("2. Preference Elicitation", tabName = "pref_tab", icon = icon("exchange-alt")),
                menuItem("3. Marginal Utility Results", tabName = "results_tab", icon = icon("chart-line"))
    )
  ),
  dashboardBody(
    tabItems(
      # TAB 1: Problem definition -- either the built-in example or a user-uploaded CSV
      tabItem(tabName = "perf_tab",
              fluidRow(
                box(title = "1.1 Problem Source", width = 12, status = "primary",
                    radioButtons("data_source", "Choose the evaluation matrix to use:",
                                 choices = c("Use built-in example (Car Selection Problem)" = "example",
                                             "Upload my own problem (CSV file)" = "custom"),
                                 selected = "example"),
                    conditionalPanel(
                      condition = "input.data_source == 'custom'",
                      fileInput("custom_csv", "Upload evaluation matrix (CSV)",
                                accept = c(".csv")),
                      helpText("Expected format: first column 'Alternative' with the name of each ",
                               "alternative, followed by one numeric column per criterion. ",
                               "Example:"),
                      tags$pre("Alternative,Price,Fuel_Econ\nCar_A,22000,35\nCar_B,16000,42\n..."),
                      downloadButton("download_template", "Download CSV template")
                    ),
                    tableOutput("perf_table")
                )
              ),
              fluidRow(
                box(title = "1.2 Explicit Attribute Normalization Ranges [g_i^min, g_i^max]", width = 12, status = "warning",
                    p("Specify global boundaries prior to and independent of the specific alternatives, and whether each criterion is a cost (lower is better) or a benefit (higher is better). These act as the mathematical anchors for normalization:"),
                    uiOutput("range_inputs_ui")
                )
              )
      ),
      
      # TAB 2: Preference Elicitation (The Model's Core Decision Input)
      tabItem(tabName = "pref_tab",
              fluidRow(
                box(title = "Global Alternative Ranking Input", width = 12, status = "warning",
                    p("Drag and drop to arrange alternatives from Most Preferred (Top) to Least Preferred (Bottom). Attribute weights are derived entirely from this ordinal input structure:"),
                    uiOutput("ranking_ui"),
                    br(),
                    actionButton("run_sensitivity", "Execute Post-Ranking Stability Engine", class = "btn-primary btn-lg", icon = icon("play"))
                )
              )
      ),
      
      # TAB 3: Derived Utility Functions & Post-Optimal Polyhedron Stability Results
      tabItem(tabName = "results_tab",
              fluidRow(
                box(title = "UTA Polyhedron Weight Stability Bounds", width = 12, status = "success",
                    p("This table extracts the exact boundaries derived via mathematical Sub-LPs, plus the centroid solution averaged across the Phase 2 vertex points:"),
                    tableOutput("stability_table")
                )
              ),
              fluidRow(
                box(title = "Derived Marginal Utility Functions", width = 12, status = "info",
                    uiOutput("utility_plots_ui")
                )
              )
      )
    )
  )
)

# =========================================================================
# 2. APPLICATION BACKEND SERVER PROCESS
# =========================================================================
server <- function(input, output, session) {
  
  # --- 2.0. Built-in example dataset ---
  example_data <- data.frame(
    Alternative = c("Car_A", "Car_B", "Car_C", "Car_D", "Car_E"),
    Price = c(22000, 16000, 29000, 14000, 25000),
    Fuel_Econ = c(35, 42, 28, 45, 30),
    stringsAsFactors = FALSE
  )
  
  output$download_template <- downloadHandler(
    filename = function() "uta_template.csv",
    content = function(file) write.csv(example_data, file, row.names = FALSE)
  )
  
  # --- 2.1. Dataset Evaluation Matrix (example or user-uploaded) ---
  cardinal_data <- reactive({
    if (input$data_source == "example" || is.null(input$custom_csv)) {
      return(example_data)
    }
    df <- read.csv(input$custom_csv$datapath, stringsAsFactors = FALSE, check.names = FALSE)
    validate(
      need(ncol(df) >= 2, "The CSV must have an 'Alternative' column plus at least one criterion column."),
      need(tolower(names(df)[1]) %in% c("alternative", "alternatives"), "The first column must be named 'Alternative'."),
      need(all(sapply(df[, -1, drop = FALSE], is.numeric)), "All criterion columns must be numeric.")
    )
    names(df)[1] <- "Alternative"
    df
  })
  
  criteria_names <- reactive({
    setdiff(names(cardinal_data()), "Alternative")
  })
  
  output$perf_table <- renderTable({ cardinal_data() })
  
  # --- 2.2. Dynamic per-criterion range & direction inputs ---
  output$range_inputs_ui <- renderUI({
    crits <- criteria_names()
    df <- cardinal_data()
    lapply(crits, function(cn) {
      col <- df[[cn]]
      fluidRow(
        column(4, h4(cn)),
        column(3, numericInput(paste0("min_", cn), paste("Global Min (", cn, "):"), value = min(col), step = 1)),
        column(3, numericInput(paste0("max_", cn), paste("Global Max (", cn, "):"), value = max(col), step = 1)),
        column(2, selectInput(paste0("dir_", cn), "Direction:",
                              choices = c("Benefit (higher better)" = "benefit",
                                          "Cost (lower better)" = "cost"),
                              selected = if (grepl("price|cost", tolower(cn))) "cost" else "benefit"))
      )
    })
  })
  
  # --- 2.3. Linear Normalization via Dynamic Global Scale Inputs ---
  normalized_performances <- reactive({
    df <- cardinal_data()
    crits <- criteria_names()
    req(all(sapply(crits, function(cn) !is.null(input[[paste0("min_", cn)]]))))
    
    for (cn in crits) {
      mn <- input[[paste0("min_", cn)]]
      mx <- input[[paste0("max_", cn)]]
      dir <- input[[paste0("dir_", cn)]]
      raw <- df[[cn]]
      if (dir == "cost") {
        norm <- (mx - raw) / (mx - mn)
      } else {
        norm <- (raw - mn) / (mx - mn)
      }
      df[[paste0("norm_", cn)]] <- pmax(0, pmin(1, norm))
    }
    df
  })
  
  # --- 2.4. Dynamic Ranking Widget ---
  output$ranking_ui <- renderUI({
    orderInput("sort_alts", "Ranked Alternatives:",
               items = cardinal_data()$Alternative,
               connect = FALSE, class = "btn-default")
  })
  
  # --- 2.5. Generalized UTA Polyhedron Stability Processor (N criteria) ---
  sensitivity_results <- eventReactive(input$run_sensitivity, {
    df_norm <- normalized_performances()
    crits <- criteria_names()
    num_weights <- length(crits)
    ranking <- input$sort_alts
    m <- length(ranking)
    
    total_vars <- num_weights + (2 * m)
    epsilon <- 0.0001
    
    f.obj <- c(rep(0, num_weights), rep(1, m * 2))
    matrix_rows <- list()
    f.dir <- c()
    f.rhs <- c()
    
    norm_cols <- paste0("norm_", crits)
    
    # 2.5.1. Build Pairwise Preference Ranking Constraints (Phase 1)
    for (i in 1:(m - 1)) {
      row_con <- numeric(total_vars)
      alt_curr <- ranking[i]
      alt_next <- ranking[i + 1]
      
      data_curr <- df_norm[df_norm$Alternative == alt_curr, ]
      data_next <- df_norm[df_norm$Alternative == alt_next, ]
      
      idx_curr <- which(df_norm$Alternative == alt_curr)
      idx_next <- which(df_norm$Alternative == alt_next)
      
      for (c_idx in seq_along(crits)) {
        row_con[c_idx] <- data_curr[[norm_cols[c_idx]]] - data_next[[norm_cols[c_idx]]]
      }
      
      row_con[num_weights + idx_curr] <- 1
      row_con[num_weights + m + idx_curr] <- -1
      row_con[num_weights + idx_next] <- -1
      row_con[num_weights + m + idx_next] <- 1
      
      matrix_rows[[length(matrix_rows) + 1]] <- row_con
      f.dir <- c(f.dir, ">=")
      f.rhs <- c(f.rhs, epsilon)
    }
    
    # 2.5.2. Normalization Constraint (sum of weights = 1)
    norm_row <- numeric(total_vars)
    norm_row[1:num_weights] <- 1
    matrix_rows[[length(matrix_rows) + 1]] <- norm_row
    f.dir <- c(f.dir, "="); f.rhs <- c(f.rhs, 1)
    
    f.con_base <- do.call(rbind, matrix_rows)
    base_lp <- lp("min", f.obj, f.con_base, f.dir, f.rhs)
    z_star <- base_lp$objval
    base_weights <- base_lp$solution[1:num_weights]
    
    # PHASE 2: Post-Optimal Polyhedron Stability Bounds (Sensitivity Analysis)
    poly_relaxation <- 0.02
    polyhedron_row <- c(rep(0, num_weights), rep(1, m * 2))
    f.con_poly <- rbind(f.con_base, polyhedron_row)
    f.dir_poly <- c(f.dir, "<=")
    f.rhs_poly <- c(f.rhs, z_star + poly_relaxation)
    
    min_bounds <- numeric(num_weights)
    max_bounds <- numeric(num_weights)
    vertex_solutions <- list()
    
    for (c_idx in seq_along(crits)) {
      obj_c <- numeric(total_vars); obj_c[c_idx] <- 1
      lp_min <- lp("min", obj_c, f.con_poly, f.dir_poly, f.rhs_poly)
      lp_max <- lp("max", obj_c, f.con_poly, f.dir_poly, f.rhs_poly)
      
      min_bounds[c_idx] <- if (lp_min$status == 0) lp_min$solution[c_idx] else base_weights[c_idx]
      max_bounds[c_idx] <- if (lp_max$status == 0) lp_max$solution[c_idx] else base_weights[c_idx]
      if (min_bounds[c_idx] > max_bounds[c_idx]) {
        tmp <- min_bounds[c_idx]; min_bounds[c_idx] <- max_bounds[c_idx]; max_bounds[c_idx] <- tmp
      }
      
      if (lp_min$status == 0) vertex_solutions[[length(vertex_solutions) + 1]] <- lp_min$solution[1:num_weights]
      if (lp_max$status == 0) vertex_solutions[[length(vertex_solutions) + 1]] <- lp_max$solution[1:num_weights]
    }
    
    centroid <- if (length(vertex_solutions) > 0) {
      Reduce(`+`, vertex_solutions) / length(vertex_solutions)
    } else {
      base_weights
    }
    
    updateTabItems(session, "tabs", selected = "results_tab")
    
    return(list(
      criteria = crits,
      base = base_weights,
      centroid = centroid,
      min_bounds = min_bounds,
      max_bounds = max_bounds
    ))
  })
  
  # --- 2.6. Render Output Summary Interface Elements ---
  output$stability_table <- renderTable({
    res <- sensitivity_results()
    breadth <- res$max_bounds - res$min_bounds
    
    risk_label <- function(b) {
      if (b < 0.15) "Low" else if (b < 0.40) "Medium" else "High"
    }
    
    data.frame(
      Criterion = res$criteria,
      Phase1_Raw_Weight = res$base,
      Centroid_Robust_Weight = res$centroid,
      Post_Optimal_Min_Bound = res$min_bounds,
      Post_Optimal_Max_Bound = res$max_bounds,
      Stability_Interval_Breadth = breadth,
      Sensitivity_Risk = sapply(breadth, risk_label)
    )
  }, digits = 4)
  
  # --- 2.7. Dynamic Marginal Utility Function Plots (one per criterion) ---
  output$utility_plots_ui <- renderUI({
    crits <- criteria_names()
    plot_output_list <- lapply(seq_along(crits), function(i) {
      plotname <- paste0("utility_plot_", i)
      column(6, box(title = paste("Marginal Utility Function:", crits[i]), width = 12, status = "info",
                    plotOutput(plotname)))
    })
    do.call(tagList, plot_output_list)
  })
  
  observe({
    crits <- criteria_names()
    res <- tryCatch(sensitivity_results(), error = function(e) NULL)
    if (is.null(res)) return()
    
    for (i in seq_along(crits)) {
      local({
        ii <- i
        cn <- crits[ii]
        plotname <- paste0("utility_plot_", ii)
        output[[plotname]] <- renderPlot({
          mn <- input[[paste0("min_", cn)]]
          mx <- input[[paste0("max_", cn)]]
          dir <- input[[paste0("dir_", cn)]]
          w <- res$centroid[ii]
          
          x_vals <- seq(mn, mx, length.out = 100)
          norm_vals <- if (dir == "cost") (mx - x_vals) / (mx - mn) else (x_vals - mn) / (mx - mn)
          
          df_plot <- data.frame(x = x_vals, Utility = norm_vals)
          ggplot(df_plot, aes(x = x, y = Utility)) +
            geom_line(color = "steelblue", size = 1.2) + theme_minimal() +
            labs(title = paste0("Marginal Utility u_", cn, " (Robust Derived Weight = ", round(w, 4), ")"),
                 x = cn, y = "Marginal Utility u_i(x_i)") +
            ylim(0, 1)
        })
      })
    }
  })
}

# Run Application Engine
shinyApp(ui = ui, server = server)
