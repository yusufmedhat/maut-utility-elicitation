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
                menuItem("1. Evaluation Matrix & Ranges", tabName = "perf_tab", icon = icon("table")),
                menuItem("2. Preference Elicitation", tabName = "pref_tab", icon = icon("exchange-alt")),
                menuItem("3. Marginal Utility Results", tabName = "results_tab", icon = icon("chart-line"))
    )
  ),
  dashboardBody(
    tabItems(
      # TAB 1: Evaluation Dataset & Independent Explicit Normalization Ranges Only
      tabItem(tabName = "perf_tab",
              fluidRow(
                box(title = "1.1 Cardinal Dataset: Car Selection Problem", width = 12, status = "primary",
                    p("Price is treated as a cost attribute. Fuel Economy is treated as a benefit attribute."),
                    tableOutput("perf_table")
                )
              ),
              fluidRow(
                box(title = "1.2 Explicit Attribute Normalization Ranges [g_i^min, g_i^max]", width = 12, status = "warning",
                    p("Specify global boundaries prior to and independent of the specific alternatives. These act as the mathematical anchors for normalization:"),
                    fluidRow(
                      column(6,
                             h4("Price Performance Scale Anchors"),
                             numericInput("range_p_min", "Global Minimum Price ($):", value = 14000, step = 500),
                             numericInput("range_p_max", "Global Maximum Price ($):", value = 29000, step = 500)
                      ),
                      column(6,
                             h4("Fuel Economy Performance Scale Anchors"),
                             numericInput("range_f_min", "Global Minimum Fuel (MPG):", value = 28, step = 1),
                             numericInput("range_f_max", "Global Maximum Fuel (MPG):", value = 45, step = 1)
                      )
                    )
                )
              )
      ),
      
      # TAB 2: Preference Elicitation (The Model's Core Decision Input)
      tabItem(tabName = "pref_tab",
              fluidRow(
                box(title = "Global Alternative Ranking Input", width = 12, status = "warning",
                    p("Drag and drop to arrange alternatives from Most Preferred (Top) to Least Preferred (Bottom). Attribute weights are derived entirely from this ordinal input structure:"),
                    orderInput("sort_alts", "Ranked Alternatives:",
                               items = c("Car_A", "Car_B", "Car_C", "Car_D", "Car_E"),
                               connect = FALSE, class = "btn-default"),
                    br(),
                    actionButton("run_sensitivity", "Execute Post-Ranking Stability Engine", class = "btn-primary btn-lg", icon = icon("play"))
                )
              )
      ),
      
      # TAB 3: Derived Utility Functions & Post-Optimal Polyhedron Stability Results
      tabItem(tabName = "results_tab",
              fluidRow(
                box(title = "UTA Polyhedron Weight Stability Bounds", width = 12, status = "success",
                    p("This table extracts the exact boundaries derived via mathematical Sub-LPs, plus the centroid solution averaged across the Phase 2 vertex points (Implementation Guide, Sec. 4.1, Step 5):"),
                    tableOutput("stability_table")
                )
              ),
              fluidRow(
                box(title = "Derived Marginal Utility Function: Price", width = 6, status = "info",
                    plotOutput("utility_plot_price")
                ),
                box(title = "Derived Marginal Utility Function: Fuel Economy", width = 6, status = "info",
                    plotOutput("utility_plot_fuel")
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
  
  # --- 2.1. Dataset Evaluation Matrix ---
  cardinal_data <- reactive({
    data.frame(
      Alternative = c("Car_A", "Car_B", "Car_C", "Car_D", "Car_E"),
      Price = c(22000, 16000, 29000, 14000, 25000),
      Fuel_Econ = c(35, 42, 28, 45, 30),
      stringsAsFactors = FALSE
    )
  })
  
  output$perf_table <- renderTable({ cardinal_data() })
  
  # --- 2.2. Linear Normalization via Independent Global Scale Inputs ---
  normalized_performances <- reactive({
    df <- cardinal_data()
    
    # Extract independent boundaries
    min_p <- input$range_p_min; max_p <- input$range_p_max
    min_f <- input$range_f_min; max_f <- input$range_f_max
    
    # Linear Normalization: Maps raw values directly onto a standardized [0, 1] scale
    df$norm_p <- (max_p - df$Price) / (max_p - min_p)
    df$norm_f <- (df$Fuel_Econ - min_f) / (max_f - min_f)
    
    # Safe boundary truncation to avoid mathematical overflows
    df$norm_p <- pmax(0, pmin(1, df$norm_p))
    df$norm_f <- pmax(0, pmin(1, df$norm_f))
    
    return(df)
  })
  
  # --- 2.3. Pure UTA Polyhedron Stability Processor ---
  sensitivity_results <- eventReactive(input$run_sensitivity, {
    df_norm <- normalized_performances()
    ranking <- input$sort_alts
    m <- length(ranking)
    
    num_weights <- 2
    total_vars <- num_weights + (2 * m)
    epsilon <- 0.0001
    
    f.obj <- c(0, 0, rep(1, m * 2))
    matrix_rows <- list()
    f.dir <- c()
    f.rhs <- c()
    
    # 2.3.1. Build Pairwise Preference Ranking Constraints (Phase 1)
    for (i in 1:(m - 1)) {
      row_con <- numeric(total_vars)
      alt_curr <- ranking[i]
      alt_next <- ranking[i+1]
      
      data_curr <- df_norm[df_norm$Alternative == alt_curr, ]
      data_next <- df_norm[df_norm$Alternative == alt_next, ]
      
      idx_curr <- which(df_norm$Alternative == alt_curr)
      idx_next <- which(df_norm$Alternative == alt_next)
      
      row_con[1] <- data_curr$norm_p - data_next$norm_p
      row_con[2] <- data_curr$norm_f - data_next$norm_f
      
      row_con[num_weights + idx_curr] <- 1
      row_con[num_weights + m + idx_curr] <- -1
      row_con[num_weights + idx_next] <- -1
      row_con[num_weights + m + idx_next] <- 1
      
      matrix_rows[[length(matrix_rows) + 1]] <- row_con
      f.dir <- c(f.dir, ">=")
      f.rhs <- c(f.rhs, epsilon)
    }
    
    # 2.3.2. Normalization Constraint (p_Price + p_Fuel = 1)
    norm_row <- numeric(total_vars)
    norm_row[1:2] <- 1
    matrix_rows[[length(matrix_rows) + 1]] <- norm_row
    f.dir <- c(f.dir, "="); f.rhs <- c(f.rhs, 1)
    
    f.con_base <- do.call(rbind, matrix_rows)
    base_lp <- lp("min", f.obj, f.con_base, f.dir, f.rhs)
    z_star <- base_lp$objval
    
    p_base_val <- base_lp$solution[1]
    f_base_val <- base_lp$solution[2]
    
    # PHASE 2: Post-Optimal Polyhedron Stability Bounds (Sensitivity Analysis)
    poly_relaxation <- 0.02  # absolute slack added to z*; see note below
    polyhedron_row <- c(0, 0, rep(1, m * 2))
    f.con_poly <- rbind(f.con_base, polyhedron_row)
    f.dir_poly <- c(f.dir, "<=")
    f.rhs_poly <- c(f.rhs, z_star + poly_relaxation)
    
    # Price Boundary Sub-LPs
    lp_min_p <- lp("min", c(1, 0, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    lp_max_p <- lp("max", c(1, 0, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    
    # Fuel Boundary Sub-LPs
    lp_min_f <- lp("min", c(0, 1, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    lp_max_f <- lp("max", c(0, 1, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    
    min_p_final <- if(lp_min_p$status == 0) lp_min_p$solution[1] else p_base_val
    max_p_final <- if(lp_max_p$status == 0) lp_max_p$solution[1] else p_base_val
    min_f_final <- if(lp_min_f$status == 0) lp_min_f$solution[2] else f_base_val
    max_f_final <- if(lp_max_f$status == 0) lp_max_f$solution[2] else f_base_val
    
    if(min_p_final > max_p_final) { tmp <- min_p_final; min_p_final <- max_p_final; max_p_final <- tmp }
    if(min_f_final > max_f_final) { tmp <- min_f_final; min_f_final <- max_f_final; max_f_final <- tmp }
    
    # --- 2.3.3. Centroid Solution (Implementation Guide, Sec 4.1 Step 5, eq. 11) ---
    # The guide specifies the robust final weight profile as the average of the
    # vertex solutions explored in Phase 2 -- NOT the raw Phase 1 LP solution,
    # which can sit at an arbitrary degenerate vertex if z* has multiple optima.
    # Each Phase-2 sub-LP returns a full (p_price, p_fuel) vertex point even
    # though it only optimizes one coordinate; we average those full points.
    vertex_solutions <- list()
    if (lp_min_p$status == 0) vertex_solutions[[length(vertex_solutions) + 1]] <- lp_min_p$solution[1:2]
    if (lp_max_p$status == 0) vertex_solutions[[length(vertex_solutions) + 1]] <- lp_max_p$solution[1:2]
    if (lp_min_f$status == 0) vertex_solutions[[length(vertex_solutions) + 1]] <- lp_min_f$solution[1:2]
    if (lp_max_f$status == 0) vertex_solutions[[length(vertex_solutions) + 1]] <- lp_max_f$solution[1:2]
    
    if (length(vertex_solutions) > 0) {
      centroid <- Reduce(`+`, vertex_solutions) / length(vertex_solutions)
    } else {
      centroid <- c(p_base_val, f_base_val)
    }
    
    updateTabItems(session, "tabs", selected = "results_tab")
    
    return(list(
      p_base = c(p_base_val, f_base_val),
      centroid = centroid,
      min_p  = min_p_final, max_p = max_p_final,
      min_f  = min_f_final, max_f = max_f_final
    ))
  })
  
  # --- 2.4. Render Output Summary Interface Elements ---
  output$stability_table <- renderTable({
    res <- sensitivity_results()
    
    breadth_p <- res$max_p - res$min_p
    breadth_f <- res$max_f - res$min_f
    
    # Qualitative risk bucket based on stability-interval breadth.
    # The implementation guide's sample table (Table 1) shows this column but
    # does not pin down exact cutoffs -- these thresholds are a judgment call
    # and should be tuned to match your professor's intended scale.
    risk_label <- function(breadth) {
      if (breadth < 0.15) "Low"
      else if (breadth < 0.40) "Medium"
      else "High"
    }
    
    data.frame(
      Criterion = c("Price", "Fuel Economy"),
      Phase1_Raw_Weight = c(res$p_base[1], res$p_base[2]),
      Centroid_Robust_Weight = c(res$centroid[1], res$centroid[2]),
      Post_Optimal_Min_Bound = c(res$min_p, res$min_f),
      Post_Optimal_Max_Bound = c(res$max_p, res$max_f),
      Stability_Interval_Breadth = c(breadth_p, breadth_f),
      Sensitivity_Risk = c(risk_label(breadth_p), risk_label(breadth_f))
    )
  }, digits = 4)
  
  # --- 2.5. Restored Real Marginal Utility Function Generating Blocks ---
  output$utility_plot_price <- renderPlot({
    res <- sensitivity_results()
    min_p <- input$range_p_min; max_p <- input$range_p_max
    w_p <- res$centroid[1]  # robust centroid weight, not the raw Phase 1 vertex
    
    x_vals <- seq(min_p, max_p, length.out = 100)
    norm_vals <- (max_p - x_vals) / (max_p - min_p)
    u_vals <- norm_vals  # Plotted dynamically up to 1.0 per pure marginal utility definition
    
    df_plot <- data.frame(Price = x_vals, Utility = u_vals)
    ggplot(df_plot, aes(x = Price, y = Utility)) +
      geom_line(color = "darkred", size = 1.2) + theme_minimal() +
      labs(title = paste0("Marginal Utility u_Price (Robust Derived Weight p_i = ", round(w_p, 4), ")"),
           y = "Marginal Utility u_i(x_i)") +
      ylim(0, 1)
  })
  
  output$utility_plot_fuel <- renderPlot({
    res <- sensitivity_results()
    min_f <- input$range_f_min; max_f <- input$range_f_max
    w_f <- res$centroid[2]  # robust centroid weight, not the raw Phase 1 vertex
    
    x_vals <- seq(min_f, max_f, length.out = 100)
    norm_vals <- (x_vals - min_f) / (max_f - min_f)
    u_vals <- norm_vals  # Plotted dynamically up to 1.0 per pure marginal utility definition
    
    df_plot <- data.frame(Fuel = x_vals, Utility = u_vals)
    ggplot(df_plot, aes(x = Fuel, y = Utility)) +
      geom_line(color = "darkgreen", size = 1.2) + theme_minimal() +
      labs(title = paste0("Marginal Utility u_Fuel (Robust Derived Weight p_i = ", round(w_f, 4), ")"),
           y = "Marginal Utility u_i(x_i)") +
      ylim(0, 1)
  })
}

# Run Application Engine
shinyApp(ui = ui, server = server)
