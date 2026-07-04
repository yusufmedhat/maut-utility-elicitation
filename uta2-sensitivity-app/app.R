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
                menuItem("1. Evaluation Matrix & Bounds", tabName = "perf_tab", icon = icon("table")),
                menuItem("2. Preference Elicitation", tabName = "pref_tab", icon = icon("exchange-alt")),
                menuItem("3. Marginal Utility Results", tabName = "results_tab", icon = icon("chart-line"))
    )
  ),
  dashboardBody(
    tabItems(
      # TAB 1: Dataset, Explicit Ranges, and Weight Interval Sliders
      tabItem(tabName = "perf_tab",
              fluidRow(
                box(title = "1.1 Cardinal Dataset: Car Selection Problem", width = 12, status = "primary",
                    p("Price is treated as a cost attribute. Fuel Economy is treated as a benefit attribute."),
                    tableOutput("perf_table")
                )
              ),
              fluidRow(
                box(title = "1.2 Explicit Attribute Ranges [Min, Max]", width = 4, status = "warning",
                    p("Define the global anchor boundaries for utility normalization:"),
                    numericInput("range_p_min", "Price Global Min ($):", value = 14000, step = 500),
                    numericInput("range_p_max", "Price Global Max ($):", value = 29000, step = 500),
                    hr(),
                    numericInput("range_f_min", "Fuel Econ Global Min (MPG):", value = 28, step = 1),
                    numericInput("range_f_max", "Fuel Econ Global Max (MPG):", value = 45, step = 1)
                ),
                box(title = "1.3 Prior Weight Interval Constraints", width = 8, status = "info",
                    p("Set the minimum and maximum acceptable weight boundaries for each attribute (Sum of weights must equal 1):"),
                    fluidRow(
                      column(6,
                             h4("Price Weight Bounds"),
                             sliderInput("w_price_min", "Min Weight (w_Price):", min = 0, max = 1, value = 0.1, step = 0.05),
                             sliderInput("w_price_max", "Max Weight (w_Price):", min = 0, max = 1, value = 0.6, step = 0.05)
                      ),
                      column(6,
                             h4("Fuel Economy Weight Bounds"),
                             sliderInput("w_fuel_min", "Min Weight (w_Fuel):", min = 0, max = 1, value = 0.2, step = 0.05),
                             sliderInput("w_fuel_max", "Max Weight (w_Fuel):", min = 0, max = 1, value = 0.8, step = 0.05)
                      )
                    )
                )
              )
      ),
      
      # TAB 2: Preference Elicitation
      tabItem(tabName = "pref_tab",
              fluidRow(
                box(title = "Global Alternative Ranking Input", width = 12, status = "warning",
                    p("Drag and drop to arrange alternatives from Most Preferred (Top) to Least Preferred (Bottom):"),
                    orderInput("sort_alts", "Ranked Alternatives:", 
                               items = c("Car_A", "Car_B", "Car_C", "Car_D", "Car_E"), 
                               connect = FALSE, class = "btn-default"),
                    br(),
                    actionButton("run_sensitivity", "Execute Post-Ranking Stability Engine", class = "btn-primary btn-lg", icon = icon("play"))
                )
              )
      ),
      
      # TAB 3: Restored Utility Functions & Post-Optimal Polyhedron Results
      tabItem(tabName = "results_tab",
              fluidRow(
                box(title = "UTA Polyhedron Weight Stability Bounds", width = 12, status = "success",
                    p("This table extracts weight spaces compatible with your ranking and your initial weight interval restrictions:"),
                    tableOutput("stability_table")
                )
              ),
              fluidRow(
                box(title = "Estimated Marginal Utility Function: Price", width = 6, status = "info",
                    plotOutput("utility_plot_price")
                ),
                box(title = "Estimated Marginal Utility Function: Fuel Economy", width = 6, status = "info",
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
  
  # --- 2.2. Standard Linear Normalization ---
  normalized_performances <- reactive({
    df <- cardinal_data()
    
    # Extract explicit range parameters from user input anchors
    min_p <- input$range_p_min; max_p <- input$range_p_max
    min_f <- input$range_f_min; max_f <- input$range_f_max
    
    # Linear Utility Normalization: Cost (Price) vs Benefit (Fuel)
    df$norm_p <- (max_p - df$Price) / (max_p - min_p)     
    df$norm_f <- (df$Fuel_Econ - min_f) / (max_f - min_f) 
    
    # Bound tracking to protect against edge selections out of range
    df$norm_p <- pmax(0, pmin(1, df$norm_p))
    df$norm_f <- pmax(0, pmin(1, df$norm_f))
    
    return(df)
  })
  
  # --- 2.3. UTA Polyhedron Stability Processor with Weight Restrictions ---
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
    
    # 2.3.1. Build Pairwise Weak Preference Ranking Constraints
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
    
    # 2.3.2. Normalization Constraint (w_Price + w_Fuel = 1)
    norm_row <- numeric(total_vars)
    norm_row[1:2] <- 1
    matrix_rows[[length(matrix_rows) + 1]] <- norm_row
    f.dir <- c(f.dir, "="); f.rhs <- c(f.rhs, 1)
    
    # 2.3.3. Inject User Specified Weight Interval Constraints
    # Price Interval Lower & Upper Bound
    w_p_min_row <- numeric(total_vars); w_p_min_row[1] <- 1
    matrix_rows[[length(matrix_rows) + 1]] <- w_p_min_row; f.dir <- c(f.dir, ">="); f.rhs <- c(f.rhs, input$w_price_min)
    matrix_rows[[length(matrix_rows) + 1]] <- w_p_min_row; f.dir <- c(f.dir, "<="); f.rhs <- c(f.rhs, input$w_price_max)
    
    # Fuel Interval Lower & Upper Bound
    w_f_min_row <- numeric(total_vars); w_f_min_row[2] <- 1
    matrix_rows[[length(matrix_rows) + 1]] <- w_f_min_row; f.dir <- c(f.dir, ">="); f.rhs <- c(f.rhs, input$w_fuel_min)
    matrix_rows[[length(matrix_rows) + 1]] <- w_f_min_row; f.dir <- c(f.dir, "<="); f.rhs <- c(f.rhs, input$w_fuel_max)
    
    f.con_base <- do.call(rbind, matrix_rows)
    base_lp <- lp("min", f.obj, f.con_base, f.dir, f.rhs)
    z_star <- base_lp$objval
    
    p_base_val <- base_lp$solution[1]
    f_base_val <- base_lp$solution[2]
    
    # PHASE 2: Post-Optimal Polyhedron Local Bound Explorations
    polyhedron_row <- c(0, 0, rep(1, m * 2))
    f.con_poly <- rbind(f.con_base, polyhedron_row)
    f.dir_poly <- c(f.dir, "<=")
    f.rhs_poly <- c(f.rhs, z_star + 0.02) 
    
    # Price Bound Targets
    lp_min_p <- lp("min", c(1, 0, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    lp_max_p <- lp("max", c(1, 0, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    
    # Fuel Bound Targets
    lp_min_f <- lp("min", c(0, 1, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    lp_max_f <- lp("max", c(0, 1, rep(0, m*2)), f.con_poly, f.dir_poly, f.rhs_poly)
    
    min_p_final <- if(lp_min_p$status == 0) lp_min_p$solution[1] else p_base_val
    max_p_final <- if(lp_max_p$status == 0) lp_max_p$solution[1] else p_base_val
    min_f_final <- if(lp_min_f$status == 0) lp_min_f$solution[2] else f_base_val
    max_f_final <- if(lp_max_f$status == 0) lp_max_f$solution[2] else f_base_val
    
    if(min_p_final > max_p_final) { tmp <- min_p_final; min_p_final <- max_p_final; max_p_final <- tmp }
    if(min_f_final > max_f_final) { tmp <- min_f_final; min_f_final <- max_f_final; max_f_final <- tmp }
    
    updateTabItems(session, "tabs", selected = "results_tab")
    
    return(list(
      p_base = c(p_base_val, f_base_val),
      min_p  = min_p_final, max_p = max_p_final,
      min_f  = min_f_final, max_f = max_f_final
    ))
  })
  
  # --- 2.4. Render Output Summary Interface Elements ---
  output$stability_table <- renderTable({
    res <- sensitivity_results()
    data.frame(
      Criterion = c("Price", "Fuel Economy"),
      Baseline_Optimal_Weight = c(res$p_base[1], res$p_base[2]),
      Post_Optimal_Min_Bound = c(res$min_p, res$min_f),
      Post_Optimal_Max_Bound = c(res$max_p, res$max_f),
      Wiggle_Room_Range = c(res$max_p - res$min_p, res$max_f - res$min_f)
    )
  }, digits = 4)
  
  # --- 2.5. Restored Real Marginal Utility Function Generating Blocks ---
  output$utility_plot_price <- renderPlot({
    res <- sensitivity_results()
    min_p <- input$range_p_min; max_p <- input$range_p_max
    w_p <- res$p_base[1]
    
    # Map coordinates across explicit ranges
    x_vals <- seq(min_p, max_p, length.out = 100)
    norm_vals <- (max_p - x_vals) / (max_p - min_p)
    u_vals <- w_p * norm_vals # Core additive UTA mathematical structure
    
    df_plot <- data.frame(Price = x_vals, Utility = u_vals)
    ggplot(df_plot, aes(x = Price, y = Utility)) + 
      geom_line(color = "darkred", size = 1.2) + theme_minimal() + 
      labs(title = paste0("Marginal Utility u_Price (Weight: ", round(w_p, 3), ")"), y = "Weighted Utility") +
      ylim(0, 1)
  })
  
  output$utility_plot_fuel <- renderPlot({
    res <- sensitivity_results()
    min_f <- input$range_f_min; max_f <- input$range_f_max
    w_f <- res$p_base[2]
    
    x_vals <- seq(min_f, max_f, length.out = 100)
    norm_vals <- (x_vals - min_f) / (max_f - min_f)
    u_vals <- w_f * norm_vals 
    
    df_plot <- data.frame(Fuel = x_vals, Utility = u_vals)
    ggplot(df_plot, aes(x = Fuel, y = Utility)) + 
      geom_line(color = "darkgreen", size = 1.2) + theme_minimal() + 
      labs(title = paste0("Marginal Utility u_Fuel (Weight: ", round(w_f, 3), ")"), y = "Weighted Utility") +
      ylim(0, 1)
  })
}

# Run Application Engine
shinyApp(ui = ui, server = server)