## install.R
## Installs every R package required to run either Shiny application
## in this repository. Run this once before launching either app:
##
##   Rscript install.R
##
## or from within R / RStudio:
##
##   source("install.R")

required_packages <- c(
  "shiny",         # core Shiny framework (both apps)
  "shinyjs",       # enable/disable UI controls (FITradeoff app)
  "ggplot2",       # utility function plots (both apps)
  "gridExtra",     # multi-panel plot layout (FITradeoff app)
  "shinydashboard",# dashboard UI layout (UTA II app)
  "shinyjqui",     # drag-and-drop ranking widget (UTA II app)
  "lpSolve"        # linear programming solver (UTA II app)
)

installed <- rownames(installed.packages())
missing <- setdiff(required_packages, installed)

if (length(missing) > 0) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
} else {
  message("All required packages are already installed.")
}

message("\nSetup complete. You can now run either app, e.g.:")
message('  shiny::runApp("fitradeoff-app")')
message('  shiny::runApp("uta2-sensitivity-app")')
