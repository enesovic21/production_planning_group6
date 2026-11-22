# Shiny automatically loads the module scripts in R/ before evaluating this file.
local({
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
  candidates <- c(file.path(getwd(), "..", ".R-library"), file.path(getwd(), ".R-library"),
                  file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", version),
                  file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version))
  .libPaths(c(candidates[dir.exists(candidates)], .libPaths()))
})
required <- c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop(paste("Required R packages are missing:", paste(missing, collapse = ", "),
                                ". Open the project, run source('setup.R') and try again."), call. = FALSE)
library(shiny)

ui <- navbarPage("OPS | Production Studio",
  windowTitle = "Production Studio | EMU 341",
  tabPanel("Data Workspace", data_management_ui("data")),
  tabPanel("Forecast Lab", forecasting_ui("forecasting")),
  tabPanel("Production Plans", aggregate_planning_ui("aggregate")),
  tabPanel("Learning Model", learning_ui("learning")),
  header = pp_presentation_styles(),
  footer = tags$div(class = "pp-footer",
    tags$span("EMU 341  /  Production Planning & Control"),
    tags$span("Group 6"))
)

server <- function(input, output, session) {
  dataset <- data_management_server("data")
  forecasting_server("forecasting", data_bundle = dataset)
  aggregate_planning_server("aggregate")
  learning_server("learning")
}

shinyApp(ui, server)
