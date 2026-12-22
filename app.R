# Shiny automatically loads the module scripts in R/ before evaluating this file.
local({
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
  candidates <- c(file.path(getwd(), "..", ".R-library"), file.path(getwd(), ".R-library"),
                  file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", version),
                  file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version))
  .libPaths(c(candidates[dir.exists(candidates)], .libPaths()))
})
required <- c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve", "writexl")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Missing R packages: ", paste(missing, collapse = ", "))
  message("Starting automatic package installation from CRAN. An internet connection is required.")
  if (!file.exists("setup.R")) {
    stop("Could not find setup.R. Open the extracted project folder and try again.", call. = FALSE)
  }
  source("setup.R", local = TRUE)
}
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop(paste0("Packages still unavailable: ", paste(missing, collapse = ", "),
              ". Check internet access, R version and install permissions; then run source('setup.R')."),
       call. = FALSE)
}
library(shiny)

# Direct source() calls do not have Shiny's automatic module loader.
if (!exists("data_management_ui", mode = "function", inherits = TRUE)) {
  local({
    paths <- as.character(unlist(lapply(sys.frames(), function(frame) frame$ofile)))
    args <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
    roots <- unique(c(dirname(rev(paths[!is.na(paths) & basename(paths) == "app.R"])), dirname(args), getwd()))
    dirs <- file.path(roots, "R")
    module_dir <- dirs[file.exists(file.path(dirs, "data_management.R"))][1L]
    if (is.na(module_dir)) stop("Extract the complete ZIP and keep the R folder next to app.R.")
    target <- parent.env(environment())
    for (script in list.files(module_dir, pattern = "[.][rR]$", full.names = TRUE)) {
      source(script, local = target)
    }
  })
}


ui <- navbarPage("OPS | Production Studio",
  windowTitle = "Production Studio | EMU 341",
  tabPanel("Data Workspace", data_management_ui("data"), icon = icon("database")),
  tabPanel("Forecast Lab", forecasting_ui("forecasting"), icon = icon("chart-line")),
  tabPanel("Production Plans", aggregate_planning_ui("aggregate"), icon = icon("industry")),
  tabPanel("Facility Layout", facility_layout_ui("layout"), icon = icon("table-cells")),
  tabPanel("Facility Location", facility_location_ui("location"), icon = icon("location-dot")),
  tabPanel("Inventory Planning", inventory_planning_ui("inventory"), icon = icon("boxes-stacked")),
  header = pp_presentation_styles(),
  footer = tags$div(class = "pp-footer",
    tags$span("EMU 341  /  Production Planning & Control"),
    tags$span("Group 6"))
)

server <- function(input, output, session) {
  dataset <- data_management_server("data")
  forecasting_server("forecasting", data_bundle = dataset)
  aggregate_planning_server("aggregate")
  facility_layout_server("layout")
  facility_location_server("location")
  inventory_planning_server("inventory")
}

shinyApp(ui, server)
