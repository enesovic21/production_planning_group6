# Run once from the project in RStudio to install missing packages.
local({
  packages <- c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    locations <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1]]
    locations <- path.expand(locations[nzchar(locations)])
    if (!length(locations)) stop("Set R_LIBS_USER to a writable R package directory and retry.", call. = FALSE)
    user_library <- locations[1]
    dir.create(user_library, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(user_library, .libPaths()))
    utils::install.packages(missing, lib = user_library, repos = "https://cloud.r-project.org")
  }
  remaining <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(remaining)) stop(paste("Installation incomplete for", paste(remaining, collapse = ", ")), call. = FALSE)
  message("Group 6 packages are ready. Open app.R and click Run App.")
})
