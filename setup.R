# Installs the R packages required by this project when they are missing.
# This file can be run manually: source("setup.R")
local({
  packages <- c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve", "writexl")
  missing_packages <- function() {
    packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  }

  missing <- missing_packages()
  if (!length(missing)) {
    message("All required R packages are available.")
  } else {
    r_minor <- strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L]
    r_version <- paste(R.version$major, r_minor, sep = ".")

    # Prefer the existing user library. Fall back to a local project folder
    # instead of installing to a protected system directory.
    user_paths <- Sys.getenv("R_LIBS_USER", unset = "")
    user_paths <- strsplit(user_paths, .Platform$path.sep, fixed = TRUE)[[1L]]
    user_paths <- path.expand(user_paths[nzchar(user_paths)])
    user_paths <- user_paths[!is.na(user_paths)]

    candidates <- c(user_paths,
      if (.Platform$OS.type == "windows") {
        file.path(Sys.getenv("LOCALAPPDATA", unset = path.expand("~")),
                  "R", "win-library", r_version)
      } else {
        file.path(path.expand("~"), "R", "library", r_version)
      },
      file.path(getwd(), ".R-library"))

    user_library <- NULL
    for (candidate in unique(candidates[nzchar(candidates)])) {
      dir.create(candidate, recursive = TRUE, showWarnings = FALSE)
      if (dir.exists(candidate) && file.access(candidate, 2L) == 0L) {
        user_library <- candidate
        break
      }
    }
    if (is.null(user_library)) {
      stop("No writable R package folder was found. Check folder permissions.", call. = FALSE)
    }
    .libPaths(c(user_library, .libPaths()))
    message("Installing ", paste(missing, collapse = ", "), " into: ", user_library)

    tryCatch(
      utils::install.packages(missing, lib = user_library,
                              repos = "https://cloud.r-project.org"),
      error = function(e) {
        stop(paste0("Package installation failed: ", conditionMessage(e),
                    ". Check internet access and R version."), call. = FALSE)
      })

    remaining <- missing_packages()
    if (length(remaining)) {
      stop(paste0("Installation incomplete for: ", paste(remaining, collapse = ", "),
                  ". Check the Console for CRAN installation errors."), call. = FALSE)
    }
    message("All required R packages are ready. Run app.R (Run App).")
  }
})
