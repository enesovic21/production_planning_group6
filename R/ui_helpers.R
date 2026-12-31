# Shared interface helpers for the facility and inventory modules.

pp_num <- function(x, digits = 2, trim = FALSE) {
  out <- formatC(as.numeric(x), format = "f", digits = digits, big.mark = ",")
  if (trim && digits > 0) out <- sub("\\.?0+$", "", out)
  out[is.na(x)] <- "-"
  out[is.infinite(x)] <- ifelse(x[is.infinite(x)] > 0, "Infinity", "-Infinity")
  out
}

# Shows a validation message or a success message above results.
pp_status_box <- function(result, success = NULL) {
  if (inherits(result, "error")) {
    return(shiny::div(class = "alert alert-warning pp-alert", shiny::tags$strong("Check the inputs: "),
                      conditionMessage(result)))
  }
  if (!is.null(success)) shiny::div(class = "pp-summary", success)
}

pp_summary_box <- function(...) shiny::div(class = "pp-summary", ...)

pp_round_df <- function(df, digits = 2) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- round(df[[j]], digits)
  df
}

pp_is_whole <- function(v) is.numeric(v) && all(is.na(v) | !is.finite(v) | abs(v - round(v)) < 1e-9)

pp_dt <- function(df, digits = 2, page = 25L, highlight_row = NULL) {
  df <- pp_round_df(df, digits)
  table <- DT::datatable(df, rownames = FALSE, selection = "none",
    options = list(dom = if (nrow(df) > page) "tip" else "t", pageLength = page, ordering = FALSE,
                   scrollX = TRUE, autoWidth = FALSE))
  numeric_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  whole_cols <- numeric_cols[vapply(df[numeric_cols], pp_is_whole, logical(1))]
  decimal_cols <- setdiff(numeric_cols, whole_cols)
  if (length(decimal_cols)) table <- DT::formatRound(table, decimal_cols, digits = digits, mark = ",")
  if (length(whole_cols)) table <- DT::formatRound(table, whole_cols, digits = 0, mark = ",")
  if (!is.null(highlight_row) && length(highlight_row) && !is.na(highlight_row[1L])) {
    table <- DT::formatStyle(table, names(df), target = "row",
      backgroundColor = DT::styleRow(highlight_row, "#e7e3fd"), fontWeight = DT::styleRow(highlight_row, "700"))
  }
  table
}

# A data frame as a plain HTML table (used for small step-by-step tables).
pp_df_html <- function(df, digits = 2, highlight_row = NULL) {
  whole <- vapply(df, pp_is_whole, logical(1))
  header <- shiny::tags$tr(lapply(names(df), shiny::tags$th))
  rows <- lapply(seq_len(nrow(df)), function(i) {
    shiny::tags$tr(class = if (i %in% highlight_row) "pp-hl-row",
      lapply(seq_along(df), function(j) {
        v <- df[[j]][i]
        shiny::tags$td(if (is.numeric(v)) pp_num(v, if (whole[j] || pp_is_whole(v)) 0 else digits) else as.character(v))
      }))
  })
  shiny::div(class = "pp-matrix-wrap", shiny::tags$table(class = "pp-matrix pp-df",
    shiny::tags$thead(header), shiny::tags$tbody(rows)))
}

# Returns a whole number inside [lower, upper] or NULL.
pp_count <- function(value, lower, upper) {
  if (is.null(value) || length(value) != 1L || !is.finite(value) || value != floor(value) ||
      value < lower || value > upper) return(NULL)
  as.integer(value)
}

# A matrix as an HTML table. Optional highlights, covered lines and totals.
pp_matrix_html <- function(m, digits = 2, highlight = NULL, display = NULL, cover_rows = NULL,
                           cover_cols = NULL, row_totals = NULL, col_totals = NULL, total = NULL,
                           corner = "", total_label = "Total") {
  m <- as.matrix(m)
  rn <- rownames(m); cn <- colnames(m)
  if (is.null(rn)) rn <- seq_len(nrow(m))
  if (is.null(cn)) cn <- seq_len(ncol(m))
  if (pp_is_whole(c(m, row_totals, col_totals, total))) digits <- 0
  text <- if (is.null(display)) matrix(pp_num(m, digits), nrow(m)) else display
  header <- shiny::tags$tr(shiny::tags$th(corner), lapply(cn, shiny::tags$th),
                           if (!is.null(row_totals)) shiny::tags$th(class = "pp-total", total_label))
  body <- lapply(seq_len(nrow(m)), function(i) {
    cells <- lapply(seq_len(ncol(m)), function(j) {
      cls <- c(if (!is.null(highlight) && highlight[i, j]) "pp-hl",
               if (!is.null(cover_rows) && cover_rows[i]) "pp-cov",
               if (!is.null(cover_cols) && cover_cols[j]) "pp-cov",
               if (!is.null(cover_rows) && !is.null(cover_cols) && cover_rows[i] && cover_cols[j]) "pp-cov2")
      shiny::tags$td(class = paste(unique(cls), collapse = " "), text[i, j])
    })
    shiny::tags$tr(shiny::tags$th(rn[i]), cells,
                   if (!is.null(row_totals)) shiny::tags$td(class = "pp-total", pp_num(row_totals[i], digits)))
  })
  footer <- if (!is.null(col_totals)) shiny::tags$tr(class = "pp-total-row", shiny::tags$th(total_label),
    lapply(col_totals, function(v) shiny::tags$td(class = "pp-total", pp_num(v, digits))),
    if (!is.null(total)) shiny::tags$td(class = "pp-total pp-grand", pp_num(total, digits)))
  shiny::div(class = "pp-matrix-wrap", shiny::tags$table(class = "pp-matrix", shiny::tags$thead(header),
                                                         shiny::tags$tbody(body, footer)))
}

# ---------------------------------------------------------------------
# Editable input grid made of text inputs (Tab moves to the next cell).
# Values are returned as a character matrix; the caller parses them.
# ---------------------------------------------------------------------

pp_grid_ui <- function(id) shiny::uiOutput(shiny::NS(id)("grid"))

pp_grid_server <- function(id, row_labels, col_labels, corner = "", placeholder = "") {
  shiny::moduleServer(id, function(input, output, session) {
    store <- shiny::reactiveVal(matrix("", 0L, 0L))
    version <- shiny::reactiveVal(0L)
    trigger <- shiny::reactiveVal(0L)
    cell_id <- function(v, i, j) sprintf("v%d_r%d_c%d", v, i, j)
    read <- function(nr, nc) {
      v <- version(); old <- store()
      m <- matrix("", nr, nc)
      for (i in seq_len(nr)) for (j in seq_len(nc)) {
        value <- input[[cell_id(v, i, j)]]
        if (is.null(value) && i <= nrow(old) && j <= ncol(old)) value <- old[i, j]
        if (!is.null(value)) m[i, j] <- value
      }
      m
    }
    # Keeps values outside the current size so they come back if the size grows again.
    merge_store <- function(m) {
      old <- store()
      nr <- max(nrow(old), nrow(m)); nc <- max(ncol(old), ncol(m))
      out <- matrix("", nr, nc)
      if (length(old)) out[seq_len(nrow(old)), seq_len(ncol(old))] <- old
      if (length(m)) out[seq_len(nrow(m)), seq_len(ncol(m))] <- m
      out
    }
    output$grid <- shiny::renderUI({
      trigger()
      r <- row_labels(); cc <- col_labels()
      if (!length(r) || !length(cc)) return(shiny::div(class = "text-muted", "Set the size first."))
      shiny::isolate({
        m <- read(length(r), length(cc))
        store(merge_store(m))
        version(version() + 1L)
        v <- version()
      })
      ns <- session$ns
      header <- shiny::tags$tr(shiny::tags$th(corner), lapply(cc, shiny::tags$th))
      rows <- lapply(seq_along(r), function(i) {
        shiny::tags$tr(shiny::tags$th(r[i]), lapply(seq_along(cc), function(j) {
          shiny::tags$td(shiny::tags$input(id = ns(cell_id(v, i, j)), type = "text",
            class = "form-control pp-cell", value = m[i, j], placeholder = placeholder,
            autocomplete = "off", `aria-label` = paste(r[i], cc[j])))
        }))
      })
      shiny::div(class = "pp-grid-wrap", shiny::tags$table(class = "pp-grid",
        shiny::tags$thead(header), shiny::tags$tbody(rows)))
    })
    values <- shiny::reactive({
      r <- row_labels(); cc <- col_labels()
      m <- read(length(r), length(cc))
      dimnames(m) <- list(r, cc)
      m
    })
    set <- function(m) {
      m <- as.matrix(m)
      m[] <- as.character(m)
      m[is.na(m)] <- ""
      version(version() + 1L)
      store(unname(m))
      trigger(trigger() + 1L)
    }
    list(values = values, set = set)
  })
}

# ---------------------------------------------------------------------
# Downloads and plots
# ---------------------------------------------------------------------

pp_download_ui <- function(ns, prefix, label = "Download results") {
  shiny::div(class = "pp-downloads", shiny::tags$span(class = "pp-download-label", label),
    shiny::downloadButton(ns(paste0(prefix, "_csv")), "CSV", class = "btn-sm"),
    shiny::downloadButton(ns(paste0(prefix, "_xlsx")), "Excel", class = "btn-sm"))
}

pp_download_server <- function(output, prefix, data, file_stem) {
  output[[paste0(prefix, "_csv")]] <- shiny::downloadHandler(
    filename = function() paste0(file_stem, "_", Sys.Date(), ".csv"),
    content = function(file) {
      d <- data()
      if (is.data.frame(d)) utils::write.csv(d, file, row.names = FALSE)
      else utils::write.csv(d[[1L]], file, row.names = FALSE)
    })
  output[[paste0(prefix, "_xlsx")]] <- shiny::downloadHandler(
    filename = function() paste0(file_stem, "_", Sys.Date(), ".xlsx"),
    content = function(file) {
      d <- data()
      sheets <- if (is.data.frame(d)) list(Results = d) else d
      names(sheets) <- substr(gsub("[^A-Za-z0-9 ()_-]", "", names(sheets)), 1L, 31L)
      writexl::write_xlsx(sheets, file)
    })
}

pp_palette <- c(teal = "#5b4bdb", navy = "#1e1b3a", amber = "#f0743e", red = "#d1477a",
                green = "#2f9e6e", purple = "#1aa39a", grey = "#8b8aa3")

pp_theme <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", colour = "#1e1b3a"),
                   plot.subtitle = ggplot2::element_text(colour = "#6b6888"),
                   panel.grid.minor = ggplot2::element_blank(),
                   legend.position = "bottom", axis.title = ggplot2::element_text(colour = "#3b3860"))
}

pp_example_button <- function(ns, id = "example", label = "Load example data") {
  shiny::actionButton(ns(id), label, icon = shiny::icon("table"), class = "btn-default btn-block pp-example")
}
