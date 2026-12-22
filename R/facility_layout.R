# Facility Layout module: from-to chart, assignment model (Hungarian method)
# and pairwise exchange (CRAFT idea). Calculations are in facility_core.R.

facility_layout_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Facility Layout"),
    pp_presentation_hint("Layout tools", "Enter flows and distances between departments, assign machines to locations, or improve a block layout by exchanging department pairs."),
    shiny::tabsetPanel(id = ns("tabs"),
      shiny::tabPanel("From-To Chart", fl_fromto_ui(ns("fromto"))),
      shiny::tabPanel("Assignment Model", fl_assign_ui(ns("assign"))),
      shiny::tabPanel("Pairwise Exchange (CRAFT)", fl_craft_ui(ns("craft")))))
}

facility_layout_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    fl_fromto_server("fromto")
    fl_assign_server("assign")
    fl_craft_server("craft")
  })
}

fl_sidebar <- function(...) shiny::sidebarPanel(width = 3, class = "pp-side", ...)

# ---------------------------------------------------------------------
# From-to chart
# ---------------------------------------------------------------------

fl_fromto_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Chart size"),
      shiny::numericInput(ns("n"), "Number of departments", 4, min = 2, max = 15, step = 1),
      shiny::textInput(ns("names"), "Department names (optional)", placeholder = "e.g. Receiving, Milling, Assembly"),
      shiny::numericInput(ns("unit_cost"), "Cost per unit distance (per trip)", 1, min = 0),
      shiny::numericInput(ns("top_n"), "Number of largest cells to highlight", 3, min = 0, max = 50, step = 1),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("From-to chart", "Each cell holds the trips (or distance) from the row department to the column department. Cost = trips x distance x cost per unit distance."),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Trips (from row to column)"), pp_grid_ui(ns("trips"))),
        shiny::column(6, shiny::h4("Distances"), pp_grid_ui(ns("dist")))),
      shiny::uiOutput(ns("status")),
      shiny::h4("Cost matrix"),
      shiny::uiOutput(ns("cost_matrix")),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Largest cells"), shiny::uiOutput(ns("top_table"))),
        shiny::column(6, shiny::h4("Cost heat map"), shiny::plotOutput(ns("heatmap"), height = "320px"))),
      pp_download_ui(ns, "dl", "Download cost matrix")))
}

fl_fromto_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    labels <- shiny::reactive({
      n <- pp_count(input$n, 2, 15)
      if (is.null(n)) return(character())
      fac_labels(input$names, n, "letters")
    })
    trips <- pp_grid_server("trips", labels, labels, corner = "From \\ To", placeholder = "0")
    dist <- pp_grid_server("dist", labels, labels, corner = "From \\ To", placeholder = "0")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "n", value = 4)
      shiny::updateTextInput(session, "names", value = "")
      shiny::updateNumericInput(session, "unit_cost", value = 2)
      trips$set(matrix(c(0, 20, 30, 10, 10, 0, 15, 25, 5, 25, 0, 40, 15, 5, 10, 0), 4, byrow = TRUE))
      dist$set(matrix(c(0, 10, 20, 30, 10, 0, 10, 20, 20, 10, 0, 10, 30, 20, 10, 0), 4, byrow = TRUE))
    })
    blank_to_zero <- function(m) { m[!nzchar(trimws(m))] <- "0"; m }
    result <- shiny::reactive({
      tryCatch({
        if (!length(labels())) pp_stop("Enter a whole number of departments between 2 and 15.")
        t <- fac_parse_matrix(blank_to_zero(trips$values()), "trip matrix")
        d <- fac_parse_matrix(blank_to_zero(dist$values()), "distance matrix")
        if (sum(t) <= 0) pp_stop("Enter the number of trips between departments.")
        unit <- input$unit_cost
        if (is.null(unit) || !is.finite(unit) || unit < 0) pp_stop("Enter a non-negative cost per unit distance.")
        top <- pp_count(input$top_n, 0, 50)
        if (is.null(top)) pp_stop("Enter a whole number of cells to highlight (0-50).")
        fac_from_to(t, d, unit, top)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      worst <- r$top
      text <- if (nrow(worst)) sprintf("Total material handling cost is %s. The largest cell is %s -> %s (%s, %s%% of the total).",
        pp_num(r$total), worst$From[1], worst$To[1], pp_num(worst$Cost[1]), pp_num(worst$`Share of total (%)`[1], 1)) else
        sprintf("Total material handling cost is %s.", pp_num(r$total))
      pp_summary_box(text, shiny::tags$br(), shiny::tags$small("Blank cells count as zero. Highlighted cells are the largest costs; place those department pairs close together."))
    })
    output$cost_matrix <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_matrix_html(r$cost, highlight = r$highlight, row_totals = r$row_totals, col_totals = r$col_totals,
                     total = r$total, corner = "From \\ To")
    })
    output$top_table <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      if (!nrow(r$top)) return(shiny::p("No cells to highlight."))
      pp_df_html(r$top)
    })
    output$heatmap <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      d <- expand.grid(From = rownames(r$cost), To = colnames(r$cost), stringsAsFactors = FALSE)
      d$Cost <- as.vector(r$cost)
      d$From <- factor(d$From, rev(rownames(r$cost))); d$To <- factor(d$To, colnames(r$cost))
      ggplot2::ggplot(d, ggplot2::aes(To, From, fill = Cost)) +
        ggplot2::geom_tile(colour = "white", linewidth = 1) +
        ggplot2::geom_text(ggplot2::aes(label = pp_num(Cost, 0)), size = 3.6, colour = "#1e1b3a") +
        ggplot2::scale_fill_gradient(low = "#f4f3fc", high = "#f0743e") +
        ggplot2::labs(x = "To", y = "From", fill = "Cost") + pp_theme() +
        ggplot2::theme(legend.position = "right", panel.grid = ggplot2::element_blank())
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      m <- cbind(as.data.frame(r$cost, check.names = FALSE), Total = r$row_totals)
      m <- rbind(m, Total = c(r$col_totals, r$total))
      list(`Cost matrix` = cbind(`From \\ To` = rownames(m), m), `Largest cells` = r$top)
    }, "from_to_chart")
  })
}

# ---------------------------------------------------------------------
# Assignment model (Hungarian method)
# ---------------------------------------------------------------------

fl_assign_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Problem size"),
      shiny::numericInput(ns("machines"), "Number of machines", 4, min = 1, max = 12, step = 1),
      shiny::numericInput(ns("locations"), "Number of locations", 5, min = 1, max = 12, step = 1),
      shiny::textInput(ns("machine_names"), "Machine names (optional)"),
      shiny::textInput(ns("location_names"), "Location names (optional)"),
      shiny::helpText("If there are more locations than machines, dummy machines with zero cost are added."),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("Assignment model", "Enter the cost of placing each machine at each location. Type M for a pair that is not allowed. The Hungarian method finds the assignment with the lowest total cost."),
      shiny::h4("Cost matrix (machine x location)"),
      pp_grid_ui(ns("cost")),
      shiny::uiOutput(ns("status")),
      shiny::fluidRow(
        shiny::column(5, shiny::h4("Optimal assignment"), shiny::uiOutput(ns("assignment"))),
        shiny::column(7, shiny::h4("Assigned cells"), shiny::uiOutput(ns("final")))),
      shiny::h4("Hungarian method steps"),
      shiny::uiOutput(ns("steps")),
      pp_download_ui(ns, "dl", "Download assignment")))
}

fl_assign_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    machines <- shiny::reactive({
      n <- pp_count(input$machines, 1, 12)
      if (is.null(n)) character() else fac_labels(input$machine_names, n, "Machine")
    })
    locations <- shiny::reactive({
      n <- pp_count(input$locations, 1, 12)
      if (is.null(n)) character() else fac_labels(input$location_names, n, "Location")
    })
    cost <- pp_grid_server("cost", machines, locations, corner = "Machine \\ Location")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "machines", value = 4)
      shiny::updateNumericInput(session, "locations", value = 5)
      shiny::updateTextInput(session, "machine_names", value = "")
      shiny::updateTextInput(session, "location_names", value = "")
      cost$set(matrix(c("14", "5", "8", "7", "12",
                        "2", "12", "6", "5", "9",
                        "7", "8", "3", "9", "M",
                        "2", "4", "6", "10", "7"), 4, byrow = TRUE))
    })
    result <- shiny::reactive({
      tryCatch({
        if (!length(machines()) || !length(locations())) pp_stop("Enter whole numbers of machines and locations (1-12).")
        m <- fac_parse_matrix(cost$values(), "cost matrix", allow_m = TRUE)
        r <- fac_hungarian(m, attr(m, "forbidden"))
        r
      }, error = identity)
    })
    display_of <- function(r, values) {
      text <- matrix(pp_num(values, 2, trim = TRUE), nrow(values))
      text[r$forbidden] <- "M"
      text
    }
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      pairs <- paste(sprintf("%s -> %s", r$table$Machine, r$table$Location), collapse = ", ")
      extra <- if (r$dummy > 0) sprintf(" %d dummy machine%s added; unused location%s: %s.", r$dummy,
        if (r$dummy > 1) "s were" else " was", if (length(r$unused_locations) > 1) "s" else "",
        paste(r$unused_locations, collapse = ", ")) else ""
      pp_summary_box(sprintf("Minimum total cost is %s with %s.%s", pp_num(r$total, 2, trim = TRUE), pairs, extra))
    })
    output$assignment <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      t <- r$table
      t <- rbind(t, data.frame(Machine = "Total", Location = "", Cost = r$total))
      pp_df_html(t, highlight_row = nrow(t))
    })
    output$final <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_matrix_html(r$original, highlight = r$assigned, display = display_of(r, r$original), corner = "Machine \\ Location")
    })
    output$steps <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      shiny::tagList(lapply(seq_along(r$steps), function(k) {
        s <- r$steps[[k]]
        shiny::div(class = "pp-step",
          shiny::tags$h5(s$title), shiny::p(class = "pp-step-note", s$note),
          pp_matrix_html(s$matrix, display = display_of(r, s$matrix), cover_rows = s$cover_rows,
                         cover_cols = s$cover_cols, highlight = if (k == length(r$steps)) r$assigned else NULL))
      }), shiny::p(class = "text-muted", "Shaded rows and columns are the covering lines; darker cells are covered twice. In the final step the highlighted zeros form the optimal assignment."))
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      list(Assignment = rbind(r$table, data.frame(Machine = "Total", Location = "", Cost = r$total)))
    }, "assignment")
  })
}

# ---------------------------------------------------------------------
# Pairwise exchange (CRAFT idea)
# ---------------------------------------------------------------------

fl_craft_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Layout size"),
      shiny::numericInput(ns("n"), "Number of departments", 6, min = 2, max = 12, step = 1),
      shiny::textInput(ns("names"), "Department names (optional)"),
      shiny::radioButtons(ns("flow_mode"), "Flow matrix entry",
        c("From-to (every cell counts)" = "from_to", "Each pair once (upper triangle only)" = "pairs")),
      shiny::helpText("Distances between centroids are rectilinear: |x1 - x2| + |y1 - y2|."),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("Pairwise exchange", "Total cost = sum of flow x rectilinear distance. Every pair of departments is tried by swapping their centroids; the best exchange is applied and the search repeats until no exchange lowers the cost."),
      shiny::fluidRow(
        shiny::column(4, shiny::h4("Department centroids"), pp_grid_ui(ns("xy"))),
        shiny::column(8, shiny::h4("Flow between departments"), pp_grid_ui(ns("flow")))),
      shiny::uiOutput(ns("status")),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Final layout"), shiny::uiOutput(ns("positions"))),
        shiny::column(6, shiny::h4("Initial and final centroids"), shiny::plotOutput(ns("plot"), height = "330px"))),
      shiny::h4("Exchanges evaluated in each iteration"),
      shiny::uiOutput(ns("iterations")),
      pp_download_ui(ns, "dl", "Download iterations")))
}

fl_craft_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    labels <- shiny::reactive({
      n <- pp_count(input$n, 2, 12)
      if (is.null(n)) character() else fac_labels(input$names, n, "letters")
    })
    xy <- pp_grid_server("xy", labels, function() c("x", "y"), corner = "Dept.")
    flow <- pp_grid_server("flow", labels, labels, corner = "From \\ To", placeholder = "0")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "n", value = 6)
      shiny::updateTextInput(session, "names", value = "")
      shiny::updateRadioButtons(session, "flow_mode", selected = "from_to")
      xy$set(cbind(c(10, 30, 50, 10, 30, 50), c(10, 10, 10, 30, 30, 30)))
      f <- matrix(0, 6, 6)
      f[1, 6] <- 50; f[2, 4] <- 40; f[3, 5] <- 5; f[1, 2] <- 10; f[4, 5] <- 30; f[6, 3] <- 20
      xy_flow <- f; xy_flow[] <- as.character(f); xy_flow[f == 0] <- ""
      flow$set(xy_flow)
    })
    result <- shiny::reactive({
      tryCatch({
        lab <- labels()
        if (!length(lab)) pp_stop("Enter a whole number of departments between 2 and 12.")
        p <- fac_parse_matrix(xy$values(), "centroid table", allow_negative = TRUE)
        f <- flow$values(); f[!nzchar(trimws(f))] <- "0"
        f <- fac_parse_matrix(f, "flow matrix")
        f <- fac_flow_matrix(unclass(f), input$flow_mode)
        if (sum(f) <= 0) pp_stop("Enter the flows between departments.")
        fac_pairwise_exchange(p[, 1], p[, 2], f, lab)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      applied <- Filter(function(it) it$applied, r$iterations)
      moves <- if (length(applied)) paste(vapply(applied, `[[`, character(1), "exchange"), collapse = ", then ") else "none"
      saving <- r$initial_cost - r$final_cost
      pp_summary_box(sprintf("Total cost falls from %s to %s (saving %s, %s%%) after %d exchange%s: %s. No further pairwise exchange lowers the cost.",
        pp_num(r$initial_cost), pp_num(r$final_cost), pp_num(saving),
        pp_num(if (r$initial_cost > 0) 100 * saving / r$initial_cost else 0, 1),
        length(applied), if (length(applied) == 1L) "" else "s", moves))
    })
    output$positions <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_df_html(r$positions)
    })
    output$iterations <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      shiny::tagList(lapply(r$iterations, function(it) {
        note <- if (it$applied) sprintf("Current cost %s. Best exchange: %s (cost %s) - applied.",
          pp_num(it$start_cost), it$exchange, pp_num(it$candidates$`Total cost after exchange`[it$best])) else
          sprintf("Current cost %s. No exchange lowers the cost - stop.", pp_num(it$start_cost))
        shiny::div(class = "pp-step", shiny::tags$h5(sprintf("Iteration %d", it$iteration)),
          shiny::p(class = "pp-step-note", note),
          pp_df_html(it$candidates, highlight_row = if (it$applied) it$best else NULL))
      }))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      p <- r$positions
      d <- rbind(data.frame(Layout = "Initial layout", Department = p$Department, x = p$`Initial x`, y = p$`Initial y`),
                 data.frame(Layout = "Final layout", Department = p$Department, x = p$`Final x`, y = p$`Final y`))
      d$Layout <- factor(d$Layout, c("Initial layout", "Final layout"))
      ggplot2::ggplot(d, ggplot2::aes(x, y)) +
        ggplot2::geom_point(size = 11, shape = 22, fill = "#eceafd", colour = "#5b4bdb", stroke = 1.2) +
        ggplot2::geom_text(ggplot2::aes(label = Department), fontface = "bold", colour = "#1e1b3a") +
        ggplot2::facet_wrap(~Layout) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.18)) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.18)) +
        ggplot2::labs(x = "x", y = "y") + pp_theme()
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      steps <- do.call(rbind, lapply(r$iterations, function(it) cbind(Iteration = it$iteration,
        `Current cost` = it$start_cost, it$candidates, Applied = ifelse(seq_len(nrow(it$candidates)) == it$best & it$applied, "Yes", ""),
        check.names = FALSE)))
      list(Iterations = steps, `Final layout` = r$positions)
    }, "pairwise_exchange")
  })
}
