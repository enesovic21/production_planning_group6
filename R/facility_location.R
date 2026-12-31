# Facility Location module: weighted factor rating, break-even analysis,
# load-distance with centre of gravity, and the single new facility problem.

facility_location_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Facility Location"),
    pp_presentation_hint("Location tools", "Compare candidate sites by weighted factors and costs, score sites by load x distance, or find the best location for a single new facility."),
    shiny::tabsetPanel(id = ns("tabs"),
      shiny::tabPanel("Factor Rating & Break-Even",
        shiny::tabsetPanel(id = ns("rating_tabs"), type = "pills",
          shiny::tabPanel("(i) Weighted factor rating", fc_rating_ui(ns("rating"))),
          shiny::tabPanel("(ii) Break-even analysis", fc_breakeven_ui(ns("breakeven"))))),
      shiny::tabPanel("Load-Distance & Centre of Gravity", fc_load_ui(ns("load"))),
      shiny::tabPanel("Single New Facility", fc_single_ui(ns("single")))))
}

facility_location_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    fc_rating_server("rating")
    fc_breakeven_server("breakeven")
    fc_load_server("load")
    fc_single_server("single")
  })
}

# ---------------------------------------------------------------------
# (i) Weighted factor rating
# ---------------------------------------------------------------------

fc_rating_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Problem size"),
      shiny::numericInput(ns("factors"), "Number of factors", 4, min = 1, max = 15, step = 1),
      shiny::numericInput(ns("sites"), "Number of candidate sites", 3, min = 2, max = 10, step = 1),
      shiny::textInput(ns("factor_names"), "Factor names (optional)", placeholder = "e.g. Labour cost, Market access"),
      shiny::textInput(ns("site_names"), "Site names (optional)"),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("Weighted factor rating", "Give each factor a weight and score every site on each factor (for example 0-100). Weighted score = sum of weight x score; the highest score ranks first."),
      shiny::h4("Weights and scores"),
      pp_grid_ui(ns("scores")),
      shiny::uiOutput(ns("status")),
      shiny::fluidRow(
        shiny::column(7, shiny::h4("Weighted scores"), shiny::uiOutput(ns("weighted"))),
        shiny::column(5, shiny::h4("Ranking"), shiny::uiOutput(ns("ranking")))),
      shiny::plotOutput(ns("plot"), height = "300px"),
      pp_download_ui(ns, "dl", "Download rating")))
}

fc_rating_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    factors <- shiny::reactive({
      n <- pp_count(input$factors, 1, 15)
      if (is.null(n)) character() else fac_labels(input$factor_names, n, "Factor")
    })
    sites <- shiny::reactive({
      n <- pp_count(input$sites, 2, 10)
      if (is.null(n)) character() else fac_labels(input$site_names, n, "Site")
    })
    grid <- pp_grid_server("scores", factors, shiny::reactive(if (length(sites())) c("Weight", sites()) else character()),
                           corner = "Factor")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "factors", value = 4)
      shiny::updateNumericInput(session, "sites", value = 3)
      shiny::updateTextInput(session, "factor_names", value = "Labour cost, Market access, Transport, Quality of life")
      shiny::updateTextInput(session, "site_names", value = "Famagusta, Nicosia, Kyrenia")
      grid$set(matrix(c(0.35, 70, 60, 85,
                        0.30, 80, 90, 60,
                        0.20, 75, 85, 70,
                        0.15, 90, 70, 95), 4, byrow = TRUE))
    })
    result <- shiny::reactive({
      tryCatch({
        if (!length(factors()) || !length(sites())) pp_stop("Enter whole numbers of factors (1-15) and sites (2-10).")
        m <- fac_parse_matrix(grid$values(), "weights and scores table")
        fac_factor_rating(m[, 1], m[, -1, drop = FALSE], factors(), sites())
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      note <- if (abs(r$weight_sum - 1) > 1e-9 && abs(r$weight_sum - 100) > 1e-9)
        sprintf(" Note: the weights add up to %s (usually 1 or 100); the ranking is not affected.", pp_num(r$weight_sum, 2, trim = TRUE)) else ""
      second <- if (nrow(r$ranking) > 1) sprintf(", ahead of %s (%s)", r$ranking$Site[2], pp_num(r$ranking$`Weighted score`[2])) else ""
      pp_summary_box(sprintf("Choose %s: it has the highest weighted score (%s)%s.%s",
        paste(r$best, collapse = " and "), pp_num(max(r$total)), second, note))
    })
    output$weighted <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_matrix_html(r$weighted, col_totals = r$total, corner = "Weight x score", total_label = "Total")
    })
    output$ranking <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_df_html(r$ranking, highlight_row = which(r$ranking$Rank == 1L))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      d <- data.frame(Site = factor(names(r$total), names(r$total)), Score = r$total,
                      Best = ifelse(names(r$total) %in% r$best, "Best site", "Other site"))
      ggplot2::ggplot(d, ggplot2::aes(Site, Score, fill = Best)) +
        ggplot2::geom_col(width = 0.6) +
        ggplot2::geom_text(ggplot2::aes(label = pp_num(Score)), vjust = -0.4, colour = "#1e1b3a") +
        ggplot2::scale_fill_manual(values = c("Best site" = "#5b4bdb", "Other site" = "#c9c3f0")) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
        ggplot2::labs(x = NULL, y = "Weighted score", fill = NULL, title = "Weighted score by site") + pp_theme()
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      w <- as.data.frame(r$weighted, check.names = FALSE)
      list(`Weighted scores` = cbind(Factor = rownames(r$weighted), w), Ranking = r$ranking)
    }, "factor_rating")
  })
}

# ---------------------------------------------------------------------
# (ii) Break-even analysis
# ---------------------------------------------------------------------

fc_breakeven_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Sites"),
      shiny::numericInput(ns("sites"), "Number of candidate sites", 3, min = 2, max = 10, step = 1),
      shiny::textInput(ns("site_names"), "Site names (optional)"),
      shiny::numericInput(ns("volume"), "Planned volume (units per year)", NA_real_, min = 0),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("Break-even analysis", "Total cost = fixed cost + variable cost x volume. Where two cost lines cross, the cheaper site changes."),
      shiny::h4("Fixed and variable costs"),
      pp_grid_ui(ns("costs")),
      shiny::uiOutput(ns("status")),
      shiny::plotOutput(ns("plot"), height = "380px"),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Crossover volumes"), shiny::uiOutput(ns("crossovers"))),
        shiny::column(6, shiny::h4("Cheapest site by volume"), shiny::uiOutput(ns("envelope")))),
      shiny::h4("Costs at the planned volume"), shiny::uiOutput(ns("at_volume")),
      pp_download_ui(ns, "dl", "Download break-even tables")))
}

fc_breakeven_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    sites <- shiny::reactive({
      n <- pp_count(input$sites, 2, 10)
      if (is.null(n)) character() else fac_labels(input$site_names, n, "Site")
    })
    grid <- pp_grid_server("costs", sites, function() c("Fixed cost (per year)", "Variable cost (per unit)"), corner = "Site")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "sites", value = 3)
      shiny::updateTextInput(session, "site_names", value = "Akron, Bowling Green, Chicago")
      shiny::updateNumericInput(session, "volume", value = 2000)
      grid$set(matrix(c(30000, 75, 60000, 45, 110000, 25), 3, byrow = TRUE))
    })
    result <- shiny::reactive({
      tryCatch({
        if (!length(sites())) pp_stop("Enter a whole number of sites between 2 and 10.")
        m <- fac_parse_matrix(grid$values(), "cost table")
        v <- input$volume
        if (!is.null(v) && length(v) == 1L && !is.na(v) && v < 0) pp_stop("The planned volume cannot be negative.")
        fac_breakeven(m[, 1], m[, 2], sites(), if (is.null(v)) NA_real_ else v)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      ranges <- paste(sprintf("%s for %s", r$envelope$`Cheapest site`,
        ifelse(is.finite(r$envelope$`To volume`), sprintf("%s-%s units", pp_num(r$envelope$`From volume`, 0), pp_num(r$envelope$`To volume`, 0)),
               sprintf("more than %s units", pp_num(r$envelope$`From volume`, 0)))), collapse = "; ")
      head <- if (length(r$cheapest)) sprintf("At %s units per year the cheapest site is %s (total cost %s). ",
        pp_num(r$volume, 0), paste(r$cheapest, collapse = " and "), pp_num(r$at_volume$`Total cost at volume`[1])) else
        "Enter a planned volume to see the cheapest site. "
      pp_summary_box(paste0(head, "Cheapest site by volume: ", ranges, "."))
    })
    output$crossovers <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      if (!nrow(r$crossovers)) return(shiny::p("The cost lines do not cross at a positive volume."))
      pp_df_html(r$crossovers)
    })
    output$envelope <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      e <- r$envelope
      e$`To volume` <- ifelse(is.finite(e$`To volume`), pp_num(e$`To volume`, 2, TRUE), "and above")
      pp_df_html(e)
    })
    output$at_volume <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      if (is.null(r$at_volume)) return(shiny::p(class = "text-muted", "Enter a planned volume."))
      pp_df_html(r$at_volume, highlight_row = which(r$at_volume$Site %in% r$cheapest))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      top <- max(c(r$crossovers$`Crossover volume`, if (is.finite(r$volume)) r$volume, 1), na.rm = TRUE) * 1.4
      v <- seq(0, top, length.out = 200)
      d <- do.call(rbind, lapply(seq_along(r$sites), function(i)
        data.frame(Site = r$sites[i], Volume = v, Cost = r$fixed[i] + r$variable[i] * v)))
      d$Site <- factor(d$Site, r$sites)
      p <- ggplot2::ggplot(d, ggplot2::aes(Volume, Cost, colour = Site)) +
        ggplot2::geom_line(linewidth = 1.2) +
        ggplot2::scale_colour_manual(values = unname(rep(pp_palette, length.out = length(r$sites)))) +
        ggplot2::scale_y_continuous(labels = function(x) pp_num(x, 0)) +
        ggplot2::scale_x_continuous(labels = function(x) pp_num(x, 0)) +
        ggplot2::labs(x = "Volume (units per year)", y = "Total annual cost", colour = NULL,
                      title = "Total cost lines") + pp_theme()
      if (nrow(r$crossovers)) p <- p + ggplot2::geom_point(data = r$crossovers,
        ggplot2::aes(`Crossover volume`, `Total cost at crossover`), inherit.aes = FALSE, size = 3, colour = "#1e1b3a")
      if (is.finite(r$volume)) p <- p + ggplot2::geom_vline(xintercept = r$volume, linetype = "dashed", colour = "#d1477a") +
        ggplot2::annotate("label", x = r$volume, y = max(d$Cost), label = sprintf("Planned volume %s", pp_num(r$volume, 0)),
                          hjust = -0.05, size = 3.4, colour = "#d1477a")
      p
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      out <- list(`Crossover volumes` = r$crossovers, `Cheapest site by volume` = r$envelope)
      if (!is.null(r$at_volume)) out$`Costs at planned volume` <- r$at_volume
      out
    }, "break_even")
  })
}

# ---------------------------------------------------------------------
# Load-distance and centre of gravity
# ---------------------------------------------------------------------

fc_load_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Points"),
      shiny::numericInput(ns("points"), "Number of existing points", 5, min = 1, max = 30, step = 1),
      shiny::numericInput(ns("sites"), "Number of candidate sites", 3, min = 1, max = 15, step = 1),
      shiny::radioButtons(ns("metric"), "Distance measure",
        c("Rectilinear |dx| + |dy|" = "rectilinear", "Euclidean (straight line)" = "euclidean")),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("Load-distance", "Score of a site = sum of load x distance to every existing point. The lowest score is best. The centre of gravity is the load-weighted average of the x and y coordinates."),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Existing points and loads"), pp_grid_ui(ns("pts"))),
        shiny::column(6, shiny::h4("Candidate sites"), pp_grid_ui(ns("cand")))),
      shiny::uiOutput(ns("status")),
      shiny::fluidRow(
        shiny::column(6, shiny::h4("Load-distance scores"), shiny::uiOutput(ns("table")),
                      shiny::uiOutput(ns("gravity"))),
        shiny::column(6, shiny::plotOutput(ns("plot"), height = "380px"))),
      pp_download_ui(ns, "dl", "Download scores")))
}

fc_load_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    points <- shiny::reactive({
      n <- pp_count(input$points, 1, 30)
      if (is.null(n)) character() else paste("Point", seq_len(n))
    })
    sites <- shiny::reactive({
      n <- pp_count(input$sites, 1, 15)
      if (is.null(n)) character() else paste("Site", LETTERS[seq_len(min(n, 26))])
    })
    pts <- pp_grid_server("pts", points, function() c("x", "y", "Load"), corner = "")
    cand <- pp_grid_server("cand", sites, function() c("x", "y"), corner = "")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "points", value = 5)
      shiny::updateNumericInput(session, "sites", value = 3)
      pts$set(matrix(c(2, 10, 200, 10, 6, 150, 4, 1, 300, 8, 3, 100, 6, 8, 250), 5, byrow = TRUE))
      cand$set(matrix(c(5, 4, 7, 7, 3, 6), 3, byrow = TRUE))
    })
    result <- shiny::reactive({
      tryCatch({
        if (!length(points()) || !length(sites())) pp_stop("Enter whole numbers of points (1-30) and candidate sites (1-15).")
        p <- fac_parse_matrix(pts$values(), "points table", allow_negative = TRUE)
        if (any(p[, 3] < 0)) pp_stop("Loads cannot be negative.")
        cm <- fac_parse_matrix(cand$values(), "candidate sites table", allow_negative = TRUE)
        fac_load_distance(p[, 1], p[, 2], p[, 3], cm[, 1], cm[, 2], sites(), input$metric)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      best <- r$table[r$table$Rank == 1L, , drop = FALSE]
      pp_summary_box(sprintf("%s has the lowest %s load-distance score (%s). The centre of gravity is at (%s, %s) with a score of %s.",
        paste(best$Site, collapse = " and "), r$metric, pp_num(best$`Load-distance score`[1]),
        pp_num(r$gravity[["x"]], 3, trim = TRUE), pp_num(r$gravity[["y"]], 3, trim = TRUE), pp_num(r$gravity_score)))
    })
    output$table <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_df_html(r$table, highlight_row = which(r$table$Rank == 1L))
    })
    output$gravity <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      shiny::p(class = "pp-step-note", sprintf("Centre of gravity: x* = sum(l x) / sum(l) = %s, y* = sum(l y) / sum(l) = %s.",
        pp_num(r$gravity[["x"]], 4, trim = TRUE), pp_num(r$gravity[["y"]], 4, trim = TRUE)))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      p <- fac_parse_matrix(pts$values(), "points table", allow_negative = TRUE)
      d <- data.frame(x = p[, 1], y = p[, 2], Load = p[, 3], label = points())
      best <- r$table$Rank == 1L
      ggplot2::ggplot() +
        ggplot2::geom_point(data = d, ggplot2::aes(x, y, size = Load), colour = "#5b4bdb", alpha = 0.55) +
        ggplot2::geom_text(data = d, ggplot2::aes(x, y, label = label), vjust = -1.4, size = 3.2, colour = "#3b3860") +
        ggplot2::geom_point(data = r$table, ggplot2::aes(x, y), shape = 24, size = 4,
                            fill = ifelse(best, "#f0743e", "#ffffff"), colour = "#1e1b3a") +
        ggplot2::geom_text(data = r$table, ggplot2::aes(x, y, label = Site), vjust = 2, size = 3.4, fontface = "bold") +
        ggplot2::annotate("point", x = r$gravity[["x"]], y = r$gravity[["y"]], shape = 8, size = 5, colour = "#d1477a", stroke = 1.3) +
        ggplot2::annotate("text", x = r$gravity[["x"]], y = r$gravity[["y"]], label = "Centre of gravity",
                          vjust = 2.2, colour = "#d1477a", size = 3.4) +
        ggplot2::scale_size_continuous(range = c(3, 12)) +
        ggplot2::labs(title = "Points, candidate sites and centre of gravity", size = "Load") + pp_theme()
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      list(Scores = r$table, `Centre of gravity` = data.frame(x = r$gravity[["x"]], y = r$gravity[["y"]],
           `Load-distance score` = r$gravity_score, check.names = FALSE))
    }, "load_distance")
  })
}

# ---------------------------------------------------------------------
# Single new facility: rectilinear (weighted median) and Euclidean (Weiszfeld)
# ---------------------------------------------------------------------

fc_single_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    fl_sidebar(
      shiny::h4("Existing facilities"),
      shiny::numericInput(ns("points"), "Number of existing facilities", 5, min = 1, max = 30, step = 1),
      shiny::h4("Weiszfeld settings"),
      shiny::numericInput(ns("tolerance"), "Stop when the step is smaller than", 0.001, min = 0),
      shiny::numericInput(ns("max_iter"), "Maximum iterations", 100, min = 1, max = 5000, step = 1),
      pp_example_button(ns)),
    shiny::mainPanel(width = 9,
      pp_presentation_hint("Single new facility", "Minimise the total weighted distance to the existing facilities. Rectilinear distance: the weighted median of x and of y. Euclidean distance: Weiszfeld iterations starting from the centre of gravity."),
      shiny::h4("Existing facilities and weights"),
      pp_grid_ui(ns("pts")),
      shiny::uiOutput(ns("status")),
      shiny::h4("Rectilinear distance - weighted median rule"),
      shiny::fluidRow(
        shiny::column(6, shiny::uiOutput(ns("median_x"))),
        shiny::column(6, shiny::uiOutput(ns("median_y")))),
      shiny::h4("Euclidean distance - Weiszfeld iterations"),
      shiny::fluidRow(
        shiny::column(6, shiny::uiOutput(ns("weiszfeld"))),
        shiny::column(6, shiny::plotOutput(ns("plot"), height = "400px"))),
      pp_download_ui(ns, "dl", "Download solution")))
}

fc_single_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    points <- shiny::reactive({
      n <- pp_count(input$points, 1, 30)
      if (is.null(n)) character() else paste("Facility", seq_len(n))
    })
    pts <- pp_grid_server("pts", points, function() c("x", "y", "Weight"), corner = "")
    shiny::observeEvent(input$example, {
      shiny::updateNumericInput(session, "points", value = 5)
      pts$set(matrix(c(2, 2, 6, 10, 2, 4, 8, 6, 3, 4, 10, 5, 12, 12, 2), 5, byrow = TRUE))
    })
    result <- shiny::reactive({
      tryCatch({
        if (!length(points())) pp_stop("Enter a whole number of existing facilities between 1 and 30.")
        p <- fac_parse_matrix(pts$values(), "facility table", allow_negative = TRUE)
        if (any(p[, 3] < 0)) pp_stop("Weights cannot be negative.")
        tol <- input$tolerance
        iter <- pp_count(input$max_iter, 1, 5000)
        if (is.null(tol) || !is.finite(tol) || tol <= 0) pp_stop("Enter a positive stopping tolerance.")
        if (is.null(iter)) pp_stop("Enter a whole number of maximum iterations (1-5000).")
        list(points = p, rect = fac_rectilinear_minisum(p[, 1], p[, 2], p[, 3]),
             eucl = fac_weiszfeld(p[, 1], p[, 2], p[, 3], tol, iter))
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      rect <- r$rect
      span <- function(m, axis) if (m$tie) sprintf("%s in [%s, %s]", axis, pp_num(m$range[1], 2, TRUE), pp_num(m$range[2], 2, TRUE)) else
        sprintf("%s = %s", axis, pp_num(m$value, 2, TRUE))
      range_note <- if (rect$x$tie || rect$y$tie) sprintf(" Every point with %s and %s is equally good.", span(rect$x, "x"), span(rect$y, "y")) else ""
      e <- r$eucl
      status <- switch(e$status, converged = sprintf("converged after %d iterations", nrow(e$iterations) - 1L),
        at_point = if (isTRUE(e$point_optimal)) "stopped on an existing facility, which passes the optimality test" else "stopped on an existing facility",
        sprintf("reached the iteration limit (%d)", nrow(e$iterations) - 1L))
      pp_summary_box(
        sprintf("Rectilinear: locate at (%s, %s), total weighted distance %s.%s ", pp_num(rect$point[["x"]], 2, TRUE),
                pp_num(rect$point[["y"]], 2, TRUE), pp_num(rect$cost), range_note),
        shiny::tags$br(),
        sprintf("Euclidean: locate at (%s, %s), total weighted distance %s; Weiszfeld %s.",
                pp_num(e$point[["x"]], 4, TRUE), pp_num(e$point[["y"]], 4, TRUE), pp_num(e$cost, 4), status))
    })
    median_block <- function(m, axis) {
      shiny::tagList(pp_df_html(m$table, highlight_row = which(nzchar(m$table$Median))),
        shiny::p(class = "pp-step-note", sprintf("Half of the total weight = %s. The optimal %s is the first coordinate whose cumulative weight reaches this value: %s = %s%s.",
          pp_num(m$half, 2, TRUE), axis, axis, pp_num(m$value, 2, TRUE),
          if (m$tie) sprintf(" (cumulative weight equals exactly half, so any %s in [%s, %s] is optimal)", axis, pp_num(m$range[1], 2, TRUE), pp_num(m$range[2], 2, TRUE)) else "")))
    }
    output$median_x <- shiny::renderUI({ r <- result(); shiny::req(!inherits(r, "error")); median_block(r$rect$x, "x") })
    output$median_y <- shiny::renderUI({ r <- result(); shiny::req(!inherits(r, "error")); median_block(r$rect$y, "y") })
    output$weiszfeld <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      it <- r$eucl$iterations
      shiny::tagList(
        shiny::p(class = "pp-step-note", sprintf("Start (iteration 0) at the centre of gravity (%s, %s). Each step: x = sum(w a / d) / sum(w / d), y = sum(w b / d) / sum(w / d).",
          pp_num(r$eucl$gravity[["x"]], 4, TRUE), pp_num(r$eucl$gravity[["y"]], 4, TRUE))),
        shiny::div(class = "pp-scroll", pp_df_html(it, digits = 4, highlight_row = nrow(it))))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      d <- data.frame(x = r$points[, 1], y = r$points[, 2], Weight = r$points[, 3], label = points())
      path <- r$eucl$iterations
      opt <- data.frame(x = c(r$rect$point[["x"]], r$eucl$point[["x"]]), y = c(r$rect$point[["y"]], r$eucl$point[["y"]]),
                        Solution = c("Rectilinear optimum", "Euclidean optimum"))
      ggplot2::ggplot() +
        ggplot2::geom_point(data = d, ggplot2::aes(x, y, size = Weight), colour = "#5b4bdb", alpha = 0.5) +
        ggplot2::geom_text(data = d, ggplot2::aes(x, y, label = label), vjust = -1.5, size = 3.1, colour = "#3b3860") +
        ggplot2::geom_path(data = path, ggplot2::aes(x, y), colour = "#1aa39a", linewidth = 0.8,
                           arrow = grid::arrow(length = grid::unit(0.12, "inches"))) +
        ggplot2::geom_point(data = opt, ggplot2::aes(x, y, shape = Solution, colour = Solution), size = 4.5, stroke = 1.6) +
        ggplot2::scale_shape_manual(values = c("Rectilinear optimum" = 15, "Euclidean optimum" = 8)) +
        ggplot2::scale_colour_manual(values = c("Rectilinear optimum" = "#f0743e", "Euclidean optimum" = "#d1477a")) +
        ggplot2::scale_size_continuous(range = c(3, 12)) +
        ggplot2::labs(title = "Existing facilities and optimal locations", subtitle = "Purple path: Weiszfeld iterations",
                      shape = NULL, colour = NULL, size = "Weight") + pp_theme() +
        ggplot2::theme(legend.box = "vertical")
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      list(`Weighted median x` = r$rect$x$table, `Weighted median y` = r$rect$y$table,
           `Weiszfeld iterations` = r$eucl$iterations)
    }, "single_facility")
  })
}
