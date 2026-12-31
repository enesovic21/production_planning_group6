# Inventory Planning module (Assignment 5): item data upload, units and
# calendar, ABC analysis, EOQ with reorder point, EPQ, all-units quantity
# discount, newsvendor and a policy table for all uploaded items.
# Calculations are in inventory_core.R.

inv_fields <- c(item = "Item code column", demand = "Demand rate column", order_cost = "Order / setup cost K column",
                unit_cost = "Unit cost c column", holding = "Holding cost h column",
                production = "Production rate P column", lead_time = "Lead time column")

inv_example_items <- function() {
  data.frame(
    Item = c("BRG-201", "MTR-110", "SHF-020", "PLT-404", "GSK-310", "VLV-075", "CBL-150", "FLT-033", "SCR-008", "WSH-002"),
    `Annual demand` = c(3200, 850, 1200, 5400, 15000, 400, 2600, 900, 52000, 30000),
    `Unit cost` = c(42, 120, 25, 3.5, 1.2, 36, 4.2, 9.5, 0.05, 0.04),
    `Order cost` = c(50, 80, 40, 30, 25, 35, 20, 20, 15, 10),
    `Holding cost` = c(NA, NA, NA, NA, 0.30, NA, NA, NA, 0.01, NA),
    `Production rate` = c(NA, NA, 6000, 20000, NA, NA, NA, NA, NA, NA),
    `Lead time (weeks)` = c(2, 4, 3, 2, 1, 6, 2, 3, 1, 1),
    check.names = FALSE, stringsAsFactors = FALSE)
}

inv_display_unit <- function(years, working_days) {
  t <- inv_natural_time(years, working_days)
  factor <- switch(t$unit, "working day" = working_days, week = 52, month = 12, year = 1)
  list(factor = factor, label = paste0(t$unit, "s"))
}

inv_unit_name <- function(unit) switch(unit, day = "working day", unit)

inv_holding_inputs <- function(ns, mode = "direct") {
  shiny::tagList(
    shiny::radioButtons(ns("holding_mode"), "Holding cost entry",
      c("Enter h directly" = "direct", "Interest rate x unit cost (I x c)" = "rate"), selected = mode),
    shiny::conditionalPanel("input.holding_mode === 'direct'", ns = ns,
      shiny::numericInput(ns("h"), "Holding cost h (per unit per year)", NA_real_, min = 0)),
    shiny::conditionalPanel("input.holding_mode === 'rate'", ns = ns,
      shiny::numericInput(ns("rate"), "Interest rate I (per year, e.g. 0.25)", NA_real_, min = 0)))
}

inv_panel <- function(inputs, results) {
  shiny::fluidRow(
    shiny::column(3, shiny::div(class = "well pp-inputs", inputs)),
    shiny::column(9, class = "pp-results", results))
}

inv_calendar_values <- function(cal) {
  wd <- inv_check_calendar(cal$wd)
  list(wd = wd, demand = cal$demand, lead = cal$lead, cost = cal$cost,
       demand_py = inv_units_per_year(cal$demand, wd), lead_py = inv_units_per_year(cal$lead, wd),
       cost_py = inv_units_per_year(cal$cost, wd))
}

inv_label_updates <- function(session, calendar, fields) {
  shiny::observe({
    cal <- calendar()
    d <- inv_unit_name(cal$demand); l <- inv_unit_name(cal$lead); cu <- inv_unit_name(cal$cost)
    up <- function(id, label) shiny::updateNumericInput(session, id, label = label)
    if ("demand" %in% fields) up("demand", sprintf("Demand rate λ (units per %s)", d))
    if ("production" %in% fields) up("production", sprintf("Production rate P (units per %s)", d))
    if ("lead_time" %in% fields) up("lead_time", sprintf("Lead time τ (%ss)", l))
    if ("holding" %in% fields) {
      up("h", sprintf("Holding cost h (per unit per %s)", cu))
      up("rate", sprintf("Interest rate I (per %s, e.g. 0.25)", cu))
    }
  })
}

# Fills single-item inputs from the item chosen in the item data panel.
inv_push_handler <- function(session, push, fields) {
  shiny::observeEvent(push(), {
    v <- push()
    set <- function(id, x) if (!is.null(x) && length(x) == 1L && is.finite(x)) shiny::updateNumericInput(session, id, value = x)
    if ("demand" %in% fields) set("demand", v$demand)
    if ("order_cost" %in% fields) set("order_cost", v$order_cost)
    if ("unit_cost" %in% fields) set("unit_cost", v$unit_cost)
    if ("production" %in% fields) set("production", v$production)
    if ("lead_time" %in% fields) shiny::updateNumericInput(session, "lead_time", value = if (is.finite(v$lead_time)) v$lead_time else 0)
    if ("holding" %in% fields) {
      if (is.finite(v$holding)) {
        shiny::updateRadioButtons(session, "holding_mode", selected = "direct")
        set("h", v$holding)
      } else if (is.finite(v$unit_cost) && is.finite(v$rate)) {
        shiny::updateRadioButtons(session, "holding_mode", selected = "rate")
        set("rate", v$rate)
      } else if (is.finite(v$unit_cost)) {
        shiny::updateRadioButtons(session, "holding_mode", selected = "rate")
      }
    }
  }, ignoreInit = TRUE)
}

inv_holding_annual <- function(input, cal) {
  inv_annual_holding(input$holding_mode, input$h, input$rate, input$unit_cost, cal$cost, cal$wd)
}

inv_optional_cost <- function(value, label) {
  if (is.null(value) || length(value) != 1L || is.na(value)) return(NA_real_)
  inv_check_value(value, label)
}

inv_conversion_note <- function(...) shiny::p(class = "pp-step-note pp-conversion", shiny::icon("right-left"), " ", ...)

# ---------------------------------------------------------------------
# Main module
# ---------------------------------------------------------------------

inventory_planning_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(width = 3, class = "pp-side",
      shiny::h4("Item data"),
      shiny::fileInput(ns("file"), "Upload item list (Excel or CSV)", accept = c(".xlsx", ".csv")),
      shiny::uiOutput(ns("sheet_ui")),
      shiny::tags$details(shiny::tags$summary("CSV import settings"),
        shiny::selectInput(ns("separator"), "CSV separator",
          c("Detect automatically" = "auto", "Comma" = ",", "Semicolon" = ";", "Tab" = "tab")),
        shiny::selectInput(ns("decimal"), "CSV decimal mark", c("Point (.)" = ".", "Comma (,)" = ","))),
      pp_example_button(ns, "example_items", "Load example item list"),
      shiny::uiOutput(ns("data_status")),
      shiny::uiOutput(ns("columns_ui")),
      shiny::uiOutput(ns("item_ui")),
      shiny::hr(),
      shiny::h4("Units & calendar"),
      shiny::numericInput(ns("working_days"), "Working days per year", NA_real_, min = 1, max = 366, step = 1),
      shiny::selectInput(ns("demand_unit"), "Demand and production rates are per", inv_time_units, selected = "year"),
      shiny::selectInput(ns("lead_unit"), "Lead time is given in", inv_time_units, selected = "week"),
      shiny::selectInput(ns("cost_unit"), "Holding cost h and interest rate I are per", inv_time_units, selected = "year"),
      shiny::helpText("Every value is converted to a yearly basis before the calculation: 1 year = the working days above = 52 weeks = 12 months.")),
    shiny::mainPanel(width = 9,
      shiny::h3("Inventory Planning"),
      pp_presentation_hint("Planner questions", "Enter or upload the item data. Each tab answers how much to order, when to order and what the policy costs."),
      shiny::tabsetPanel(id = ns("tabs"),
        shiny::tabPanel("ABC Analysis", inv_abc_ui(ns("abc"))),
        shiny::tabPanel("EOQ & Reorder Point", inv_eoq_ui(ns("eoq"))),
        shiny::tabPanel("Production Lot Size (EPQ)", inv_epq_ui(ns("epq"))),
        shiny::tabPanel("Quantity Discount", inv_discount_ui(ns("discount"))),
        shiny::tabPanel("Newsvendor", inv_news_ui(ns("news"))),
        shiny::tabPanel("Policy Table", inv_policy_ui(ns("policy"))))))
}

inventory_planning_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    source_data <- shiny::reactiveVal(NULL)
    is_excel <- shiny::reactive(!is.null(input$file) && tolower(tools::file_ext(input$file$name)) == "xlsx")
    sheets <- shiny::reactive({
      if (!is_excel()) return(character())
      tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) character())
    })
    output$sheet_ui <- shiny::renderUI({
      if (length(sheets()) > 1L) shiny::selectInput(session$ns("sheet"), "Excel worksheet", sheets())
    })
    shiny::observeEvent(list(input$file, input$sheet, input$separator, input$decimal), {
      shiny::req(input$file)
      data <- tryCatch({
        if (is_excel()) {
          s <- sheets()
          if (!length(s)) pp_stop("The Excel worksheets could not be read.")
          sheet <- if (!is.null(input$sheet) && input$sheet %in% s) input$sheet else s[1L]
          pp_read_dataset(input$file$datapath, input$file$name, sheet = sheet)
        } else pp_read_dataset(input$file$datapath, input$file$name, separator = input$separator, decimal = input$decimal)
      }, error = identity)
      source_data(data)
    })
    set_units <- function(demand = NULL, lead = NULL, cost = NULL, wd = NULL) {
      if (!is.null(demand)) shiny::updateSelectInput(session, "demand_unit", selected = demand)
      if (!is.null(lead)) shiny::updateSelectInput(session, "lead_unit", selected = lead)
      if (!is.null(cost)) shiny::updateSelectInput(session, "cost_unit", selected = cost)
      if (!is.null(wd)) shiny::updateNumericInput(session, "working_days", value = wd)
    }
    shiny::observeEvent(input$example_items, {
      source_data(inv_example_items())
      shiny::updateNumericInput(session, "policy-rate", value = 0.25)
      set_units("year", "week", "year", 250)
    })
    output$data_status <- shiny::renderUI({
      d <- source_data()
      if (is.null(d)) return(shiny::helpText("Columns: item code, demand rate, order or setup cost, unit cost, and optionally holding cost, production rate and lead time."))
      if (inherits(d, "error")) return(shiny::div(class = "alert alert-warning pp-alert", "Import failed. ", conditionMessage(d)))
      shiny::div(class = "pp-data-ok", shiny::icon("circle-check"), sprintf(" %d rows, %d columns loaded.", nrow(d), ncol(d)))
    })
    output$columns_ui <- shiny::renderUI({
      d <- source_data()
      if (!is.data.frame(d)) return(NULL)
      guesses <- inv_guess_columns(names(d))
      choices <- c("(not in file)" = "", stats::setNames(names(d), names(d)))
      shiny::tags$details(open = NA, class = "pp-columns", shiny::tags$summary("Column mapping"),
        lapply(names(inv_fields), function(f) shiny::selectInput(session$ns(paste0("col_", f)), inv_fields[[f]],
          choices, selected = guesses[[f]], selectize = FALSE)))
    })
    items_raw <- shiny::reactive({
      d <- source_data()
      if (is.null(d)) pp_stop("Upload an item list (Excel or CSV) or load the example item list in the Item data panel.")
      if (inherits(d, "error")) pp_stop(paste("Import failed.", conditionMessage(d)))
      cols <- lapply(stats::setNames(names(inv_fields), names(inv_fields)), function(f) {
        v <- input[[paste0("col_", f)]]
        if (is.null(v)) inv_guess_columns(names(d))[[f]] else v
      })
      if (!nzchar(cols$item)) pp_stop("Select the item code column in the Item data panel.")
      out <- data.frame(item = trimws(as.character(d[[cols$item]])), stringsAsFactors = FALSE)
      for (f in setdiff(names(inv_fields), "item")) {
        out[[f]] <- if (nzchar(cols[[f]]) && cols[[f]] %in% names(d)) inv_numeric_column(d[[cols[[f]]]]) else NA_real_
      }
      empty <- (is.na(out$item) | !nzchar(out$item) | out$item == "NA") &
        apply(as.matrix(out[, -1L, drop = FALSE]), 1L, function(r) all(is.na(r)))
      out <- out[!empty, , drop = FALSE]
      if (!nrow(out)) pp_stop("The item list has no rows.")
      attr(out, "columns") <- cols
      out
    })
    output$item_ui <- shiny::renderUI({
      items <- tryCatch(items_raw(), error = function(e) NULL)
      if (is.null(items)) return(NULL)
      shiny::tagList(
        shiny::selectInput(session$ns("item"), "Item for the single-item tabs", unique(items$item)),
        shiny::actionButton(session$ns("use_item"), "Use this item in EOQ, EPQ and discount tabs",
                            icon = shiny::icon("arrow-right"), class = "btn-primary btn-block"))
    })
    push <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$use_item, {
      items <- tryCatch(items_raw(), error = function(e) NULL)
      shiny::req(!is.null(items), input$item %in% items$item)
      row <- items[match(input$item, items$item), , drop = FALSE]
      push(c(as.list(row), list(rate = NA_real_, nonce = as.numeric(Sys.time()))))
      shiny::showNotification(sprintf("Item %s loaded into the EOQ, EPQ and quantity discount tabs.", input$item), type = "message")
    })
    calendar <- shiny::reactive(list(wd = input$working_days, demand = input$demand_unit,
                                     lead = input$lead_unit, cost = input$cost_unit))
    inv_abc_server("abc", items_raw, calendar)
    inv_eoq_server("eoq", calendar, push, set_units)
    inv_epq_server("epq", calendar, push, set_units)
    inv_discount_server("discount", calendar, push, set_units)
    inv_news_server("news")
    inv_policy_server("policy", items_raw, calendar)
  })
}

# ---------------------------------------------------------------------
# ABC analysis
# ---------------------------------------------------------------------

inv_abc_ui <- function(id) {
  ns <- shiny::NS(id)
  inv_panel(
    shiny::tagList(
      shiny::h4("Class limits"),
      shiny::p("The item list comes from the Item data panel (item code, demand rate, unit cost)."),
      shiny::numericInput(ns("a_limit"), "Class A: cumulative $ volume up to (%)", 80, min = 1, max = 99),
      shiny::numericInput(ns("b_limit"), "Class B: cumulative $ volume up to (%)", 95, min = 2, max = 100),
      shiny::helpText("An item is class A while its cumulative share is at most the A limit, class B up to the B limit, and class C after that.")),
    shiny::tagList(
      shiny::uiOutput(ns("status")),
      shiny::h4("Class summary"),
      shiny::uiOutput(ns("summary")),
      shiny::plotOutput(ns("pareto"), height = "400px"),
      shiny::h4("Items sorted by annual $ volume"),
      DT::DTOutput(ns("table")),
      pp_download_ui(ns, "dl", "Download ABC results")))
}

inv_abc_server <- function(id, items_raw, calendar) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactive({
      tryCatch({
        items <- items_raw()
        cal <- inv_calendar_values(calendar())
        cols <- attr(items, "columns")
        if (!nzchar(cols$demand)) pp_stop("Select the demand rate column in the Item data panel.")
        if (!nzchar(cols$unit_cost)) pp_stop("Select the unit cost column in the Item data panel.")
        a <- input$a_limit; b <- input$b_limit
        if (is.null(a) || is.null(b) || !is.finite(a) || !is.finite(b)) pp_stop("Enter both class limits.")
        r <- inv_abc(items$item, items$demand * cal$demand_py, items$unit_cost, a / 100, b / 100)
        r$converted <- cal$demand != "year"
        r$unit <- cal$demand
        r
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      s <- r$summary
      txt <- sprintf("Class A: %d of %d items (%s%% of items) give %s%% of the annual $ volume of %s. Control these items most closely; class C items (%d) give only %s%%.",
        s$Items[1], sum(s$Items), pp_num(s$`Items (%)`[1], 0), pp_num(s$`Volume (%)`[1], 1), pp_num(r$total),
        s$Items[3], pp_num(s$`Volume (%)`[3], 1))
      extra <- c(if (r$converted) sprintf("Demand per %s was converted to annual demand.", inv_unit_name(r$unit)),
                 if (length(r$duplicates)) sprintf("Duplicate item codes: %s.", paste(r$duplicates, collapse = ", ")))
      pp_summary_box(txt, if (length(extra)) shiny::tags$small(shiny::tags$br(), paste(extra, collapse = " ")))
    })
    output$summary <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      s <- r$summary
      s <- rbind(s, data.frame(Class = "Total", Items = sum(s$Items), `Items (%)` = 100, `Annual $ volume` = r$total,
                               `Volume (%)` = 100, check.names = FALSE))
      pp_df_html(s, digits = 1)
    })
    output$pareto <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      d <- r$table
      d$Item <- factor(d$Item, unique(d$Item))
      many <- nrow(d) > 40
      ggplot2::ggplot(d, ggplot2::aes(Item)) +
        ggplot2::geom_col(ggplot2::aes(y = `Share (%)`, fill = Class), width = 0.75) +
        ggplot2::geom_line(ggplot2::aes(y = `Cumulative (%)`, group = 1), colour = "#1e1b3a", linewidth = 1) +
        ggplot2::geom_point(ggplot2::aes(y = `Cumulative (%)`), colour = "#1e1b3a", size = if (many) 0.8 else 2) +
        ggplot2::geom_hline(yintercept = 100 * c(r$a_limit, r$b_limit), linetype = "dashed", colour = "#8b8aa3") +
        ggplot2::scale_fill_manual(values = c(A = "#5b4bdb", B = "#f0743e", C = "#c8c6d8"), drop = FALSE) +
        ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20),
          sec.axis = ggplot2::dup_axis(name = "Cumulative share (%)")) +
        ggplot2::labs(x = NULL, y = "Share of annual $ volume (%)", fill = "Class", title = "Pareto chart") +
        pp_theme() + ggplot2::theme(axis.text.x = if (many) ggplot2::element_blank() else
          ggplot2::element_text(angle = 45, hjust = 1))
    })
    output$table <- DT::renderDT({
      r <- result(); shiny::req(!inherits(r, "error"))
      t <- DT::formatStyle(pp_dt(r$table), "Class", fontWeight = "bold",
        color = DT::styleEqual(c("A", "B", "C"), c("#4535b8", "#c4521f", "#6b6888")))
      t
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      list(`ABC analysis` = r$table, `Class summary` = r$summary)
    }, "abc_analysis")
  })
}

# ---------------------------------------------------------------------
# EOQ and reorder point
# ---------------------------------------------------------------------

inv_eoq_ui <- function(id) {
  ns <- shiny::NS(id)
  inv_panel(
    shiny::tagList(
      shiny::h4("Item inputs"),
      shiny::numericInput(ns("demand"), "Demand rate λ (units per year)", NA_real_, min = 0),
      shiny::numericInput(ns("order_cost"), "Order cost K (per order)", NA_real_, min = 0),
      inv_holding_inputs(ns),
      shiny::numericInput(ns("unit_cost"), "Unit cost c (needed for I x c; optional otherwise)", NA_real_, min = 0),
      shiny::numericInput(ns("lead_time"), "Lead time τ (weeks)", NA_real_, min = 0),
      shiny::sliderInput(ns("cycles"), "Cycles shown in the plot", 2, 8, 4, step = 1),
      pp_example_button(ns)),
    shiny::tagList(
      shiny::uiOutput(ns("status")),
      shiny::uiOutput(ns("conversion")),
      shiny::h4("Policy table"),
      shiny::uiOutput(ns("table")),
      shiny::plotOutput(ns("plot"), height = "360px"),
      pp_download_ui(ns, "dl", "Download policy table")))
}

inv_eoq_server <- function(id, calendar, push, set_units) {
  shiny::moduleServer(id, function(input, output, session) {
    inv_label_updates(session, calendar, c("demand", "lead_time", "holding"))
    inv_push_handler(session, push, c("demand", "order_cost", "unit_cost", "lead_time", "holding"))
    shiny::observeEvent(input$example, {
      set_units(demand = "year", lead = "week", cost = "year", wd = 250)
      shiny::updateNumericInput(session, "demand", value = 3120)
      shiny::updateNumericInput(session, "order_cost", value = 40)
      shiny::updateRadioButtons(session, "holding_mode", selected = "rate")
      shiny::updateNumericInput(session, "rate", value = 0.25)
      shiny::updateNumericInput(session, "unit_cost", value = 12)
      shiny::updateNumericInput(session, "lead_time", value = 6)
    })
    result <- shiny::reactive({
      tryCatch({
        cal <- inv_calendar_values(calendar())
        lambda <- inv_check_value(input$demand, "the demand rate λ", positive = TRUE) * cal$demand_py
        k <- inv_check_value(input$order_cost, "the order cost K", positive = TRUE)
        h <- inv_holding_annual(input, cal)
        unit_c <- inv_optional_cost(input$unit_cost, "the unit cost c")
        tau <- inv_check_value(input$lead_time, "the lead time τ") / cal$lead_py
        r <- inv_eoq(lambda, k, h, tau, unit_c)
        r$cal <- cal
        r
      }, error = identity)
    })
    table_data <- shiny::reactive({
      r <- result(); shiny::req(!inherits(r, "error"))
      wd <- r$cal$wd; e <- r$exact; p <- r$rounded
      rows <- list(
        list("Order quantity Q (units)", e$q, p$q),
        list("Orders per year (λ / Q)", e$orders_per_year, p$orders_per_year),
        list("Time between orders T (working days)", e$cycle * wd, p$cycle * wd),
        list("Time between orders T (weeks)", e$cycle * 52, p$cycle * 52),
        list("Annual ordering cost (K λ / Q)", e$ordering, p$ordering),
        list("Annual holding cost (h Q / 2)", e$holding, p$holding),
        list("Annual ordering + holding cost", e$relevant, p$relevant))
      if (is.finite(e$purchase)) rows <- c(rows, list(list("Annual purchase cost (λ c)", e$purchase, p$purchase),
                                                      list("Annual total cost incl. purchases", e$total, p$total)))
      rows <- c(rows, list(
        list("Lead time τ (working days)", r$tau * wd, r$tau * wd),
        list("Orders already on the way when reordering", e$reorder$orders_on_way, p$reorder$orders_on_way),
        list("Reorder point R on hand (units)", e$reorder$reorder_point, p$reorder$reorder_point),
        list("Reorder point on inventory position λτ (units)", e$reorder$position_reorder_point, p$reorder$position_reorder_point)))
      data.frame(Measure = vapply(rows, `[[`, character(1), 1L),
                 `Exact (Q*)` = vapply(rows, function(x) as.numeric(x[[2]]), numeric(1)),
                 `Rounded policy` = vapply(rows, function(x) as.numeric(x[[3]]), numeric(1)),
                 check.names = FALSE, stringsAsFactors = FALSE)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      p <- r$rounded
      way <- p$reorder$orders_on_way
      lead_note <- if (way > 0) sprintf(" The lead time is longer than the cycle, so %d order%s already on the way at that moment (reorder point on inventory position: %s units).",
        way, if (way == 1) " is" else "s are", pp_num(p$reorder$position_reorder_point, 0)) else ""
      pp_summary_box(sprintf("Order %s units when the stock falls to %s units; this happens about every %s.%s Annual ordering + holding cost of the rounded policy: %s.",
        pp_num(p$q, 0), pp_num(p$reorder$reorder_point, 0), inv_time_text(p$cycle, r$cal$wd), lead_note, pp_num(p$relevant)))
    })
    output$conversion <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      inv_conversion_note(sprintf("Converted inputs: λ = %s units per year, h = %s per unit per year, τ = %s years (%s working days). Q* = sqrt(2Kλ/h) = %s, rounded up to %s.",
        pp_num(r$lambda, 2, TRUE), pp_num(r$h, 4, TRUE), pp_num(r$tau, 4, TRUE), pp_num(r$tau * r$cal$wd, 2, TRUE),
        pp_num(r$q_star, 2), pp_num(r$rounded$q, 0)))
    })
    output$table <- shiny::renderUI(pp_df_html(table_data()))
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      p <- r$rounded; q <- p$q; R <- p$reorder$reorder_point
      cycles <- if (is.null(input$cycles)) 4L else input$cycles
      du <- inv_display_unit(p$cycle, r$cal$wd)
      path <- inv_eoq_path(q, r$lambda, cycles)
      path$time <- path$time * du$factor
      orders <- data.frame(time = ((0:(cycles - 1L)) * p$cycle + (q - R) / r$lambda) * du$factor, level = R)
      ggplot2::ggplot(path, ggplot2::aes(time, level)) +
        ggplot2::geom_area(fill = "#eceafd", alpha = 0.8) +
        ggplot2::geom_line(colour = "#5b4bdb", linewidth = 1.1) +
        ggplot2::geom_hline(yintercept = R, linetype = "dashed", colour = "#f0743e") +
        ggplot2::geom_point(data = orders, shape = 25, size = 3.5, fill = "#f0743e", colour = "#c4521f") +
        ggplot2::annotate("label", x = 0, y = R, label = sprintf("Reorder point R = %s", pp_num(R, 0)), hjust = 0, vjust = -0.4,
                          size = 3.4, colour = "#c4521f") +
        ggplot2::labs(x = sprintf("Time (%s)", du$label), y = "Inventory on hand (units)",
          title = "Inventory level over time", subtitle = sprintf("Q = %s units, an order is placed at each triangle", pp_num(q, 0))) +
        pp_theme()
    })
    pp_download_server(output, "dl", function() list(`EOQ policy` = table_data()), "eoq_policy")
  })
}

# ---------------------------------------------------------------------
# Production lot size (EPQ)
# ---------------------------------------------------------------------

inv_epq_ui <- function(id) {
  ns <- shiny::NS(id)
  inv_panel(
    shiny::tagList(
      shiny::h4("Item inputs"),
      shiny::numericInput(ns("demand"), "Demand rate λ (units per year)", NA_real_, min = 0),
      shiny::numericInput(ns("production"), "Production rate P (units per year)", NA_real_, min = 0),
      shiny::numericInput(ns("order_cost"), "Setup cost K (per production run)", NA_real_, min = 0),
      inv_holding_inputs(ns),
      shiny::numericInput(ns("unit_cost"), "Unit cost c (needed for I x c)", NA_real_, min = 0),
      shiny::numericInput(ns("lead_time"), "Setup lead time τ (weeks, optional)", NA_real_, min = 0),
      shiny::sliderInput(ns("cycles"), "Cycles shown in the plot", 2, 6, 3, step = 1),
      pp_example_button(ns)),
    shiny::tagList(
      shiny::uiOutput(ns("status")),
      shiny::uiOutput(ns("conversion")),
      shiny::h4("Policy table"),
      shiny::uiOutput(ns("table")),
      shiny::plotOutput(ns("plot"), height = "360px"),
      pp_download_ui(ns, "dl", "Download policy table")))
}

inv_epq_server <- function(id, calendar, push, set_units) {
  shiny::moduleServer(id, function(input, output, session) {
    inv_label_updates(session, calendar, c("demand", "production", "lead_time", "holding"))
    inv_push_handler(session, push, c("demand", "production", "order_cost", "unit_cost", "lead_time", "holding"))
    shiny::observeEvent(input$example, {
      set_units(demand = "year", lead = "week", cost = "year", wd = 250)
      shiny::updateNumericInput(session, "demand", value = 1200)
      shiny::updateNumericInput(session, "production", value = 6000)
      shiny::updateNumericInput(session, "order_cost", value = 40)
      shiny::updateRadioButtons(session, "holding_mode", selected = "rate")
      shiny::updateNumericInput(session, "rate", value = 0.25)
      shiny::updateNumericInput(session, "unit_cost", value = 25)
      shiny::updateNumericInput(session, "lead_time", value = 0)
    })
    result <- shiny::reactive({
      tryCatch({
        cal <- inv_calendar_values(calendar())
        lambda <- inv_check_value(input$demand, "the demand rate λ", positive = TRUE) * cal$demand_py
        p <- inv_check_value(input$production, "the production rate P", positive = TRUE) * cal$demand_py
        k <- inv_check_value(input$order_cost, "the setup cost K", positive = TRUE)
        h <- inv_holding_annual(input, cal)
        tau <- inv_check_value(if (is.null(input$lead_time) || is.na(input$lead_time)) 0 else input$lead_time, "the lead time τ") / cal$lead_py
        r <- inv_epq(lambda, p, k, h, tau)
        r$cal <- cal
        r
      }, error = identity)
    })
    table_data <- shiny::reactive({
      r <- result(); shiny::req(!inherits(r, "error"))
      wd <- r$cal$wd; e <- r$exact; p <- r$rounded
      rows <- list(
        list("Lot size Q (units)", e$q, p$q),
        list("Production runs per year (λ / Q)", e$runs_per_year, p$runs_per_year),
        list("Uptime T1 = Q / P (working days)", e$uptime * wd, p$uptime * wd),
        list("Downtime T2 = H / λ (working days)", e$downtime * wd, p$downtime * wd),
        list("Cycle time T = Q / λ (working days)", e$cycle * wd, p$cycle * wd),
        list("Maximum inventory H = Q (1 - λ/P) (units)", e$max_inventory, p$max_inventory),
        list("Annual setup cost (K λ / Q)", e$setup, p$setup),
        list("Annual holding cost (h H / 2)", e$holding, p$holding),
        list("Annual setup + holding cost", e$total, p$total))
      if (r$tau > 0) rows <- c(rows, list(
        list("Setup lead time (working days)", r$tau * wd, r$tau * wd),
        list("Setup trigger (units, NA if infeasible)", e$reorder$reorder_point, p$reorder$reorder_point)))
      data.frame(Measure = vapply(rows, `[[`, character(1), 1L),
                 `Exact (Q*)` = vapply(rows, function(x) as.numeric(x[[2]]), numeric(1)),
                 `Rounded policy` = vapply(rows, function(x) as.numeric(x[[3]]), numeric(1)),
                 check.names = FALSE, stringsAsFactors = FALSE)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      p <- r$rounded; wd <- r$cal$wd
      if (!p$reorder$feasible) {
        reason <- if (r$tau > p$downtime) sprintf("Setup needs %.4g working days, but only %.4g days are available between runs.", r$tau * wd, p$downtime * wd) else "The whole-unit setup trigger would exceed peak stock."
        return(shiny::div(class = "alert alert-warning", reason,
          "No feasible stock trigger for the rounded lot. Shorten setup time or revise the lot size. The table and plot show the theoretical cycle only."))
      }
      reorder <- if (r$tau > 0) sprintf(" Start the setup when stock falls to %s units.", pp_num(p$reorder$reorder_point, 0)) else ""
      pp_summary_box(sprintf("Produce %s units per run, about every %s. Each run lasts %s (uptime), followed by %s without production (downtime); stock peaks at %s units.%s Annual setup + holding cost: %s.",
        pp_num(p$q, 0), inv_time_text(p$cycle, wd), inv_time_text(p$uptime, wd), inv_time_text(p$downtime, wd),
        pp_num(p$max_inventory, 0), reorder, pp_num(p$total)))
    })
    output$conversion <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      inv_conversion_note(sprintf("Converted inputs: λ = %s and P = %s units per year, h = %s per unit per year. h' = h (1 - λ/P) = %s; Q* = sqrt(2Kλ/h') = %s, rounded up to %s.",
        pp_num(r$lambda, 2, TRUE), pp_num(r$p, 2, TRUE), pp_num(r$h, 4, TRUE), pp_num(r$h_prime, 4, TRUE),
        pp_num(r$q_star, 2), pp_num(r$rounded$q, 0)))
    })
    output$table <- shiny::renderUI(pp_df_html(table_data()))
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      p <- r$rounded
      cycles <- if (is.null(input$cycles)) 3L else input$cycles
      du <- inv_display_unit(p$cycle, r$cal$wd)
      path <- inv_epq_path(p, cycles)
      path$time <- path$time * du$factor
      up <- data.frame(start = ((seq_len(cycles) - 1L) * p$cycle) * du$factor)
      up$end <- up$start + p$uptime * du$factor
      ggplot2::ggplot(path, ggplot2::aes(time, level)) +
        ggplot2::geom_rect(data = up, ggplot2::aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), inherit.aes = FALSE,
                           fill = "#ffe6da", alpha = 0.7) +
        ggplot2::geom_line(colour = "#5b4bdb", linewidth = 1.1) +
        ggplot2::geom_hline(yintercept = p$max_inventory, linetype = "dotted", colour = "#6b6888") +
        ggplot2::annotate("label", x = 0, y = p$max_inventory, label = sprintf("H = %s", pp_num(p$max_inventory, 0)),
                          hjust = 0, vjust = -0.3, size = 3.4) +
        ggplot2::labs(x = sprintf("Time (%s)", du$label), y = "Inventory on hand (units)",
          title = "Inventory level over time", subtitle = "Shaded: production uptime (stock rises at P - λ); then stock falls at λ") +
        pp_theme()
    })
    pp_download_server(output, "dl", function() list(`EPQ policy` = table_data()), "epq_policy")
  })
}

# ---------------------------------------------------------------------
# All-units quantity discount
# ---------------------------------------------------------------------

inv_discount_ui <- function(id) {
  ns <- shiny::NS(id)
  inv_panel(
    shiny::tagList(
      shiny::h4("Item inputs"),
      shiny::numericInput(ns("demand"), "Demand rate λ (units per year)", NA_real_, min = 0),
      shiny::numericInput(ns("order_cost"), "Order cost K (per order)", NA_real_, min = 0),
      inv_holding_inputs(ns, mode = "rate"),
      shiny::helpText("With I x c the holding cost changes with each price; the unit price comes from the table."),
      shiny::numericInput(ns("ranges"), "Number of price ranges", 3, min = 1, max = 12, step = 1),
      pp_example_button(ns)),
    shiny::tagList(
      shiny::h4("Price breaks"),
      pp_grid_ui(ns("breaks")),
      shiny::helpText("Each price applies from its minimum quantity up to the next minimum quantity. Enter minimum quantities in increasing order."),
      shiny::uiOutput(ns("status")),
      shiny::h4("Candidates by price"),
      shiny::uiOutput(ns("table")),
      shiny::plotOutput(ns("plot"), height = "380px"),
      pp_download_ui(ns, "dl", "Download policy table")))
}

inv_discount_server <- function(id, calendar, push, set_units) {
  shiny::moduleServer(id, function(input, output, session) {
    inv_label_updates(session, calendar, c("demand", "holding"))
    inv_push_handler(session, push, c("demand", "order_cost", "holding"))
    rows <- shiny::reactive({
      n <- pp_count(input$ranges, 1, 12)
      if (is.null(n)) character() else paste("Range", seq_len(n))
    })
    grid <- pp_grid_server("breaks", rows, function() c("Minimum quantity", "Unit price"), corner = "")
    shiny::observeEvent(input$example, {
      set_units(demand = "year", cost = "year", wd = 250)
      shiny::updateNumericInput(session, "demand", value = 600)
      shiny::updateNumericInput(session, "order_cost", value = 8)
      shiny::updateRadioButtons(session, "holding_mode", selected = "rate")
      shiny::updateNumericInput(session, "rate", value = 0.20)
      shiny::updateNumericInput(session, "ranges", value = 3)
      grid$set(matrix(c(0, 0.30, 500, 0.29, 1000, 0.28), 3, byrow = TRUE))
    })
    result <- shiny::reactive({
      tryCatch({
        cal <- inv_calendar_values(calendar())
        if (!length(rows())) pp_stop("Enter a whole number of price ranges (1-12).")
        lambda <- inv_check_value(input$demand, "the demand rate λ", positive = TRUE) * cal$demand_py
        k <- inv_check_value(input$order_cost, "the order cost K", positive = TRUE)
        b <- fac_parse_matrix(grid$values(), "price break table")
        mode <- input$holding_mode
        rate <- if (identical(mode, "rate")) inv_check_value(input$rate, "the interest rate I", positive = TRUE) * cal$cost_py else NA_real_
        h <- if (identical(mode, "direct")) inv_check_value(input$h, "the holding cost h", positive = TRUE) * cal$cost_py else NA_real_
        r <- inv_all_units(lambda, k, b[, 1], b[, 2], mode, rate, h)
        r$cal <- cal
        r
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      warn <- if (length(r$warnings)) shiny::div(class = "alert alert-warning pp-alert", paste(r$warnings, collapse = " "))
      shiny::tagList(warn, pp_summary_box(sprintf("Order %s units at a unit price of %s; this happens about every %s. Annual cost including purchases: %s (purchase %s + ordering %s + holding %s).",
        pp_num(r$q, 0), pp_num(r$price, 4, TRUE), inv_time_text(r$q / r$lambda, r$cal$wd), pp_num(r$total),
        pp_num(r$purchase), pp_num(r$ordering), pp_num(r$holding))))
    })
    output$table <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"))
      shiny::tagList(pp_df_html(r$table, digits = 2, highlight_row = r$best),
        shiny::p(class = "pp-step-note", "Realizable: the EOQ of this price lies inside its range. If the EOQ is below the range, the candidate is the range minimum; if it is above, the price is skipped because a lower price is available for that quantity. Rounded Q is priced with the range it falls in."))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      n <- length(r$breaks)
      upper <- c(r$breaks[-1L], Inf)
      qmax <- max(c(r$breaks[n] * 1.6, r$table$EOQ * 2.2, r$q * 1.5))
      qmin <- max(1, min(r$table$EOQ) * 0.2)
      qs <- seq(qmin, qmax, length.out = 300)
      d <- do.call(rbind, lapply(seq_len(n), function(i) {
        data.frame(Q = qs, Cost = inv_discount_cost(qs, r$lambda, r$k, r$prices[i], r$holding_mode, r$rate, r$h),
                   Price = sprintf("c = %s", pp_num(r$prices[i], 4, TRUE)),
                   Segment = ifelse(qs >= r$breaks[i] & qs < upper[i], "Inside price range", "Outside price range"))
      }))
      d$Price <- factor(d$Price, unique(d$Price))
      inside <- d[d$Segment == "Inside price range", ]
      ylim <- range(inside$Cost[inside$Q >= min(r$table$EOQ) * 0.5])
      ggplot2::ggplot(d, ggplot2::aes(Q, Cost, colour = Price)) +
        ggplot2::geom_line(ggplot2::aes(linetype = Segment, linewidth = Segment)) +
        ggplot2::geom_vline(xintercept = r$breaks[r$breaks > 0], colour = "#d6d4e6", linetype = "dotted") +
        ggplot2::annotate("point", x = r$q, y = r$total, size = 4.5, colour = "#d1477a") +
        ggplot2::annotate("label", x = r$q, y = r$total, label = sprintf("Best: Q = %s", pp_num(r$q, 0)), vjust = 1.5, size = 3.4) +
        ggplot2::scale_linetype_manual(values = c("Inside price range" = "solid", "Outside price range" = "dashed")) +
        ggplot2::scale_linewidth_manual(values = c("Inside price range" = 1.4, "Outside price range" = 0.5)) +
        ggplot2::scale_colour_manual(values = unname(rep(pp_palette, length.out = n))) +
        ggplot2::coord_cartesian(ylim = c(ylim[1] - 0.02 * diff(ylim) - 0.01 * ylim[1], ylim[2])) +
        ggplot2::labs(x = "Order quantity Q", y = "Annual total cost incl. purchases", colour = NULL, linetype = NULL,
                      linewidth = NULL, title = "Annual cost curves for each price") + pp_theme() +
        ggplot2::theme(legend.box = "vertical")
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      list(`Discount candidates` = r$table)
    }, "quantity_discount")
  })
}

# ---------------------------------------------------------------------
# Single period (newsvendor)
# ---------------------------------------------------------------------

inv_news_ui <- function(id) {
  ns <- shiny::NS(id)
  inv_panel(
    shiny::tagList(
      shiny::h4("Costs and prices (per unit)"),
      shiny::numericInput(ns("cost"), "Unit cost c", NA_real_, min = 0),
      shiny::numericInput(ns("price"), "Selling price p", NA_real_, min = 0),
      shiny::numericInput(ns("salvage"), "Salvage value v", NA_real_, min = 0),
      shiny::numericInput(ns("penalty"), "Penalty for a lost customer (optional)", NA_real_, min = 0),
      shiny::numericInput(ns("start"), "Starting inventory u", NA_real_, min = 0),
      shiny::h4("Demand"),
      shiny::radioButtons(ns("type"), NULL, c("Normal distribution" = "normal", "Discrete table" = "discrete"), inline = TRUE),
      shiny::conditionalPanel("input.type === 'normal'", ns = ns,
        shiny::numericInput(ns("mean"), "Mean demand μ", NA_real_, min = 0),
        shiny::numericInput(ns("sd"), "Standard deviation σ", NA_real_, min = 0)),
      shiny::conditionalPanel("input.type === 'discrete'", ns = ns,
        shiny::fileInput(ns("file"), "Upload demand table (Excel or CSV)", accept = c(".xlsx", ".csv")),
        shiny::numericInput(ns("rows"), "Number of demand values", 5, min = 2, max = 60, step = 1),
        shiny::helpText("Enter the table on the right. Probabilities or frequencies are scaled to sum to 1.")),
      shiny::fluidRow(
        shiny::column(6, pp_example_button(ns, "example_normal", "Normal example")),
        shiny::column(6, pp_example_button(ns, "example_discrete", "Discrete example")))),
    shiny::tagList(
      shiny::conditionalPanel("input.type === 'discrete'", ns = ns,
        shiny::h4("Discrete demand table"), pp_grid_ui(ns("dist"))),
      shiny::uiOutput(ns("status")),
      shiny::h4("Results"),
      shiny::fluidRow(
        shiny::column(6, shiny::uiOutput(ns("table"))),
        shiny::column(6, shiny::plotOutput(ns("plot"), height = "330px"))),
      shiny::uiOutput(ns("dist_table")),
      pp_download_ui(ns, "dl", "Download results")))
}

inv_news_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    rows <- shiny::reactive({
      n <- pp_count(input$rows, 2, 60)
      if (is.null(n)) character() else as.character(seq_len(n))
    })
    dist <- pp_grid_server("dist", rows, function() c("Demand", "Probability"), corner = "#")
    shiny::observeEvent(input$example_normal, {
      shiny::updateNumericInput(session, "cost", value = 0.25)
      shiny::updateNumericInput(session, "price", value = 0.75)
      shiny::updateNumericInput(session, "salvage", value = 0.10)
      shiny::updateNumericInput(session, "penalty", value = 0)
      shiny::updateNumericInput(session, "start", value = 0)
      shiny::updateRadioButtons(session, "type", selected = "normal")
      shiny::updateNumericInput(session, "mean", value = 11.73)
      shiny::updateNumericInput(session, "sd", value = 4.74)
    })
    shiny::observeEvent(input$example_discrete, {
      shiny::updateNumericInput(session, "cost", value = 10)
      shiny::updateNumericInput(session, "price", value = 25)
      shiny::updateNumericInput(session, "salvage", value = 5)
      shiny::updateNumericInput(session, "penalty", value = 0)
      shiny::updateNumericInput(session, "start", value = 12)
      shiny::updateRadioButtons(session, "type", selected = "discrete")
      shiny::updateNumericInput(session, "rows", value = 5)
      dist$set(matrix(c(10, 0.10, 20, 0.25, 30, 0.35, 40, 0.20, 50, 0.10), 5, byrow = TRUE))
    })
    shiny::observeEvent(input$file, {
      d <- tryCatch(pp_read_dataset(input$file$datapath, input$file$name,
        sheet = if (tolower(tools::file_ext(input$file$name)) == "xlsx") 1L else NULL), error = identity)
      if (inherits(d, "error")) {
        shiny::showNotification(paste("Import failed.", conditionMessage(d)), type = "error"); return()
      }
      key <- tolower(names(d))
      numeric <- names(d)[vapply(d, function(x) mean(is.finite(inv_numeric_column(x))) > 0.5, logical(1))]
      dcol <- names(d)[grepl("demand", key)][1L]
      pcol <- names(d)[grepl("prob|freq|weight|count", key)][1L]
      if (is.na(dcol)) dcol <- numeric[1L]
      if (is.na(pcol)) pcol <- setdiff(numeric, dcol)[1L]
      if (is.na(dcol) || is.na(pcol)) {
        shiny::showNotification("The file needs a demand column and a probability (or frequency) column.", type = "error"); return()
      }
      m <- cbind(inv_numeric_column(d[[dcol]]), inv_numeric_column(d[[pcol]]))
      m <- m[!(is.na(m[, 1]) & is.na(m[, 2])), , drop = FALSE]
      if (nrow(m) < 2L || nrow(m) > 60L) {
        shiny::showNotification("The demand table must have between 2 and 60 rows.", type = "error"); return()
      }
      shiny::updateNumericInput(session, "rows", value = nrow(m))
      dist$set(m)
      shiny::showNotification(sprintf("Loaded %d demand values from %s.", nrow(m), input$file$name), type = "message")
    })
    result <- shiny::reactive({
      tryCatch({
        demand <- if (identical(input$type, "discrete")) {
          if (!length(rows())) pp_stop("Enter a whole number of demand values (2-60).")
          m <- fac_parse_matrix(dist$values(), "demand table")
          list(type = "discrete", values = m[, 1], probs = m[, 2])
        } else list(type = "normal", mean = input$mean, sd = input$sd)
        inv_newsvendor(input$cost, input$price, input$salvage, if (is.na(input$penalty)) 0 else input$penalty,
                       demand, if (is.na(input$start)) 0 else input$start)
      }, error = identity)
    })
    table_data <- shiny::reactive({
      r <- result(); shiny::req(!inherits(r, "error"))
      rows <- list(
        list("Overage cost co = c - v", r$co),
        list("Underage cost cu = p - c + penalty", r$cu),
        list("Critical ratio cu / (cu + co)", r$ratio))
      if (identical(r$type, "normal")) rows <- c(rows, list(list("z = Φ⁻¹(critical ratio)", r$z)))
      rows <- c(rows, list(
        list("Optimal stock level Q* (exact)", r$q_star),
        list("Stock level Q (rounded up)", r$q),
        list("Starting inventory u", r$start),
        list("Units to order (Q - u)", r$order),
        list("Expected units short", r$expected_short),
        list("Expected units left over", r$expected_over),
        list("Expected overage + underage cost", r$expected_cost),
        list("Expected profit at Q (ignoring u)", r$expected_profit)))
      data.frame(Measure = vapply(rows, `[[`, character(1), 1L), Value = vapply(rows, function(x) as.numeric(x[[2]]), numeric(1)),
                 check.names = FALSE, stringsAsFactors = FALSE)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      order <- if (r$start > 0) sprintf(" You have %s units on hand, so order %s units.", pp_num(r$start, 0, TRUE), pp_num(r$order, 0)) else
        sprintf(" Order %s units.", pp_num(r$order, 0))
      pp_summary_box(sprintf("Stock %s units for the period (critical ratio %s).%s Expected overage + underage cost: %s.",
        pp_num(r$q, 0), pp_num(r$ratio, 4), order, pp_num(r$expected_cost)),
        if (!is.null(r$note)) shiny::tags$small(shiny::tags$br(), r$note))
    })
    output$table <- shiny::renderUI(pp_df_html(table_data(), digits = 4))
    output$dist_table <- shiny::renderUI({
      r <- result(); shiny::req(!inherits(r, "error"), !is.null(r$table))
      shiny::tagList(shiny::h4("Cumulative distribution"),
        pp_df_html(r$table, digits = 4, highlight_row = which(nzchar(r$table$`Q*`))))
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      if (identical(r$type, "normal")) {
        s <- max(r$sd, 1e-6)
        x <- seq(max(0, r$mean - 3.5 * s), r$mean + 3.5 * s, length.out = 300)
        d <- data.frame(x = x, F = r$cdf(x))
        p <- ggplot2::ggplot(d, ggplot2::aes(x, F)) + ggplot2::geom_line(colour = "#5b4bdb", linewidth = 1.2)
      } else {
        t <- r$table
        d <- data.frame(x = c(min(t$Demand) - 1e-9, t$Demand), F = c(0, t$`Cumulative F(d)`))
        p <- ggplot2::ggplot(d, ggplot2::aes(x, F)) + ggplot2::geom_step(colour = "#5b4bdb", linewidth = 1.2) +
          ggplot2::geom_point(data = data.frame(x = t$Demand, F = t$`Cumulative F(d)`), colour = "#5b4bdb", size = 2.5)
      }
      p + ggplot2::geom_hline(yintercept = r$ratio, linetype = "dashed", colour = "#f0743e") +
        ggplot2::geom_vline(xintercept = r$q, linetype = "dashed", colour = "#d1477a") +
        ggplot2::annotate("label", x = r$q, y = 0.08, label = sprintf("Q = %s", pp_num(r$q, 0)), size = 3.4, colour = "#d1477a") +
        ggplot2::annotate("label", x = min(d$x), y = r$ratio, label = sprintf("Critical ratio %s", pp_num(r$ratio, 3)),
                          hjust = 0, vjust = -0.3, size = 3.4, colour = "#c4521f") +
        ggplot2::scale_y_continuous(limits = c(0, 1)) +
        ggplot2::labs(x = "Demand", y = "Cumulative probability F(Q)", title = "Demand CDF and critical ratio") + pp_theme()
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      out <- list(Newsvendor = table_data())
      if (!is.null(r$table)) out$`Demand distribution` = r$table
      out
    }, "newsvendor")
  })
}

# ---------------------------------------------------------------------
# Policy table for every uploaded item
# ---------------------------------------------------------------------

inv_policy_ui <- function(id) {
  ns <- shiny::NS(id)
  inv_panel(
    shiny::tagList(
      shiny::h4("Policy settings"),
      shiny::p("Computes the order quantity, reorder point and annual cost for every item in the Item data panel. Items with a production rate use the EPQ model; all others use the EOQ model."),
      shiny::numericInput(ns("rate"), "Interest rate I for items without a holding cost (per year)", NA_real_, min = 0),
      shiny::helpText("Holding cost = I x unit cost when the holding cost cell is empty. Empty lead times count as zero.")),
    shiny::tagList(
      shiny::uiOutput(ns("status")),
      DT::DTOutput(ns("table")),
      shiny::plotOutput(ns("plot"), height = "330px"),
      pp_download_ui(ns, "dl", "Download policy table")))
}

inv_policy_server <- function(id, items_raw, calendar) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      cal <- calendar()
      shiny::updateNumericInput(session, "rate", label = sprintf("Interest rate I for items without a holding cost (per %s)", inv_unit_name(cal$cost)))
    })
    result <- shiny::reactive({
      tryCatch({
        items <- items_raw()
        cal <- inv_calendar_values(calendar())
        cols <- attr(items, "columns")
        if (!nzchar(cols$demand)) pp_stop("Select the demand rate column in the Item data panel.")
        if (!nzchar(cols$order_cost)) pp_stop("Select the order / setup cost column in the Item data panel.")
        rate <- input$rate
        rate <- if (is.null(rate) || is.na(rate)) NA_real_ else inv_check_value(rate, "the interest rate I") * cal$cost_py
        conv <- data.frame(item = items$item, demand = items$demand * cal$demand_py, order_cost = items$order_cost,
          holding = items$holding * cal$cost_py, unit_cost = items$unit_cost,
          production = items$production * cal$demand_py,
          lead_time = ifelse(is.na(items$lead_time), 0, items$lead_time) / cal$lead_py, stringsAsFactors = FALSE)
        list(table = inv_policy_table(conv, rate, cal$wd), cal = cal)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      r <- result()
      if (inherits(r, "error")) return(pp_status_box(r))
      t <- r$table
      ok <- t$Method != "-" & !nzchar(t$Note)
      problems <- if (any(!ok)) shiny::div(class = "alert alert-warning pp-alert",
        sprintf("%d item%s could not be planned: %s", sum(!ok), if (sum(!ok) > 1) "s" else "",
          paste(sprintf("%s (%s)", t$Item[!ok], t$Note[!ok]), collapse = "; "))) else NULL
      shiny::tagList(problems, pp_summary_box(sprintf("Policies for %d item%s (%d EOQ, %d EPQ). Total annual ordering/setup + holding cost: %s.",
        sum(ok), if (sum(ok) == 1) "" else "s", sum(ok & t$Method == "EOQ"), sum(ok & t$Method == "EPQ"),
        pp_num(sum(t$`Annual ordering/setup + holding cost`[ok], na.rm = TRUE)))))
    })
    output$table <- DT::renderDT({
      r <- result(); shiny::req(!inherits(r, "error"))
      pp_dt(r$table)
    })
    output$plot <- shiny::renderPlot({
      r <- result(); shiny::req(!inherits(r, "error"))
      t <- r$table[r$table$Method != "-" & !nzchar(r$table$Note), , drop = FALSE]
      shiny::req(nrow(t) > 0)
      t$Item <- factor(t$Item, t$Item[order(t$`Annual ordering/setup + holding cost`)])
      long <- rbind(data.frame(Item = t$Item, Cost = t$`Annual ordering/setup cost`, Part = "Ordering / setup"),
                    data.frame(Item = t$Item, Cost = t$`Annual holding cost`, Part = "Holding"))
      ggplot2::ggplot(long, ggplot2::aes(Item, Cost, fill = Part)) + ggplot2::geom_col(width = 0.7) +
        ggplot2::coord_flip() + ggplot2::scale_fill_manual(values = c("Ordering / setup" = "#5b4bdb", Holding = "#f0743e")) +
        ggplot2::labs(x = NULL, y = "Annual cost", fill = NULL, title = "Annual cost of each item's policy") + pp_theme()
    })
    pp_download_server(output, "dl", function() {
      r <- result(); shiny::req(!inherits(r, "error"))
      list(`Policy table` = r$table)
    }, "inventory_policy_table")
  })
}
