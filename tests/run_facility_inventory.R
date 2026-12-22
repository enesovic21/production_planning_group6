# Facility layout / location (Assignment 4) and inventory planning (Assignment 5) checks.
# Run from the project folder: Rscript --vanilla tests/run_facility_inventory.R
local({
  arg <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- dirname(dirname(normalizePath(arg)))
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L], sep = ".")
  .libPaths(c(file.path(dirname(app), ".R-library"),
    file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version), .libPaths()))
  env <- environment()
  for (path in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE)) sys.source(path, envir = env)

  passed <- 0L; failed <- 0L
  check <- function(name, expr) {
    ok <- tryCatch({ force(expr); TRUE }, error = function(e) { cat("FAIL", name, ":", conditionMessage(e), "\n"); FALSE })
    if (ok) { cat("PASS", name, "\n"); passed <<- passed + 1L } else failed <<- failed + 1L
  }
  near <- function(actual, expected, tol = 1e-6) {
    if (!isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tol))) {
      stop(sprintf("expected %s, got %s", paste(signif(expected, 8), collapse = ", "), paste(signif(actual, 8), collapse = ", ")))
    }
  }
  fails <- function(expr, text) {
    e <- tryCatch({ force(expr); NULL }, error = identity)
    if (is.null(e) || !grepl(text, conditionMessage(e), fixed = TRUE)) stop("expected an error containing: ", text)
  }

  # ------------------------------------------------------------ Facility layout
  check("From-to chart: cost matrix, totals and largest cells", {
    trips <- matrix(c(0, 20, 30, 10, 0, 15, 5, 25, 0), 3, byrow = TRUE, dimnames = list(LETTERS[1:3], LETTERS[1:3]))
    dist <- matrix(c(0, 10, 20, 10, 0, 15, 20, 15, 0), 3, byrow = TRUE, dimnames = dimnames(trips))
    r <- fac_from_to(trips, dist, unit_cost = 2, top_n = 2)
    near(r$cost["A", "C"], 30 * 20 * 2)
    near(r$row_totals, c(400 + 1200, 200 + 450, 200 + 750))
    near(r$total, sum(trips * dist * 2))
    stopifnot(identical(r$top$From, c("A", "C")), identical(r$top$To, c("C", "B")))
  })
  check("Hungarian method matches lpSolve on random matrices (square and with dummies)", {
    set.seed(341)
    for (trial in 1:40) {
      m <- sample(2:6, 1); n <- m + sample(0:2, 1)
      cost <- matrix(sample(1:60, m * n, replace = TRUE), m, n)
      r <- fac_hungarian(cost)
      padded <- rbind(cost, matrix(0, n - m, n))
      ref <- lpSolve::lp.assign(padded)$objval
      near(r$total, ref)
      stopifnot(nrow(r$table) == m, !anyDuplicated(r$table$Location))
    }
  })
  check("Hungarian method respects pairs marked M and reports infeasibility", {
    cost <- matrix(c(10, 4, 6, 3, 9, 7, 5, 8, 2), 3, byrow = TRUE)
    forbidden <- matrix(FALSE, 3, 3); forbidden[1, 2] <- TRUE; forbidden[3, 3] <- TRUE
    r <- fac_hungarian(cost, forbidden)
    stopifnot(!any(forbidden[cbind(1:3, match(r$table$Location, paste("Location", 1:3)))]))
    big <- cost; big[forbidden] <- 1e6
    near(r$total, lpSolve::lp.assign(big)$objval)
    all_m <- matrix(TRUE, 2, 2); all_m[1, 1] <- FALSE
    fails(fac_hungarian(matrix(1, 2, 2), all_m), "No feasible assignment")
    fails(fac_hungarian(matrix(1, 3, 2)), "more machines than locations")
  })
  check("Pairwise exchange lowers the cost and stops at a swap-optimal layout", {
    x <- c(10, 30, 50, 10, 30, 50); y <- c(10, 10, 10, 30, 30, 30)
    flow <- matrix(0, 6, 6)
    flow[1, 6] <- 50; flow[2, 4] <- 40; flow[3, 5] <- 5; flow[1, 2] <- 10; flow[4, 5] <- 30
    r <- fac_pairwise_exchange(x, y, flow, LETTERS[1:6])
    stopifnot(r$final_cost < r$initial_cost)
    costs <- vapply(r$iterations, function(it) it$start_cost, numeric(1))
    stopifnot(all(diff(costs) < 0))
    last <- r$iterations[[length(r$iterations)]]
    stopifnot(!last$applied, min(last$candidates$`Total cost after exchange`) >= r$final_cost - 1e-9)
    near(fac_layout_cost(r$x, r$y, flow), r$final_cost)
    near(fac_layout_cost(c(0, 3), c(0, 4), matrix(c(0, 2, 1, 0), 2)), 3 * 7)
    near(fac_layout_cost(c(0, 3), c(0, 4), fac_flow_matrix(matrix(c(0, 2, 2, 0), 2), "pairs")), 2 * 7)
  })

  # ---------------------------------------------------------- Facility location
  check("Weighted factor rating ranks the sites", {
    scores <- matrix(c(70, 60, 80, 90, 50, 60, 60, 80, 90), 3, byrow = TRUE,
                     dimnames = list(c("Labour", "Market", "Taxes"), c("S1", "S2", "S3")))
    r <- fac_factor_rating(c(0.5, 0.3, 0.2), scores)
    near(r$total, c(0.5 * 70 + 0.3 * 90 + 0.2 * 60, 0.5 * 60 + 0.3 * 50 + 0.2 * 80, 0.5 * 80 + 0.3 * 60 + 0.2 * 90))
    stopifnot(identical(r$best, "S3"), identical(r$ranking$Site, c("S3", "S1", "S2")))
  })
  check("Break-even analysis (Akron / Bowling Green / Chicago)", {
    r <- fac_breakeven(c(30000, 60000, 110000), c(75, 45, 25), c("Akron", "Bowling Green", "Chicago"), 2000)
    near(sort(r$crossovers$`Crossover volume`), c(1000, 1600, 2500))
    stopifnot(identical(r$envelope$`Cheapest site`, c("Akron", "Bowling Green", "Chicago")))
    near(r$envelope$`From volume`, c(0, 1000, 2500))
    stopifnot(identical(r$cheapest, "Bowling Green"))
    near(r$at_volume$`Total cost at volume`[1], 150000)
  })
  check("Load-distance scores and centre of gravity", {
    px <- c(0, 10, 10); py <- c(0, 0, 10); w <- c(2, 1, 1)
    r <- fac_load_distance(px, py, w, c(0, 10), c(0, 0), c("S1", "S2"), "rectilinear")
    near(r$table$`Load-distance score`, c(0 + 10 + 20, 2 * 10 + 0 + 10))
    near(r$gravity, c(5, 2.5))
    e <- fac_load_distance(px, py, w, c(0), c(0), "S1", "euclidean")
    near(e$table$`Load-distance score`, 10 + sqrt(200))
  })
  check("Rectilinear minisum with the weighted median rule", {
    x <- c(2, 6, 10, 4); y <- c(8, 2, 4, 6); w <- c(5, 1, 3, 2)
    r <- fac_rectilinear_minisum(x, y, w)
    near(r$point, c(4, 6))
    grid <- expand.grid(gx = 0:12, gy = 0:10)
    best <- min(apply(grid, 1, function(p) sum(w * (abs(p[1] - x) + abs(p[2] - y)))))
    near(r$cost, best)
    tie <- fac_weighted_median(c(1, 3), c(1, 1))
    stopifnot(tie$tie, identical(tie$range, c(1, 3)))
  })
  check("Weiszfeld iterations converge to the Euclidean minisum point", {
    x <- c(0, 10, 0, 12); y <- c(0, 0, 8, 9); w <- c(3, 2, 2, 4)
    r <- fac_weiszfeld(x, y, w, tolerance = 1e-8, max_iterations = 1000)
    stopifnot(r$status == "converged")
    near(r$iterations$x[1], sum(w * x) / sum(w))
    ref <- stats::optim(c(5, 5), function(p) sum(w * sqrt((p[1] - x)^2 + (p[2] - y)^2)), method = "BFGS", control = list(reltol = 1e-14))
    near(r$cost, ref$value, 1e-7)
    stopifnot(all(diff(r$iterations$`Total weighted distance`) <= 1e-9))
  })

  # ---------------------------------------------------------------- Inventory
  check("Unit conversion uses working days, 52 weeks and 12 months", {
    near(inv_units_per_year("day", 250), 250); near(inv_units_per_year("week", 250), 52)
    near(inv_units_per_year("month", 250), 12)
    near(inv_annual_holding("rate", rate = 0.02, unit_cost = 10, cost_unit = "month"), 0.02 * 12 * 10)
  })
  check("EOQ, costs and the reorder point", {
    r <- inv_eoq(1000, 50, 4, tau = 0.01)
    near(r$q_star, sqrt(2 * 50 * 1000 / 4))
    stopifnot(r$rounded$q == 159)
    near(r$rounded$ordering, 50 * 1000 / 159); near(r$rounded$holding, 4 * 159 / 2)
    stopifnot(r$rounded$reorder$reorder_point == 10, r$rounded$reorder$orders_on_way == 0)
  })
  check("Reorder point when the lead time is longer than the cycle", {
    r <- inv_eoq(1000, 5, 1, tau = 0.25)
    stopifnot(r$rounded$q == 100)
    stopifnot(r$rounded$reorder$orders_on_way == 2, r$rounded$reorder$reorder_point == 50,
              r$rounded$reorder$position_reorder_point == 250)
  })
  check("EPQ lot size, uptime, downtime and maximum inventory", {
    r <- inv_epq(1000, 2500, 50, 4)
    q <- sqrt(2 * 50 * 1000 / (4 * 0.6))
    near(r$q_star, q)
    near(r$exact$max_inventory, q * 0.6); near(r$exact$uptime, q / 2500); near(r$exact$downtime, q * 0.6 / 1000)
    near(r$exact$total, 50 * 1000 / q + 4 * q * 0.6 / 2)
    fails(inv_epq(1000, 1000, 50, 4), "P > lambda")
  })
  check("All-units discount (Nahmias paper bags: 0.30 / 0.29 / 0.28)", {
    r <- inv_all_units(600, 8, c(0, 500, 1000), c(0.30, 0.29, 0.28), "rate", rate = 0.2)
    near(r$table$EOQ, sqrt(2 * 8 * 600 / (0.2 * c(0.30, 0.29, 0.28))))
    stopifnot(identical(r$table$Realizable, c("Yes", "No", "No")))
    near(r$table$`Annual total cost`, c(204, 198.1, 200.8))
    stopifnot(r$q == 500); near(r$total, 198.1)
    fails(inv_all_units(600, 8, c(0, 1000, 500), c(0.3, 0.29, 0.28), "rate", rate = 0.2), "increasing order")
  })
  check("Newsvendor with normal and discrete demand", {
    r <- inv_newsvendor(0.25, 0.75, 0.10, 0, list(type = "normal", mean = 11.73, sd = 4.74))
    near(r$cu, 0.5); near(r$co, 0.15); near(r$ratio, 0.5 / 0.65)
    near(r$q_star, 11.73 + stats::qnorm(0.5 / 0.65) * 4.74)
    stopifnot(r$q == 16)
    d <- inv_newsvendor(10, 25, 5, 0, list(type = "discrete", values = c(10, 20, 30, 40), probs = c(.1, .3, .4, .2)), start = 12)
    near(d$ratio, 15 / 20)
    stopifnot(d$q == 30, d$order == 18)
    near(d$expected_short, 0.2 * 10); near(d$expected_over, 0.1 * 20 + 0.3 * 10)
    fails(inv_newsvendor(10, 8, 5, 0, list(type = "normal", mean = 1, sd = 1)), "must exceed the unit cost")
  })
  check("ABC classes with default and custom limits", {
    items <- paste0("I", 1:10)
    vol <- c(5000, 3000, 800, 400, 300, 200, 150, 80, 50, 20)
    r <- inv_abc(items, vol, rep(1, 10))
    stopifnot(identical(r$table$Class, c("A", "A", "B", "B", "B", "C", "C", "C", "C", "C")))
    near(r$total, sum(vol))
    r2 <- inv_abc(items, vol, rep(1, 10), 0.5, 0.9)
    stopifnot(identical(r2$table$Class[1:3], c("A", "B", "B")))
    fails(inv_abc(items, c(-1, vol[-1]), rep(1, 10)), "Negative")
  })
  check("Policy table for several items (EOQ and EPQ)", {
    items <- data.frame(item = c("X", "Y", "Z"), demand = c(1000, 1000, 1000), order_cost = c(50, 50, NA),
      holding = c(4, NA, 4), unit_cost = c(NA, 20, NA), production = c(NA, 2500, NA), lead_time = c(0, 0, 0))
    t <- inv_policy_table(items, rate = 0.2)
    stopifnot(identical(t$Method, c("EOQ", "EPQ", "-")), t$`Order quantity Q`[1] == 159, nzchar(t$Note[3]))
  })

  # ------------------------------------------------------------ Shiny wiring
  cal <- shiny::reactive(list(wd = 250, demand = "year", lead = "week", cost = "year"))
  check("Shiny: from-to module computes the loaded example", {
    shiny::testServer(fl_fromto_server, {
      session$setInputs(n = 4, names = "", unit_cost = 2, top_n = 3)
      session$setInputs(example = 1)
      r <- result()
      if (inherits(r, "error")) stop(conditionMessage(r))
      near(r$total, 6500)
      file <- output$dl_xlsx
      stopifnot(file.exists(file), identical(readxl::excel_sheets(file), c("Cost matrix", "Largest cells")))
    })
  })
  check("Shiny: assignment, pairwise exchange and location modules run their examples", {
    shiny::testServer(fl_assign_server, {
      session$setInputs(machines = 4, locations = 5, machine_names = "", location_names = "", example = 1)
      near(result()$total, 15)
    })
    shiny::testServer(fl_craft_server, {
      session$setInputs(n = 6, names = "", flow_mode = "from_to", example = 1)
      near(result()$initial_cost, 6000); near(result()$final_cost, 3100)
    })
    shiny::testServer(fc_breakeven_server, {
      session$setInputs(sites = 3, site_names = "Akron, Bowling Green, Chicago", volume = 2000, example = 1)
      stopifnot(identical(result()$cheapest, "Bowling Green"))
    })
    shiny::testServer(fc_single_server, {
      session$setInputs(points = 5, tolerance = 0.001, max_iter = 100, example = 1)
      near(result()$rect$cost, 136)
    })
  })
  check("Shiny: example item list, column guesses, ABC and policy table", {
    shiny::testServer(inventory_planning_server, {
      session$setInputs(working_days = 250, demand_unit = "year", lead_unit = "week", cost_unit = "year")
      session$setInputs(example_items = 1)
      items <- items_raw()
      stopifnot(nrow(items) == 10, identical(unname(unlist(attr(items, "columns"))),
        c("Item", "Annual demand", "Order cost", "Unit cost", "Holding cost", "Production rate", "Lead time (weeks)")))
    })
    items <- inv_example_items()
    raw <- shiny::reactive(structure(data.frame(item = items$Item, demand = items$`Annual demand`, order_cost = items$`Order cost`,
      unit_cost = items$`Unit cost`, holding = items$`Holding cost`, production = items$`Production rate`,
      lead_time = items$`Lead time (weeks)`), columns = list(item = "Item", demand = "D", order_cost = "K", unit_cost = "c",
      holding = "h", production = "P", lead_time = "L")))
    shiny::testServer(inv_abc_server, args = list(items_raw = raw, calendar = cal), {
      session$setInputs(a_limit = 80, b_limit = 95)
      stopifnot(identical(as.vector(table(result()$table$Class)), c(3L, 3L, 4L)))
      file <- output$dl_csv
      stopifnot(nrow(utils::read.csv(file)) == 10)
    })
    shiny::testServer(inv_policy_server, args = list(items_raw = raw, calendar = cal), {
      session$setInputs(rate = 0.25)
      t <- result()$table
      stopifnot(all(t$Method != "-"), sum(t$Method == "EPQ") == 2)
    })
  })
  check("Shiny: EOQ module converts units (weeks, months) before calculating", {
    shiny::testServer(inv_eoq_server, args = list(calendar = cal, push = shiny::reactiveVal(NULL), set_units = function(...) NULL), {
      session$setInputs(demand = 3120, order_cost = 40, holding_mode = "rate", rate = 0.25, unit_cost = 12, lead_time = 6, h = NA, cycles = 4)
      stopifnot(result()$rounded$q == 289, result()$rounded$reorder$reorder_point == 71, result()$rounded$reorder$orders_on_way == 1)
    })
    weekly <- shiny::reactive(list(wd = 250, demand = "week", lead = "day", cost = "month"))
    shiny::testServer(inv_eoq_server, args = list(calendar = weekly, push = shiny::reactiveVal(NULL), set_units = function(...) NULL), {
      session$setInputs(demand = 60, order_cost = 40, holding_mode = "direct", h = 0.25, rate = NA, unit_cost = NA, lead_time = 25, cycles = 4)
      near(result()$lambda, 60 * 52); near(result()$h, 3); near(result()$tau, 0.1)
      stopifnot(result()$rounded$q == 289)
    })
  })
  check("Shiny: EPQ warns when P <= demand and discount rejects unsorted breaks", {
    shiny::testServer(inv_epq_server, args = list(calendar = cal, push = shiny::reactiveVal(NULL), set_units = function(...) NULL), {
      session$setInputs(demand = 1200, production = 1000, order_cost = 40, holding_mode = "direct", h = 5, rate = NA, unit_cost = NA, lead_time = 0, cycles = 3)
      stopifnot(inherits(result(), "error"), grepl("P > lambda", conditionMessage(result())))
    })
    shiny::testServer(inv_discount_server, args = list(calendar = cal, push = shiny::reactiveVal(NULL), set_units = function(...) NULL), {
      session$setInputs(demand = 600, order_cost = 8, holding_mode = "rate", rate = 0.2, h = NA, ranges = 3, example = 1)
      near(result()$total, 198.1)
    })
  })

  cat(sprintf("\nFacility and inventory checks: %d passed; %d failed.\n", passed, failed))
  if (failed) quit(status = 1L)
})
