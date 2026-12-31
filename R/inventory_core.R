# Inventory planning calculations (Assignment 5).
# Pure functions: no Shiny code here, so they can be tested with Rscript.
# Internally every rate is annual and every time is in years.

inv_time_units <- c("Day" = "day", "Week" = "week", "Month" = "month", "Year" = "year")

# Number of time units in one year. Weeks and months use 52 and 12 per year;
# days use the working days per year entered by the user.
inv_units_per_year <- function(unit, working_days = 250) {
  switch(unit, day = working_days, week = 52, month = 12, year = 1,
         pp_stop("Select a time unit (day, week, month or year)."))
}

inv_round_up <- function(x) ceiling(x - 1e-9 * pmax(1, abs(x)))

inv_check_value <- function(value, label, positive = FALSE, allow_missing = FALSE) {
  if (allow_missing && (is.null(value) || length(value) == 0L || is.na(value))) return(NA_real_)
  cap <- paste0(toupper(substr(label, 1L, 1L)), substring(label, 2L))
  if (is.null(value) || length(value) != 1L || is.na(value)) pp_stop(sprintf("Enter a value for %s.", label))
  if (!is.numeric(value) || !is.finite(value)) pp_stop(sprintf("%s must be a number.", cap))
  if (value < 0) pp_stop(sprintf("%s cannot be negative.", cap))
  if (positive && value == 0) pp_stop(sprintf("%s must be greater than zero.", cap))
  value
}

inv_check_calendar <- function(working_days) {
  if (is.null(working_days) || length(working_days) != 1L || !is.finite(working_days) ||
      working_days <= 0 || working_days > 366) {
    pp_stop("Enter the working days per year (a number between 1 and 366).")
  }
  working_days
}

# Holding cost per unit per year from the selected entry mode.
inv_annual_holding <- function(mode, h = NA, rate = NA, unit_cost = NA, cost_unit = "year", working_days = 250) {
  per_year <- inv_units_per_year(cost_unit, working_days)
  if (identical(mode, "rate")) {
    rate <- inv_check_value(rate, "the interest rate I", positive = TRUE)
    unit_cost <- inv_check_value(unit_cost, "the unit cost c", positive = TRUE)
    rate * per_year * unit_cost
  } else {
    inv_check_value(h, "the holding cost h", positive = TRUE) * per_year
  }
}

# Picks a readable time unit for a duration given in years.
inv_natural_time <- function(years, working_days = 250) {
  days <- years * working_days
  if (days < 7) return(list(value = days, unit = "working day"))
  weeks <- years * 52
  if (weeks < 9) return(list(value = weeks, unit = "week"))
  months <- years * 12
  if (months < 24) return(list(value = months, unit = "month"))
  list(value = years, unit = "year")
}

inv_time_text <- function(years, working_days = 250, digits = 1) {
  t <- inv_natural_time(years, working_days)
  value <- round(t$value, digits)
  sprintf("%s %s%s", pp_num(value, digits, trim = TRUE), t$unit, if (abs(value - 1) < 1e-12) "" else "s")
}

# ---------------------------------------------------------------------
# Reorder point (also when the lead time is longer than the cycle time)
# ---------------------------------------------------------------------

inv_reorder <- function(lambda, q, tau) {
  cycle <- q / lambda
  on_way <- if (tau > 0) floor(tau / cycle + 1e-9) else 0
  tau_prime <- max(0, tau - on_way * cycle)
  list(cycle = cycle, orders_on_way = on_way, tau_prime = tau_prime,
       reorder_point = lambda * tau_prime, position_reorder_point = lambda * tau)
}

# ---------------------------------------------------------------------
# EOQ
# ---------------------------------------------------------------------

inv_eoq_policy <- function(q, lambda, k, h, tau = 0, unit_cost = NA_real_) {
  reorder <- inv_reorder(lambda, q, tau)
  ordering <- k * lambda / q
  holding <- h * q / 2
  purchase <- if (is.finite(unit_cost)) lambda * unit_cost else NA_real_
  list(q = q, orders_per_year = lambda / q, cycle = q / lambda, ordering = ordering, holding = holding,
       relevant = ordering + holding, purchase = purchase,
       total = ordering + holding + if (is.finite(purchase)) purchase else 0,
       reorder = reorder)
}

inv_eoq <- function(lambda, k, h, tau = 0, unit_cost = NA_real_) {
  lambda <- inv_check_value(lambda, "the demand rate", positive = TRUE)
  k <- inv_check_value(k, "the order cost K", positive = TRUE)
  h <- inv_check_value(h, "the holding cost", positive = TRUE)
  tau <- inv_check_value(tau, "the lead time")
  q_star <- sqrt(2 * k * lambda / h)
  exact <- inv_eoq_policy(q_star, lambda, k, h, tau, unit_cost)
  q_round <- inv_round_up(q_star)
  rounded <- inv_eoq_policy(q_round, lambda, k, h, tau, unit_cost)
  rounded$reorder$reorder_point <- inv_round_up(rounded$reorder$reorder_point)
  rounded$reorder$position_reorder_point <- inv_round_up(rounded$reorder$position_reorder_point)
  list(q_star = q_star, exact = exact, rounded = rounded, lambda = lambda, k = k, h = h, tau = tau,
       unit_cost = unit_cost)
}

# On-hand inventory over time for the plot (sawtooth).
inv_eoq_path <- function(q, lambda, cycles = 4L) {
  cycle <- q / lambda
  t <- as.vector(rbind((0:(cycles - 1L)) * cycle, (1:cycles) * cycle))
  level <- rep(c(q, 0), cycles)
  data.frame(time = t, level = level)
}

# ---------------------------------------------------------------------
# Production lot size (EPQ)
# ---------------------------------------------------------------------

inv_epq_policy <- function(q, lambda, p, k, h, tau = 0) {
  max_inventory <- q * (1 - lambda / p)
  uptime <- q / p
  downtime <- max_inventory / lambda
  setup <- k * lambda / q
  holding <- h * max_inventory / 2
  list(q = q, uptime = uptime, downtime = downtime, cycle = q / lambda, max_inventory = max_inventory,
       runs_per_year = lambda / q, setup = setup, holding = holding, total = setup + holding,
       reorder = inv_epq_trigger(lambda, p, q, tau))
}

# A physical setup must fit between the end of a run and the next run.
# Longer advance notice is a scheduling decision, not an on-hand threshold.
inv_epq_trigger <- function(lambda, p, q, tau) {
  down <- q * (1 - lambda / p) / lambda
  feasible <- tau <= down + 1e-12 * down
  list(cycle = q / lambda, orders_on_way = if (feasible) 0 else NA_real_,
       reorder_point = if (feasible) min(lambda * tau, lambda * down) else NA_real_,
       feasible = feasible, lead = tau, downtime = down)
}

inv_epq <- function(lambda, p, k, h, tau = 0) {
  lambda <- inv_check_value(lambda, "the demand rate", positive = TRUE)
  p <- inv_check_value(p, "the production rate P", positive = TRUE)
  if (p <= lambda) pp_stop("The production rate P must be greater than the demand rate (P > lambda). Otherwise the plant cannot build stock.")
  k <- inv_check_value(k, "the setup cost K", positive = TRUE)
  h <- inv_check_value(h, "the holding cost", positive = TRUE)
  tau <- inv_check_value(tau, "the lead time")
  h_prime <- h * (1 - lambda / p)
  q_star <- sqrt(2 * k * lambda / h_prime)
  exact <- inv_epq_policy(q_star, lambda, p, k, h, tau)
  rounded <- inv_epq_policy(inv_round_up(q_star), lambda, p, k, h, tau)
  trigger <- rounded$reorder
  if (trigger$feasible) {
    threshold <- inv_round_up(trigger$reorder_point)
    if (threshold > rounded$max_inventory) {
      rounded$reorder$feasible <- FALSE
      rounded$reorder$reorder_point <- NA_real_
    } else rounded$reorder$reorder_point <- threshold
  }
  list(q_star = q_star, h_prime = h_prime, exact = exact, rounded = rounded,
       lambda = lambda, p = p, k = k, h = h, tau = tau)
}

inv_epq_path <- function(policy, cycles = 3L) {
  t <- numeric(); level <- numeric()
  for (c in seq_len(cycles) - 1L) {
    start <- c * policy$cycle
    t <- c(t, start, start + policy$uptime, start + policy$cycle)
    level <- c(level, 0, policy$max_inventory, 0)
  }
  data.frame(time = t, level = level)
}

# ---------------------------------------------------------------------
# All-units quantity discount
# ---------------------------------------------------------------------

inv_check_breaks <- function(breaks, prices) {
  if (!length(breaks)) pp_stop("Enter at least one price range.")
  if (length(prices) != length(breaks)) pp_stop("Enter a unit price for every price range.")
  if (any(!is.finite(breaks)) || any(!is.finite(prices))) pp_stop("The price break table has a missing or non-numeric value.")
  if (any(breaks < 0)) pp_stop("Price break quantities cannot be negative.")
  if (any(prices <= 0)) pp_stop("Unit prices must be greater than zero.")
  if (length(breaks) > 1L && any(diff(breaks) <= 0)) {
    pp_stop("Price breaks must be in increasing order of quantity (each minimum quantity larger than the previous one).")
  }
  invisible(TRUE)
}

inv_price_at <- function(q, breaks, prices) prices[findInterval(q, breaks)]

inv_discount_cost <- function(q, lambda, k, price, holding_mode, rate = NA, h = NA) {
  hold <- if (identical(holding_mode, "rate")) rate * price else h
  lambda * price + k * lambda / q + hold * q / 2
}

# holding_mode "rate": h = I * c for each price; "direct": h is the same for all prices.
# rate and h are annual.
inv_all_units <- function(lambda, k, breaks, prices, holding_mode = "rate", rate = NA, h = NA) {
  lambda <- inv_check_value(lambda, "the demand rate", positive = TRUE)
  k <- inv_check_value(k, "the order cost K", positive = TRUE)
  inv_check_breaks(breaks, prices)
  if (identical(holding_mode, "rate")) rate <- inv_check_value(rate, "the interest rate I", positive = TRUE)
  else h <- inv_check_value(h, "the holding cost h", positive = TRUE)
  warnings <- character()
  if (length(prices) > 1L && any(diff(prices) >= 0)) {
    warnings <- c(warnings, "Unit prices do not fall as the quantity rises. Check the price table.")
  }
  if (breaks[1L] > 1) warnings <- c(warnings, sprintf("The first range starts at %s units; smaller orders are not priced.", pp_num(breaks[1L], 0)))
  n <- length(breaks)
  upper <- c(breaks[-1L], Inf)
  rows <- lapply(seq_len(n), function(i) {
    hold <- if (identical(holding_mode, "rate")) rate * prices[i] else h
    eoq <- sqrt(2 * k * lambda / hold)
    realizable <- eoq >= breaks[i] && eoq < upper[i]
    candidate <- if (realizable) eoq else if (eoq < breaks[i]) breaks[i] else NA_real_
    cost <- if (is.na(candidate)) NA_real_ else inv_discount_cost(candidate, lambda, k, prices[i], holding_mode, rate, h)
    q_round <- if (is.na(candidate)) NA_real_ else max(1, inv_round_up(candidate))
    price_round <- if (is.na(q_round)) NA_real_ else inv_price_at(q_round, breaks, prices)
    cost_round <- if (is.na(q_round)) NA_real_ else inv_discount_cost(q_round, lambda, k, price_round, holding_mode, rate, h)
    whole <- all(abs(breaks - round(breaks)) < 1e-9)
    range_text <- if (!is.finite(upper[i])) sprintf("%s and above", pp_num(breaks[i], if (whole) 0 else 2, TRUE)) else
      if (whole) sprintf("%s - %s", pp_num(breaks[i], 0), pp_num(upper[i] - 1, 0)) else
      sprintf("%s to below %s", pp_num(breaks[i], 2, TRUE), pp_num(upper[i], 2, TRUE))
    data.frame(`Range` = range_text,
      `Unit price` = prices[i], `Holding cost h` = hold, EOQ = eoq,
      Realizable = if (realizable) "Yes" else "No",
      `Candidate Q` = candidate, `Annual total cost` = cost,
      `Rounded Q` = q_round, `Annual total cost (rounded Q)` = cost_round,
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  table <- do.call(rbind, rows)
  if (all(is.na(table$`Annual total cost (rounded Q)`))) pp_stop("No price range gives a valid order quantity. Check the price breaks.")
  best <- which.min(table$`Annual total cost (rounded Q)`)
  q <- table$`Rounded Q`[best]
  price <- inv_price_at(q, breaks, prices)
  hold <- if (identical(holding_mode, "rate")) rate * price else h
  list(table = table, best = best, q = q, price = price, total = table$`Annual total cost (rounded Q)`[best],
       exact_q = table$`Candidate Q`[best], purchase = lambda * price, ordering = k * lambda / q,
       holding = hold * q / 2, lambda = lambda, k = k, breaks = breaks, prices = prices,
       holding_mode = holding_mode, rate = rate, h = h, warnings = warnings)
}

# ---------------------------------------------------------------------
# Single period (newsvendor)
# ---------------------------------------------------------------------

inv_normal_loss <- function(z) stats::dnorm(z) - z * (1 - stats::pnorm(z))

inv_newsvendor <- function(cost, price, salvage = 0, penalty = 0, demand = list(type = "normal"), start = 0) {
  cost <- inv_check_value(cost, "the unit cost", positive = TRUE)
  price <- inv_check_value(price, "the selling price", positive = TRUE)
  salvage <- inv_check_value(salvage, "the salvage value")
  penalty <- inv_check_value(penalty, "the penalty cost")
  start <- inv_check_value(start, "the starting inventory")
  co <- cost - salvage
  cu <- price - cost + penalty
  if (co <= 0) pp_stop("The salvage value must be lower than the unit cost (otherwise overage has no cost).")
  if (cu <= 0) pp_stop("The selling price plus the penalty cost must exceed the unit cost (otherwise underage has no cost).")
  ratio <- cu / (cu + co)
  if (identical(demand$type, "normal")) {
    mu <- inv_check_value(demand$mean, "the mean demand")
    sigma <- inv_check_value(demand$sd, "the standard deviation of demand")
    z <- if (sigma > 0) stats::qnorm(ratio) else 0
    q_star <- mu + z * sigma
    q_round <- max(0, inv_round_up(q_star))
    expected <- function(q) {
      if (sigma == 0) return(c(short = max(0, mu - q), over = max(0, q - mu)))
      short <- sigma * inv_normal_loss((q - mu) / sigma)
      c(short = short, over = q - mu + short)
    }
    cdf <- function(q) if (sigma > 0) stats::pnorm(q, mu, sigma) else as.numeric(q >= mu)
    table <- NULL
  } else {
    values <- demand$values; probs <- demand$probs
    if (!length(values)) pp_stop("Enter the discrete demand table.")
    if (any(!is.finite(values)) || any(!is.finite(probs))) pp_stop("The demand table has a missing or non-numeric value.")
    if (any(values < 0) || any(probs < 0)) pp_stop("Demand values and probabilities cannot be negative.")
    if (anyDuplicated(values)) pp_stop("Each demand value must appear only once in the table.")
    if (sum(probs) <= 0) pp_stop("The probabilities must add up to a positive number.")
    note <- if (abs(sum(probs) - 1) > 1e-6) sprintf("The probabilities added up to %s; they were scaled to sum to 1.", pp_num(sum(probs), 4, trim = TRUE)) else NULL
    o <- order(values)
    values <- values[o]; probs <- probs[o] / sum(probs)
    cumulative <- cumsum(probs)
    k <- which(cumulative >= ratio - 1e-12)[1L]
    q_star <- values[k]
    q_round <- inv_round_up(q_star)
    mu <- sum(values * probs)
    sigma <- sqrt(sum(probs * (values - mu)^2))
    z <- NA_real_
    expected <- function(q) c(short = sum(probs * pmax(values - q, 0)), over = sum(probs * pmax(q - values, 0)))
    cdf <- function(q) vapply(q, function(v) sum(probs[values <= v + 1e-12]), numeric(1))
    table <- data.frame(Demand = values, Probability = probs, `Cumulative F(d)` = cumulative,
      check.names = FALSE)
    table$`Q*` <- ifelse(seq_along(values) == k, "<- smallest d with F(d) >= critical ratio", "")
    demand$note <- note
  }
  e <- expected(q_round)
  sold <- q_round - e[["over"]]
  profit <- price * sold + salvage * e[["over"]] - cost * q_round - penalty * e[["short"]]
  order <- max(0, q_round - start)
  list(co = co, cu = cu, ratio = ratio, z = z, q_star = q_star, q = q_round, order = order, start = start,
       expected_short = e[["short"]], expected_over = e[["over"]],
       expected_cost = co * e[["over"]] + cu * e[["short"]], expected_profit = profit,
       mean = mu, sd = sigma, type = demand$type, table = table, cdf = cdf, note = demand$note,
       cost = cost, price = price, salvage = salvage, penalty = penalty)
}

# ---------------------------------------------------------------------
# ABC analysis
# ---------------------------------------------------------------------

inv_abc <- function(items, demand, unit_cost, a_limit = 0.80, b_limit = 0.95) {
  if (!length(items)) pp_stop("The item list is empty.")
  if (length(demand) != length(items) || length(unit_cost) != length(items)) pp_stop("Each item needs a demand and a unit cost.")
  missing <- which(is.na(items) | !nzchar(trimws(as.character(items))))
  if (length(missing)) pp_stop(sprintf("Item code is missing in row %d.", missing[1L]))
  bad <- which(!is.finite(demand) | !is.finite(unit_cost))
  if (length(bad)) pp_stop(sprintf("Missing or non-numeric demand or unit cost for item %s (row %d).", items[bad[1L]], bad[1L]))
  negative <- which(demand < 0 | unit_cost < 0)
  if (length(negative)) pp_stop(sprintf("Negative demand or unit cost for item %s (row %d).", items[negative[1L]], negative[1L]))
  if (!is.finite(a_limit) || !is.finite(b_limit) || a_limit <= 0 || b_limit <= a_limit || b_limit > 1) {
    pp_stop("Class limits must satisfy 0 < A limit < B limit <= 100%.")
  }
  volume <- demand * unit_cost
  total <- sum(volume)
  if (total <= 0) pp_stop("The total annual $ volume is zero. Check demand and unit costs.")
  o <- order(-volume, seq_along(volume))
  share <- volume[o] / total
  cumulative <- cumsum(share)
  tol <- 1e-9
  class <- ifelse(cumulative <= a_limit + tol, "A", ifelse(cumulative <= b_limit + tol, "B", "C"))
  table <- data.frame(Rank = seq_along(o), Item = as.character(items[o]), `Annual demand` = demand[o],
    `Unit cost` = unit_cost[o], `Annual $ volume` = volume[o], `Share (%)` = 100 * share,
    `Cumulative (%)` = 100 * cumulative, `Cumulative items (%)` = 100 * seq_along(o) / length(o),
    Class = class, check.names = FALSE, stringsAsFactors = FALSE)
  summary <- do.call(rbind, lapply(c("A", "B", "C"), function(k) {
    rows <- table$Class == k
    data.frame(Class = k, Items = sum(rows), `Items (%)` = 100 * mean(rows),
      `Annual $ volume` = sum(table$`Annual $ volume`[rows]),
      `Volume (%)` = 100 * sum(table$`Annual $ volume`[rows]) / total, check.names = FALSE)
  }))
  list(table = table, summary = summary, total = total, a_limit = a_limit, b_limit = b_limit,
       duplicates = unique(items[duplicated(items)]))
}

# ---------------------------------------------------------------------
# Item list helpers (upload) and the multi-item policy table
# ---------------------------------------------------------------------

inv_guess_columns <- function(names) {
  key <- tolower(gsub("[^a-z0-9]+", " ", tolower(names)))
  key <- trimws(key)
  pick <- function(patterns, taken) {
    for (p in patterns) {
      hit <- which(grepl(p, key) & !names %in% taken)
      if (length(hit)) return(names[hit[1L]])
    }
    ""
  }
  out <- list()
  taken <- character()
  rules <- list(
    item = c("^item", "code", "sku", "^part", "product", "^name"),
    order_cost = c("order cost", "ordering", "setup", "set up", "^k$", "^k "),
    holding = c("holding", "^h$", "^h "),
    production = c("production", "^p$", "^p "),
    lead_time = c("lead"),
    demand = c("demand", "annual usage", "usage", "lambda"),
    unit_cost = c("unit cost", "unit price", "^cost$", "price", "^c$", "cost"))
  for (field in names(rules)) {
    out[[field]] <- pick(rules[[field]], taken)
    if (nzchar(out[[field]])) taken <- c(taken, out[[field]])
  }
  out
}

inv_numeric_column <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)), fixed = TRUE)))
}

# Policy for every item. `items` has columns item, demand (annual), order_cost,
# holding (annual, may be NA), unit_cost (may be NA), production (annual, may be NA),
# lead_time (years).
inv_policy_table <- function(items, rate = NA_real_, working_days = 250) {
  if (!nrow(items)) pp_stop("The item list is empty.")
  rows <- lapply(seq_len(nrow(items)), function(i) {
    it <- items[i, , drop = FALSE]
    label <- as.character(it$item)
    result <- tryCatch({
      h <- it$holding
      if (!is.finite(h)) {
        if (!is.finite(rate)) pp_stop("no holding cost (enter an h column or the interest rate I)")
        if (!is.finite(it$unit_cost)) pp_stop("no unit cost for I x c")
        h <- rate * it$unit_cost
      }
      p <- it$production
      if (is.finite(p) && p > 0) {
        r <- inv_epq(it$demand, p, it$order_cost, h, it$lead_time)
        pol <- r$rounded
        list(method = "EPQ", q_star = r$q_star, q = pol$q, r = pol$reorder$reorder_point,
             on_way = pol$reorder$orders_on_way, n = pol$runs_per_year, cycle = pol$cycle,
             ordering = pol$setup, holding = pol$holding, total = pol$total,
             note = if (!pol$reorder$feasible) "No feasible whole-unit setup trigger. Review lead time and downtime before using this lot size." else "")
      } else {
        r <- inv_eoq(it$demand, it$order_cost, h, it$lead_time)
        pol <- r$rounded
        list(method = "EOQ", q_star = r$q_star, q = pol$q, r = pol$reorder$reorder_point,
             on_way = pol$reorder$orders_on_way, n = pol$orders_per_year, cycle = pol$cycle,
             ordering = pol$ordering, holding = pol$holding, total = pol$relevant, note = "")
      }
    }, error = function(e) list(method = "-", q_star = NA, q = NA, r = NA, on_way = NA, n = NA, cycle = NA,
                                 ordering = NA, holding = NA, total = NA, note = conditionMessage(e)))
    data.frame(Item = label, Method = result$method, `Q* (exact)` = result$q_star,
      `Order quantity Q` = result$q, `Reorder point R` = result$r,
      `Orders on the way at reorder` = result$on_way, `Orders per year` = result$n,
      `Time between orders (working days)` = result$cycle * working_days,
      `Annual ordering/setup cost` = result$ordering, `Annual holding cost` = result$holding,
      `Annual ordering/setup + holding cost` = result$total, Note = result$note,
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
