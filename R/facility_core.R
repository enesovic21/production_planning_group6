# Facility layout and facility location calculations (Assignment 4).
# Pure functions: no Shiny code here, so they can be tested with Rscript.

# ---------------------------------------------------------------------
# Input parsing
# ---------------------------------------------------------------------

# Converts a character matrix from an input grid to numbers.
# allow_m = TRUE accepts "M" (not allowed) and returns it as NA with a
# logical "forbidden" attribute.
fac_parse_matrix <- function(m, label, allow_m = FALSE, allow_negative = FALSE) {
  m <- as.matrix(m)
  if (!length(m)) pp_stop(sprintf("Enter the %s.", label))
  text <- trimws(as.character(m))
  forbidden <- allow_m & toupper(text) == "M"
  values <- suppressWarnings(as.numeric(sub(",", ".", text, fixed = TRUE)))
  values[forbidden] <- NA_real_
  where <- function(k) {
    i <- ((k - 1L) %% nrow(m)) + 1L
    j <- ((k - 1L) %/% nrow(m)) + 1L
    rn <- rownames(m); cn <- colnames(m)
    sprintf("row %s, column %s", if (is.null(rn)) i else rn[i], if (is.null(cn)) j else cn[j])
  }
  blank <- which(!nzchar(text))
  if (length(blank) == length(text)) pp_stop(sprintf("Enter the %s, or click Load example data.", label))
  if (length(blank)) pp_stop(sprintf("Missing value in the %s (%s).", label, where(blank[1L])))
  bad <- which(!forbidden & !is.finite(values))
  if (length(bad)) {
    hint <- if (allow_m) " Use a number or M for a pair that is not allowed." else ""
    pp_stop(sprintf("The %s contains a value that is not a number (%s).%s", label, where(bad[1L]), hint))
  }
  if (!allow_negative) {
    negative <- which(!forbidden & values < 0)
    if (length(negative)) pp_stop(sprintf("Negative value in the %s (%s).", label, where(negative[1L])))
  }
  out <- matrix(values, nrow(m), ncol(m), dimnames = dimnames(m))
  attr(out, "forbidden") <- matrix(forbidden, nrow(m), ncol(m), dimnames = dimnames(m))
  out
}

fac_labels <- function(text, n, prefix) {
  default <- if (identical(prefix, "letters")) {
    if (n <= 26L) LETTERS[seq_len(n)] else paste0("D", seq_len(n))
  } else paste(prefix, seq_len(n))
  if (is.null(text) || !nzchar(trimws(text))) return(default)
  given <- trimws(strsplit(text, ",", fixed = TRUE)[[1L]])
  given <- given[nzchar(given)]
  out <- default
  out[seq_len(min(n, length(given)))] <- given[seq_len(min(n, length(given)))]
  make.unique(out, sep = " ")
}

# ---------------------------------------------------------------------
# Facility layout: from-to chart
# ---------------------------------------------------------------------

fac_from_to <- function(trips, distance, unit_cost = 1, top_n = 3L) {
  if (!identical(dim(trips), dim(distance))) pp_stop("The trip and distance matrices must have the same size.")
  if (length(unit_cost) != 1L || !is.finite(unit_cost) || unit_cost < 0) {
    pp_stop("Enter a non-negative cost per unit distance.")
  }
  cost <- trips * distance * unit_cost
  dimnames(cost) <- dimnames(trips)
  positive <- which(cost > 0)
  top_n <- max(0L, as.integer(top_n))
  order_cells <- positive[order(-cost[positive], positive)]
  # Keep ties with the last highlighted value so equal cells are treated alike.
  if (length(order_cells) > top_n && top_n > 0L) {
    threshold <- cost[order_cells[top_n]]
    order_cells <- order_cells[cost[order_cells] >= threshold]
  } else if (top_n == 0L) order_cells <- integer()
  highlight <- matrix(FALSE, nrow(cost), ncol(cost))
  highlight[order_cells] <- TRUE
  top <- data.frame(
    From = rownames(cost)[((order_cells - 1L) %% nrow(cost)) + 1L],
    To = colnames(cost)[((order_cells - 1L) %/% nrow(cost)) + 1L],
    Trips = trips[order_cells], Distance = distance[order_cells], Cost = cost[order_cells],
    `Share of total (%)` = if (sum(cost) > 0) 100 * cost[order_cells] / sum(cost) else 0,
    check.names = FALSE, stringsAsFactors = FALSE)
  list(cost = cost, row_totals = rowSums(cost), col_totals = colSums(cost), total = sum(cost),
       highlight = highlight, top = top)
}

# ---------------------------------------------------------------------
# Facility layout: assignment model with the Hungarian method
# ---------------------------------------------------------------------

# Maximum matching on the zero cells (Kuhn's augmenting paths).
fac_zero_matching <- function(zero) {
  env <- new.env(parent = emptyenv())
  env$match_col <- rep(NA_integer_, ncol(zero))
  augment <- function(r) {
    for (cc in which(zero[r, ])) {
      if (env$seen[cc]) next
      env$seen[cc] <- TRUE
      if (is.na(env$match_col[cc]) || augment(env$match_col[cc])) {
        env$match_col[cc] <- r
        return(TRUE)
      }
    }
    FALSE
  }
  for (r in seq_len(nrow(zero))) {
    env$seen <- rep(FALSE, ncol(zero))
    augment(r)
  }
  match_row <- rep(NA_integer_, nrow(zero))
  used <- which(!is.na(env$match_col))
  match_row[env$match_col[used]] <- used
  list(row = match_row, col = env$match_col)
}

# Minimum set of lines covering all zeros (Konig's theorem).
fac_zero_cover <- function(zero, matching) {
  visited_r <- is.na(matching$row)
  visited_c <- rep(FALSE, ncol(zero))
  queue <- which(visited_r)
  while (length(queue)) {
    r <- queue[1L]; queue <- queue[-1L]
    for (cc in which(zero[r, ] & !visited_c)) {
      visited_c[cc] <- TRUE
      r2 <- matching$col[cc]
      if (!is.na(r2) && !visited_r[r2]) {
        visited_r[r2] <- TRUE
        queue <- c(queue, r2)
      }
    }
  }
  list(rows = !visited_r, cols = visited_c)
}

fac_hungarian <- function(cost, forbidden = NULL) {
  cost <- as.matrix(cost)
  machines <- nrow(cost); locations <- ncol(cost)
  if (machines < 1L || locations < 1L) pp_stop("Enter at least one machine and one location.")
  if (machines > locations) {
    pp_stop("There are more machines than locations. Every machine needs its own location; add locations.")
  }
  if (is.null(forbidden)) forbidden <- matrix(FALSE, machines, locations)
  forbidden <- as.matrix(forbidden)
  row_names <- if (is.null(rownames(cost))) paste("Machine", seq_len(machines)) else rownames(cost)
  col_names <- if (is.null(colnames(cost))) paste("Location", seq_len(locations)) else colnames(cost)
  dummy <- locations - machines
  values <- cost
  values[forbidden] <- 0
  if (dummy > 0L) {
    values <- rbind(values, matrix(0, dummy, locations))
    forbidden <- rbind(forbidden, matrix(FALSE, dummy, locations))
    row_names <- c(row_names, paste("Dummy", seq_len(dummy)))
  }
  n <- locations
  dimnames(values) <- dimnames(forbidden) <- list(row_names, col_names)
  allowed <- values[!forbidden]
  scale <- max(1, abs(allowed))
  big <- (n + 1) * scale * 10
  a <- values
  a[forbidden] <- big
  tol <- 1e-9 * scale
  clean <- function(x) { x[abs(x) < tol] <- 0; x }
  steps <- list()
  row_min <- apply(a, 1L, min)
  a <- clean(sweep(a, 1L, row_min))
  steps[[length(steps) + 1L]] <- list(title = "Step 1 - Row reduction",
    note = sprintf("Subtract each row minimum: %s.", paste(sprintf("%s = %s", row_names, pp_num(row_min, 2, TRUE)), collapse = "; ")),
    matrix = a)
  col_min <- apply(a, 2L, min)
  a <- clean(sweep(a, 2L, col_min))
  steps[[length(steps) + 1L]] <- list(title = "Step 2 - Column reduction",
    note = sprintf("Subtract each column minimum: %s.", paste(sprintf("%s = %s", col_names, pp_num(col_min, 2, TRUE)), collapse = "; ")),
    matrix = a)
  iteration <- 0L
  repeat {
    zero <- abs(a) <= tol
    matching <- fac_zero_matching(zero)
    cover <- fac_zero_cover(zero, matching)
    lines <- sum(cover$rows) + sum(cover$cols)
    if (lines >= n) {
      steps[[length(steps) + 1L]] <- list(
        title = sprintf("Step %d - Optimality test", length(steps) + 1L),
        note = sprintf("%d lines are needed to cover all zeros, equal to n = %d. An optimal assignment exists among the zeros.", lines, n),
        matrix = a, cover_rows = cover$rows, cover_cols = cover$cols)
      break
    }
    iteration <- iteration + 1L
    if (iteration > 50L * n) pp_stop("The Hungarian method did not converge. Check the cost matrix.")
    uncovered <- a[!cover$rows, !cover$cols, drop = FALSE]
    delta <- min(uncovered)
    steps[[length(steps) + 1L]] <- list(
      title = sprintf("Step %d - Cover zeros (iteration %d)", length(steps) + 1L, iteration),
      note = sprintf("%d lines cover all zeros (fewer than n = %d). The smallest uncovered value is %s: subtract it from uncovered cells and add it to cells covered twice.",
                     lines, n, pp_num(delta, 2, TRUE)),
      matrix = a, cover_rows = cover$rows, cover_cols = cover$cols)
    a[!cover$rows, !cover$cols] <- a[!cover$rows, !cover$cols] - delta
    a[cover$rows, cover$cols] <- a[cover$rows, cover$cols] + delta
    a <- clean(a)
  }
  assignment <- matching$row
  if (any(forbidden[cbind(seq_len(n), assignment)])) {
    pp_stop("No feasible assignment avoids every pair marked M. Allow more machine-location pairs.")
  }
  real <- seq_len(machines)
  table <- data.frame(Machine = row_names[real], Location = col_names[assignment[real]],
                      Cost = values[cbind(real, assignment[real])], stringsAsFactors = FALSE)
  unused <- if (dummy > 0L) col_names[assignment[-real]] else character()
  assigned <- matrix(FALSE, n, n)
  assigned[cbind(seq_len(n), assignment)] <- TRUE
  list(table = table, total = sum(table$Cost), steps = steps, assigned = assigned,
       original = values, forbidden = forbidden, dummy = dummy, unused_locations = unused,
       final = a)
}

# ---------------------------------------------------------------------
# Facility layout: pairwise exchange (CRAFT idea)
# ---------------------------------------------------------------------

fac_flow_matrix <- function(flow, mode = "from_to") {
  if (identical(mode, "pairs")) flow[lower.tri(flow)] <- 0
  diag(flow) <- 0
  flow
}

fac_rectilinear <- function(x, y) abs(outer(x, x, "-")) + abs(outer(y, y, "-"))

fac_layout_cost <- function(x, y, flow) sum(flow * fac_rectilinear(x, y))

fac_pairwise_exchange <- function(x, y, flow, labels = NULL, max_iterations = 100L) {
  n <- length(x)
  if (n < 2L) pp_stop("Enter at least two departments.")
  if (length(y) != n || any(dim(flow) != n)) pp_stop("Centroids and the flow matrix must have the same number of departments.")
  if (is.null(labels)) labels <- LETTERS[seq_len(n)]
  start_x <- x; start_y <- y
  current <- fac_layout_cost(x, y, flow)
  initial <- current
  pairs <- utils::combn(n, 2L)
  iterations <- list()
  tol <- 1e-9 * max(1, abs(current))
  for (k in seq_len(max_iterations)) {
    costs <- vapply(seq_len(ncol(pairs)), function(p) {
      i <- pairs[1L, p]; j <- pairs[2L, p]
      xx <- x; yy <- y
      xx[c(i, j)] <- x[c(j, i)]; yy[c(i, j)] <- y[c(j, i)]
      fac_layout_cost(xx, yy, flow)
    }, numeric(1))
    best <- which.min(costs)
    improves <- costs[best] < current - tol
    candidates <- data.frame(Exchange = sprintf("%s <-> %s", labels[pairs[1L, ]], labels[pairs[2L, ]]),
      `Total cost after exchange` = costs, `Change` = costs - current,
      check.names = FALSE, stringsAsFactors = FALSE)
    iterations[[k]] <- list(iteration = k, start_cost = current, candidates = candidates,
      best = best, applied = improves,
      exchange = if (improves) candidates$Exchange[best] else NA_character_)
    if (!improves) break
    i <- pairs[1L, best]; j <- pairs[2L, best]
    x[c(i, j)] <- x[c(j, i)]; y[c(i, j)] <- y[c(j, i)]
    current <- costs[best]
  }
  positions <- data.frame(Department = labels, `Initial x` = start_x, `Initial y` = start_y,
    `Final x` = x, `Final y` = y, check.names = FALSE, stringsAsFactors = FALSE)
  list(initial_cost = initial, final_cost = current, iterations = iterations,
       positions = positions, x = x, y = y)
}

# ---------------------------------------------------------------------
# Facility location: weighted factor rating and break-even analysis
# ---------------------------------------------------------------------

fac_factor_rating <- function(weights, scores, factors = NULL, sites = NULL) {
  scores <- as.matrix(scores)
  if (length(weights) != nrow(scores)) pp_stop("Enter one weight for each factor.")
  if (any(!is.finite(weights)) || any(weights < 0)) pp_stop("Weights must be non-negative numbers.")
  if (sum(weights) <= 0) pp_stop("At least one weight must be positive.")
  if (is.null(factors)) factors <- rownames(scores)
  if (is.null(sites)) sites <- colnames(scores)
  weighted <- scores * weights
  dimnames(weighted) <- list(factors, sites)
  total <- colSums(weighted)
  rank <- rank(-total, ties.method = "min")
  ranking <- data.frame(Rank = rank, Site = sites, `Weighted score` = total,
    check.names = FALSE, stringsAsFactors = FALSE)
  ranking <- ranking[order(ranking$Rank, seq_along(sites)), , drop = FALSE]
  rownames(ranking) <- NULL
  list(weighted = weighted, total = total, ranking = ranking, weight_sum = sum(weights),
       best = sites[rank == 1L])
}

fac_breakeven <- function(fixed, variable, sites, volume = NA_real_) {
  k <- length(fixed)
  if (k < 2L) pp_stop("Enter at least two candidate sites.")
  if (length(variable) != k || length(sites) != k) pp_stop("Enter a fixed and a variable cost for every site.")
  if (any(!is.finite(c(fixed, variable))) || any(c(fixed, variable) < 0)) {
    pp_stop("Fixed and variable costs must be non-negative numbers.")
  }
  cross <- list()
  for (i in seq_len(k - 1L)) for (j in (i + 1L):k) {
    if (isTRUE(all.equal(variable[i], variable[j]))) next
    v <- (fixed[j] - fixed[i]) / (variable[i] - variable[j])
    if (v > 0) cross[[length(cross) + 1L]] <- data.frame(`Site pair` = paste(sites[i], "-", sites[j]),
      `Crossover volume` = v, `Total cost at crossover` = fixed[i] + variable[i] * v,
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  crossovers <- if (length(cross)) do.call(rbind, cross) else
    data.frame(`Site pair` = character(), `Crossover volume` = numeric(), `Total cost at crossover` = numeric(), check.names = FALSE)
  if (nrow(crossovers)) crossovers <- crossovers[order(crossovers$`Crossover volume`), , drop = FALSE]
  cheapest_at <- function(v) {
    total <- fixed + variable * v
    sites[abs(total - min(total)) <= 1e-9 * max(1, abs(min(total)))]
  }
  points <- sort(unique(c(0, crossovers$`Crossover volume`)))
  ranges <- list()
  for (p in seq_along(points)) {
    lower <- points[p]
    upper <- if (p < length(points)) points[p + 1L] else Inf
    mid <- if (is.finite(upper)) (lower + upper) / 2 else lower + max(1, lower)
    best <- paste(cheapest_at(mid), collapse = " = ")
    if (length(ranges) && ranges[[length(ranges)]]$best == best) {
      ranges[[length(ranges)]]$upper <- upper
    } else ranges[[length(ranges) + 1L]] <- list(lower = lower, upper = upper, best = best)
  }
  envelope <- data.frame(`From volume` = vapply(ranges, `[[`, numeric(1), "lower"),
    `To volume` = vapply(ranges, `[[`, numeric(1), "upper"),
    `Cheapest site` = vapply(ranges, `[[`, character(1), "best"),
    check.names = FALSE, stringsAsFactors = FALSE)
  at_volume <- NULL
  if (length(volume) == 1L && is.finite(volume)) {
    if (volume < 0) pp_stop("The planned volume cannot be negative.")
    total <- fixed + variable * volume
    at_volume <- data.frame(Site = sites, `Fixed cost` = fixed, `Variable cost per unit` = variable,
      `Total cost at volume` = total, check.names = FALSE, stringsAsFactors = FALSE)
    at_volume <- at_volume[order(total), , drop = FALSE]
    rownames(at_volume) <- NULL
  }
  list(crossovers = crossovers, envelope = envelope, at_volume = at_volume,
       cheapest = if (!is.null(at_volume)) cheapest_at(volume) else character(),
       fixed = fixed, variable = variable, sites = sites, volume = volume)
}

# ---------------------------------------------------------------------
# Facility location: load-distance, centre of gravity, single facility
# ---------------------------------------------------------------------

fac_check_points <- function(x, y, w, label = "existing points") {
  if (length(x) < 1L) pp_stop(sprintf("Enter at least one of the %s.", label))
  if (any(!is.finite(c(x, y)))) pp_stop(sprintf("Coordinates of the %s must be numbers.", label))
  if (any(!is.finite(w)) || any(w < 0)) pp_stop(sprintf("Loads of the %s must be non-negative numbers.", label))
  if (sum(w) <= 0) pp_stop("At least one load or weight must be positive.")
}

fac_distance <- function(x0, y0, x, y, metric = "rectilinear") {
  if (identical(metric, "euclidean")) sqrt((x0 - x)^2 + (y0 - y)^2) else abs(x0 - x) + abs(y0 - y)
}

fac_gravity <- function(x, y, w) c(x = sum(w * x) / sum(w), y = sum(w * y) / sum(w))

fac_load_distance <- function(px, py, load, cx, cy, sites, metric = "rectilinear") {
  fac_check_points(px, py, load)
  if (!length(cx) || any(!is.finite(c(cx, cy)))) pp_stop("Enter the coordinates of every candidate site.")
  scores <- vapply(seq_along(cx), function(k) sum(load * fac_distance(cx[k], cy[k], px, py, metric)), numeric(1))
  table <- data.frame(Site = sites, x = cx, y = cy, `Load-distance score` = scores,
    Rank = rank(scores, ties.method = "min"), check.names = FALSE, stringsAsFactors = FALSE)
  gravity <- fac_gravity(px, py, load)
  list(table = table, best = sites[scores == min(scores)], gravity = gravity,
       gravity_score = sum(load * fac_distance(gravity[["x"]], gravity[["y"]], px, py, metric)),
       metric = metric)
}

# Weighted median rule for one coordinate.
fac_weighted_median <- function(coord, w, axis = "x") {
  values <- sort(unique(coord))
  weights <- vapply(values, function(v) sum(w[coord == v]), numeric(1))
  cumulative <- cumsum(weights)
  half <- sum(w) / 2
  tol <- 1e-9 * max(1, sum(w))
  k <- which(cumulative >= half - tol)[1L]
  exact <- abs(cumulative[k] - half) <= tol && k < length(values)
  range <- if (exact) values[c(k, k + 1L)] else rep(values[k], 2L)
  table <- data.frame(coordinate = values, Weight = weights, `Cumulative weight` = cumulative,
    check.names = FALSE)
  names(table)[1L] <- paste("Sorted", axis)
  table$Median <- ifelse(seq_along(values) == k, "<- median", "")
  list(table = table, value = range[1L], range = range, half = half, tie = exact)
}

fac_rectilinear_minisum <- function(x, y, w) {
  fac_check_points(x, y, w)
  mx <- fac_weighted_median(x, w, "x")
  my <- fac_weighted_median(y, w, "y")
  cost <- sum(w * (abs(mx$value - x) + abs(my$value - y)))
  list(x = mx, y = my, point = c(x = mx$value, y = my$value), cost = cost)
}

fac_weiszfeld <- function(x, y, w, tolerance = 1e-4, max_iterations = 100L, start = NULL) {
  fac_check_points(x, y, w)
  if (!is.finite(tolerance) || tolerance <= 0) pp_stop("Enter a positive stopping tolerance.")
  cost_at <- function(p) sum(w * sqrt((p[1] - x)^2 + (p[2] - y)^2))
  gravity <- fac_gravity(x, y, w)
  p <- if (is.null(start)) unname(gravity) else start
  rows <- list(data.frame(Iteration = 0L, x = p[1], y = p[2], `Total weighted distance` = cost_at(p),
                          `Step length` = NA_real_, check.names = FALSE))
  status <- "max_iterations"
  stopped_at <- NA_integer_
  for (k in seq_len(max_iterations)) {
    d <- sqrt((p[1] - x)^2 + (p[2] - y)^2)
    if (any(d < 1e-12)) { status <- "at_point"; stopped_at <- which(d < 1e-12)[1L]; break }
    factor <- w / d
    new <- c(sum(factor * x), sum(factor * y)) / sum(factor)
    step <- sqrt(sum((new - p)^2))
    p <- new
    rows[[length(rows) + 1L]] <- data.frame(Iteration = k, x = p[1], y = p[2],
      `Total weighted distance` = cost_at(p), `Step length` = step, check.names = FALSE)
    if (step < tolerance) { status <- "converged"; break }
  }
  # Optimality test when an iterate lands on an existing point (Kuhn's condition).
  point_optimal <- NA
  if (identical(status, "at_point")) {
    i <- stopped_at
    others <- setdiff(seq_along(x), i)
    d <- sqrt((x[i] - x[others])^2 + (y[i] - y[others])^2)
    keep <- d > 1e-12
    pull <- c(sum(w[others][keep] * (x[i] - x[others][keep]) / d[keep]),
              sum(w[others][keep] * (y[i] - y[others][keep]) / d[keep]))
    point_optimal <- sqrt(sum(pull^2)) <= sum(w[abs(x - x[i]) + abs(y - y[i]) < 1e-12]) + 1e-9
  }
  list(iterations = do.call(rbind, rows), point = c(x = p[1], y = p[2]), cost = cost_at(p),
       status = status, gravity = gravity, point_optimal = point_optimal, stopped_at = stopped_at)
}
