pp_presentation_styles <- function() {
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::tags$style(shiny::HTML("
      :root { --pp-ink:#172b3a; --pp-muted:#647887; --pp-accent:#167d83; --pp-accent-dark:#105d63; --pp-bg:#f3f6f8; --pp-line:#dce5e9; }
      body { background:var(--pp-bg); color:var(--pp-ink); font-family: Inter, 'Segoe UI', Arial, sans-serif; }
      .navbar { background:#142b3a !important; border:0; border-radius:0; box-shadow:0 3px 14px rgba(13,35,48,.16); margin-bottom:26px; }
      .navbar-default .navbar-brand, .navbar-default .navbar-nav>li>a { color:#eaf3f5 !important; font-weight:600; letter-spacing:.2px; }
      .navbar-default .navbar-nav>li>a:hover, .navbar-default .navbar-nav>.active>a { background:#20505a !important; color:white !important; }
      .navbar-default .navbar-brand { font-size:18px; }
      .container-fluid { max-width:1500px; }
      h3 { color:#173747; font-weight:750; letter-spacing:-.4px; margin-top:8px; margin-bottom:20px; }
      h4 { color:#24616a; font-weight:700; margin-top:18px; }
      .well { background:#fff; border:1px solid var(--pp-line); border-radius:13px; box-shadow:0 5px 18px rgba(30,58,72,.045); }
      .main-panel, .tab-content { background:transparent; }
      .pp-hint { background:#e7f2f1; border:1px solid #d1e6e3; border-left:4px solid var(--pp-accent); color:#294b50; font-size:14px; line-height:1.55; padding:12px 15px; margin:0 0 18px; border-radius:8px; }
      .pp-hint strong { display:block; color:#12666b; margin-bottom:3px; }
      .form-control { border:1px solid #cbd8de; border-radius:7px; box-shadow:none; min-height:38px; }
      .form-control:focus { border-color:#4b9b9c; box-shadow:0 0 0 3px rgba(22,125,131,.12); }
      .control-label { color:#344e5c; font-weight:650; }
      .btn { border-radius:7px; font-weight:650; padding:8px 13px; transition:all .15s ease; }
      .btn-default { color:#24545c; border-color:#b9d0d2; background:#f7fbfb; }
      .btn-default:hover { background:#e7f2f1; border-color:#7fb3b3; }
      .btn-primary { background:var(--pp-accent); border-color:var(--pp-accent); }
      .btn-primary:hover, .btn-primary:focus { background:var(--pp-accent-dark); border-color:var(--pp-accent-dark); }
      .nav-tabs>li>a { color:#45616d; font-weight:650; border-radius:7px 7px 0 0; }
      .nav-tabs>li.active>a, .nav-tabs>li.active>a:hover { color:#12666b; border-top:3px solid var(--pp-accent); border-bottom-color:#fff; }
      table.dataTable { border-collapse:separate !important; border-spacing:0; }
      table.dataTable thead th { background:#eaf1f3; color:#284653; border-bottom:1px solid #cfdbdf !important; }
      .dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { border:1px solid #cbd8de; border-radius:6px; padding:5px 8px; }
      .pp-footer { display:flex; justify-content:space-between; gap:12px; padding:18px 24px; margin-top:30px; color:#71828c; border-top:1px solid var(--pp-line); font-size:12px; letter-spacing:.3px; }
      /* Main application navigation: a fixed vertical rail on the left. */
      body { padding-left:260px; }
      body > .navbar.navbar-default {
        position:fixed; z-index:1030; top:0; left:0; bottom:0; width:240px;
        height:100vh; margin:0; padding:18px 12px; overflow-y:auto;
        display:block; border-radius:0; box-shadow:3px 0 16px rgba(13,35,48,.13);
      }
      body > .navbar.navbar-default > .container-fluid {
        width:100%; max-width:none; padding:0; display:flex; flex-direction:column;
      }
      body > .navbar.navbar-default .navbar-header { float:none; width:100%; }
      body > .navbar.navbar-default .navbar-brand {
        display:block; float:none; height:auto; white-space:normal;
        line-height:1.45; padding:12px 13px 22px; font-size:18px;
      }
      body > .navbar.navbar-default .navbar-collapse {
        display:block !important; height:auto !important; padding:0;
        border:0; box-shadow:none; overflow:visible;
      }
      body > .navbar.navbar-default .navbar-nav {
        float:none; width:100%; margin:0; display:flex; flex-direction:column; gap:7px;
      }
      body > .navbar.navbar-default .navbar-nav > li { float:none; width:100%; }
      body > .navbar.navbar-default .navbar-nav > li > a {
        white-space:normal; padding:13px 14px; border-radius:9px;
        line-height:1.35; transition:background .15s ease;
      }
      body > .navbar.navbar-default .navbar-toggle { display:none; }
      body > .container-fluid { max-width:none; padding-left:28px; padding-right:28px; }
      .pp-footer { margin-left:0; }
      @media (max-width:767px) {
        body { padding-left:0; }
        body > .navbar.navbar-default {
          position:relative; width:100%; height:auto; bottom:auto; padding:8px 12px;
          margin-bottom:15px; overflow:visible;
        }
        body > .navbar.navbar-default > .container-fluid { display:block; }
        body > .navbar.navbar-default .navbar-header { display:flex; align-items:center; justify-content:space-between; }
        body > .navbar.navbar-default .navbar-brand { padding:10px 12px; }
        body > .navbar.navbar-default .navbar-toggle { display:block; }
        body > .navbar.navbar-default .navbar-collapse { display:none !important; }
        body > .navbar.navbar-default .navbar-collapse.in { display:block !important; }
        body > .navbar.navbar-default .navbar-nav { display:flex; }
        body > .container-fluid { padding-left:15px; padding-right:15px; }
        .pp-footer { flex-direction:column; padding:14px; }
      }
    "))
  )
}

pp_presentation_hint <- function(label, detail) {
  shiny::tags$p(class = "pp-hint", shiny::tags$strong(label), detail)
}

pp_forecast_hint <- function(method) {
  detail <- switch(method,
    moving_average = "The next forecast is the average of the last N observations. A larger N smooths short-term changes.",
    weighted_average = "Choose how much each recent observation counts. Enter weights from newest to oldest so they sum to 1.",
    ses = "Tracks the series level. Higher alpha gives the most recent observation more influence.",
    holt = "Tracks both level and trend. Alpha updates the level and beta updates the slope.",
    seasonal_factors = "Estimates a repeating seasonal pattern around a stable level. A factor of 1.2 means 20% above the baseline.",
    decomposition = "Centered moving averages help isolate the seasonal pattern. The method forecasts the adjusted trend and restores seasonality.",
    winters = "Updates level, trend and seasonality together. Set the cycle length first. Automatic fitting needs observations after the initial cycles.",
    ar = "Uses past values of the series. The order p gives the number of past values used.",
    ma = "Uses past forecast shocks. The order q gives the number of past shocks used.",
    arma = "Combines past values and past shocks. Use it for a series with a stable level after any needed transformation.",
    arima = "Differencing removes persistent changes in level when appropriate. The orders p, d and q count past values, differences and past shocks.",
    auto_arima = "Searches candidate models using AICc. Open the diagnostics to check whether the residuals still show a pattern.")
  if (!is.null(detail)) pp_presentation_hint("Method note", detail)
}

pp_plan_hint <- function(method) {
  detail <- switch(method,
    chase = "Adjust the workforce as demand changes. Carry stock when needed to cover closed periods or the ending stock target.",
    level = "Keep the same workforce throughout the horizon. Inventory built in quieter periods can cover later demand.",
    mixed = "Choose when the workforce can change. The plan keeps the preceding workforce in all other periods.",
    lp = "Minimize total cost while meeting demand and stock requirements. Enable overtime, idle time or subcontracting to test added flexibility.",
    transport_northwest = "Allocate supply in period order, starting at the upper-left eligible cell. This is a starting plan for comparison.",
    transport_least_cost = "Allocate to the cheapest eligible cell first. Compare its cost with the verified Minimum Cost plan.",
    transport_optimal = "Find the least costly feasible allocation across regular production, overtime and subcontracting. Earlier production can be carried forward as stock.",
    disaggregation = "Split in-house production among families. The square-root rule uses each family's setup cost and annual usage and respects entered bounds.")
  if (!is.null(detail)) pp_presentation_hint("Planning note", detail)
}
