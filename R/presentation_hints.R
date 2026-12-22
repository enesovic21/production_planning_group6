pp_presentation_styles <- function() {
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::tags$style(shiny::HTML("
      :root { --pp-ink:#1e1b3a; --pp-muted:#6b6888; --pp-accent:#5b4bdb; --pp-accent-dark:#4535b8; --pp-warm:#f0743e;
              --pp-bg:#f6f5fb; --pp-line:#e4e1f3; --pp-soft:#eeebfd; --pp-head:#f1effb; }
      body { color:var(--pp-ink); font-family: Inter, 'Segoe UI', Arial, sans-serif;
             background:radial-gradient(circle at 8% 0%, #e9e5ff 0, rgba(233,229,255,0) 38%),
                        radial-gradient(circle at 100% 15%, #ffefe6 0, rgba(255,239,230,0) 32%), var(--pp-bg);
             background-attachment:fixed; }
      .container-fluid { max-width:1560px; }
      h3 { color:var(--pp-ink); font-weight:800; letter-spacing:-.5px; margin-top:8px; margin-bottom:20px;
           border-left:5px solid var(--pp-accent); padding-left:12px; line-height:1.15; }
      h4 { color:var(--pp-accent-dark); font-weight:700; margin-top:18px; }
      .well { background:#fff; border:1px solid var(--pp-line); border-radius:16px; box-shadow:0 8px 24px rgba(54,44,140,.06); }
      .main-panel, .tab-content { background:transparent; }
      .pp-hint { background:var(--pp-soft); border:1px solid #ddd8fb; border-left:4px solid var(--pp-accent); color:#3a3566; font-size:14px; line-height:1.55; padding:12px 15px; margin:0 0 18px; border-radius:10px; }
      .pp-hint strong { display:block; color:var(--pp-accent-dark); margin-bottom:3px; }
      .form-control { border:1px solid #d6d2ec; border-radius:8px; box-shadow:none; min-height:38px; }
      .form-control:focus { border-color:#8a7ef0; box-shadow:0 0 0 3px rgba(91,75,219,.14); }
      .control-label { color:#3b3860; font-weight:650; }
      .btn { border-radius:9px; font-weight:650; padding:8px 13px; transition:all .15s ease; }
      .btn-default { color:#3f3394; border-color:#cfc9f3; background:#faf9ff; }
      .btn-default:hover { background:var(--pp-soft); border-color:#a79df2; }
      .btn-primary { background:linear-gradient(135deg,#6d5cf0,var(--pp-accent-dark)); border-color:var(--pp-accent-dark); }
      .btn-primary:hover, .btn-primary:focus { background:var(--pp-accent-dark); border-color:var(--pp-accent-dark); }
      .nav-tabs { border-bottom:1px solid var(--pp-line); }
      .nav-tabs>li>a { color:#55527a; font-weight:650; border-radius:9px 9px 0 0; }
      .nav-tabs>li>a:hover { background:var(--pp-soft); border-color:transparent; }
      .nav-tabs>li.active>a, .nav-tabs>li.active>a:hover { color:var(--pp-accent-dark); border-top:3px solid var(--pp-warm); border-bottom-color:#fff; }
      table.dataTable { border-collapse:separate !important; border-spacing:0; }
      table.dataTable thead th { background:var(--pp-head); color:#2d2a52; border-bottom:1px solid #d9d5ee !important; }
      .dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { border:1px solid #d6d2ec; border-radius:6px; padding:5px 8px; }
      .pp-footer { display:flex; justify-content:space-between; gap:12px; padding:18px 24px; margin-top:30px; color:#7d7a99; border-top:1px solid var(--pp-line); font-size:12px; letter-spacing:.3px; }
      .irs--shiny .irs-bar, .irs--shiny .irs-single { background:var(--pp-accent); border-color:var(--pp-accent); }

      /* Main navigation: a floating dock at the bottom of the screen. */
      body { padding:22px 0 128px; }
      body > .container-fluid { max-width:1560px; margin:0 auto; padding-left:28px; padding-right:28px; }
      body > .container-fluid > .tab-content { min-height:calc(100vh - 210px); }
      body > .navbar.navbar-default {
        position:fixed; z-index:1030; top:auto; bottom:16px; left:50%; transform:translateX(-50%);
        width:auto; max-width:calc(100vw - 24px); min-height:0; margin:0; padding:8px 10px;
        border:1px solid rgba(255,255,255,.08); border-radius:24px; overflow-x:auto; overflow-y:hidden;
        background:rgba(30,27,58,.95) !important; -webkit-backdrop-filter:blur(10px); backdrop-filter:blur(10px);
        box-shadow:0 18px 44px rgba(30,27,58,.38), inset 0 1px 0 rgba(255,255,255,.07);
      }
      body > .navbar.navbar-default > .container-fluid { display:flex; align-items:center; gap:6px; width:auto; max-width:none; padding:0; }
      body > .navbar.navbar-default .navbar-header { float:none; flex:0 0 auto; margin:0; }
      body > .navbar.navbar-default .navbar-brand {
        float:none; display:block; height:auto; margin:0 4px 0 0 !important; padding:8px 16px 8px 10px;
        color:#fff !important; font-size:13px; font-weight:800; letter-spacing:.3px; line-height:1.25; white-space:nowrap;
        border-right:1px solid rgba(255,255,255,.14);
      }
      body > .navbar.navbar-default .navbar-collapse { display:flex !important; height:auto !important; padding:0; border:0; box-shadow:none; }
      body > .navbar.navbar-default .navbar-toggle { display:none; }
      body > .navbar.navbar-default .navbar-nav { float:none; display:flex; flex-direction:row; gap:4px; margin:0; }
      body > .navbar.navbar-default .navbar-nav > li { float:none; }
      body > .navbar.navbar-default .navbar-nav > li > a {
        display:flex; flex-direction:column; align-items:center; justify-content:center; gap:6px;
        min-width:92px; padding:10px 12px 8px; border-radius:16px; text-align:center; white-space:nowrap;
        color:#c9c4f2 !important; font-size:11.5px; font-weight:650; letter-spacing:.2px; line-height:1.1;
        transition:background .15s ease, transform .15s ease, color .15s ease;
      }
      body > .navbar.navbar-default .navbar-nav > li > a .fa,
      body > .navbar.navbar-default .navbar-nav > li > a svg { font-size:19px; width:auto; height:19px; margin:0; opacity:.95; }
      body > .navbar.navbar-default .navbar-nav > li > a:hover { background:rgba(255,255,255,.09) !important; color:#fff !important; transform:translateY(-2px); }
      body > .navbar.navbar-default .navbar-nav > .active > a,
      body > .navbar.navbar-default .navbar-nav > .active > a:hover,
      body > .navbar.navbar-default .navbar-nav > .active > a:focus {
        background:linear-gradient(135deg,#7b6cf6,#4f3fc9) !important; color:#fff !important;
        box-shadow:0 8px 18px rgba(91,75,219,.55), inset 0 1px 0 rgba(255,255,255,.25);
      }
      body > .navbar.navbar-default .navbar-nav > .active > a::after {
        content:''; display:block; width:18px; height:3px; border-radius:2px; background:var(--pp-warm); margin-top:1px;
      }

      /* Facility and inventory modules */
      .nav-pills { margin:6px 0 16px; }
      .nav-pills>li>a { border-radius:20px; color:#55527a; font-weight:650; padding:7px 15px; }
      .nav-pills>li.active>a, .nav-pills>li.active>a:hover, .nav-pills>li.active>a:focus { background:var(--pp-accent); }
      .tab-content > .tab-pane { padding-top:14px; }
      .pp-side h4:first-child { margin-top:4px; }
      .pp-example { margin-top:12px; white-space:normal; }
      .pp-side .btn, .pp-inputs .btn { white-space:normal; }
      .pp-inputs .control-label { font-size:13px; }
      .pp-grid-wrap, .pp-matrix-wrap { overflow-x:auto; margin-bottom:14px; }
      table.pp-grid { border-collapse:separate; border-spacing:3px; }
      table.pp-grid th { color:#2d2a52; font-size:12px; font-weight:700; text-align:center; padding:2px 6px; white-space:nowrap; }
      table.pp-grid tbody th { text-align:right; }
      .pp-cell.form-control { width:68px; min-height:32px; height:32px; padding:4px 7px; text-align:right; font-variant-numeric:tabular-nums; }
      table.pp-matrix { border-collapse:separate; border-spacing:0; background:#fff; font-size:13px; font-variant-numeric:tabular-nums;
        border:1px solid var(--pp-line); border-radius:10px; overflow:hidden; box-shadow:0 4px 14px rgba(54,44,140,.06); }
      table.pp-matrix th, table.pp-matrix td { border-right:1px solid #ece9f7; border-bottom:1px solid #ece9f7; padding:6px 11px; text-align:right; white-space:nowrap; }
      table.pp-matrix thead th { background:var(--pp-head); color:#2d2a52; text-align:center; }
      table.pp-matrix tbody th { background:#faf9fe; color:#2d2a52; text-align:left; }
      table.pp-df td:first-child { text-align:left; }
      table.pp-matrix td.pp-hl { background:#ffe2d4; color:#9a3a0f; font-weight:750; }
      table.pp-matrix td.pp-cov { background:#e2ddfc; }
      table.pp-matrix td.pp-cov2 { background:#b9b0f5; font-weight:700; }
      table.pp-matrix td.pp-cov.pp-hl { background:#ffd3be; }
      table.pp-matrix .pp-total { background:#f5f4fc; font-weight:700; }
      table.pp-matrix .pp-grand { background:var(--pp-ink); color:#fff; }
      table.pp-matrix tr.pp-hl-row td { background:#e7e3fd; font-weight:700; }
      .pp-summary { background:#fff; border:1px solid #e2ddf8; border-left:5px solid var(--pp-warm); border-radius:12px;
        padding:13px 16px; margin:4px 0 16px; font-size:15px; line-height:1.55; color:var(--pp-ink); box-shadow:0 6px 18px rgba(54,44,140,.07); }
      .pp-alert { border-radius:10px; }
      .pp-step { background:#fff; border:1px solid var(--pp-line); border-radius:12px; padding:10px 14px 4px; margin-bottom:12px; }
      .pp-step h5 { font-weight:750; color:var(--pp-accent-dark); margin:2px 0 4px; }
      .pp-step-note { color:#55527a; font-size:13px; }
      .pp-conversion { background:#faf9fe; border:1px dashed #d9d4f4; border-radius:8px; padding:7px 10px; }
      .pp-scroll { max-height:420px; overflow-y:auto; }
      .pp-downloads { display:flex; align-items:center; gap:8px; margin:10px 0 18px; }
      .pp-download-label { color:var(--pp-muted); font-size:13px; font-weight:650; margin-right:4px; }
      .pp-inputs h4:first-child { margin-top:2px; }
      .pp-data-ok { color:#1f8a5b; font-weight:650; margin:8px 0; }
      details.pp-columns { margin:8px 0; }
      details.pp-columns summary, details summary { cursor:pointer; color:var(--pp-accent-dark); font-weight:650; margin-bottom:6px; }
      @media (max-width:1100px) {
        body > .navbar.navbar-default .navbar-header { display:none; }
        body > .navbar.navbar-default .navbar-nav > li > a { min-width:72px; padding:9px 8px 7px; font-size:10.5px; }
      }
      @media (max-width:767px) {
        body { padding:12px 0 110px; }
        body > .navbar.navbar-default { left:8px; right:8px; transform:none; max-width:none; bottom:10px; border-radius:20px; }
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
