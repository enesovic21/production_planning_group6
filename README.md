# EMU 341 | Production Planning Studio · Group 6

This R Shiny application brings forecasting, aggregate production planning, facility layout, facility location and inventory planning into one project. The interface and code are in English.

## Quick start

1. Install R from [cloud.r-project.org](https://cloud.r-project.org) if it is not installed yet.
2. Get the project folder: on GitHub click **Code → Download ZIP** and extract the whole ZIP (right-click, **Extract All**), or run `git clone` with the repository URL. The app does not run from inside a ZIP.
3. **Windows:** double-click `Run_App_Windows.bat`. It finds R, installs any missing packages (the first start needs internet access and can take a few minutes) and opens the app in your web browser. Keep the black window open while you use the app.
4. **macOS, Linux or RStudio:** follow the steps below.

Sample data: `forecasting_test_data.xlsx` (forecasting series) and the files in `examples/`.

## Open the application

1. Extract the entire ZIP and open `production_planning_group6.Rproj` in RStudio.
2. Open `app.R` and click **Run App**. The application now detects missing R packages and attempts to install them automatically from CRAN the first time it starts. An internet connection is required for the initial installation.
3. If automatic installation is blocked, open the RStudio Console and run `source("setup.R")` to retry the installation; then click **Run App** again. You can also start the app from the console with `shiny::runApp(".")`.

## Workspaces

| Workspace | What you can do |
| --- | --- |
| Data Management | Upload a CSV or XLSX, select the worksheet, target and period, and edit the series before forecasting. |
| Forecasting | Compare moving and weighted averages, simple exponential smoothing, quick seasonal factors, Holt, seasonal decomposition, Winters, AR, MA, ARMA, ARIMA and automatic ARIMA. |
| Aggregate Planning | Choose a chase, level or mixed workforce plan, solve an LP with overtime, idle time and subcontracting, compare transportation allocations, or split production among product families with the square-root rule. |
| Facility Layout | From-to chart (cost matrix, row and column totals, largest cells), assignment model with the Hungarian method (M for pairs that are not allowed, dummy machines when there are more locations), and pairwise exchange (CRAFT idea) with the cost of every candidate exchange in each iteration. |
| Facility Location | Weighted factor rating and break-even analysis (cost lines, crossover volumes, cheapest site for a volume), load-distance scores with the centre of gravity, and the single new facility problem: weighted median rule (rectilinear) and Weiszfeld iterations (Euclidean). |
| Inventory Planning | Upload an item list (Excel or CSV) or enter one item by hand. ABC analysis with a Pareto chart, EOQ with the reorder point (also when the lead time is longer than the cycle), production lot size (EPQ), all-units quantity discount, newsvendor (normal or discrete demand) and a policy table for all items. Results can be downloaded as CSV or Excel. |

## Reproduce three results

**Forecast.** Open **Data Management**, upload `tests/fixtures/seasonal_demand.csv`, and select `Demand` as the target and `Period` as the period. In **Forecasting → Stationary Series → Moving Average**, choose manual selection, set **N = 3**, and click **Run Forecast**. The final three actuals are 195, 209 and 187. Their mean is **197 units**, the forecast for period 49. Under automatic selection, choose MAD, MSE or MAPE. **Method details** shows the candidate windows over the same evaluation periods, including ties. A zero actual in those periods makes MAPE undefined.

**Production plan.** In **Aggregate Planning**, upload `examples/aggregate_plan.csv`. It contains demand of 30, 10 and 20 units over three one-day periods. Use **units** for both demand and planning quantity, **days** for working time, and **TRY** for currency. Set starting workforce to **1**, starting and ending inventory to **0**, and the ending rule to **Minimum**. Enter **K = 10** units per worker per day. Set hiring to **5**, firing to **3**, holding to **1**, regular production to **2**, and both overtime premium and subcontracting cost to **0**. Run **Chase** and **Level** separately.

| Result | Chase | Level |
| --- | --- | --- |
| Workers in periods 1, 2 and 3 | 3, 1, 2 | 3, 3, 3 |
| Ending inventory by period | 0, 0, 0 | 0, 20, 30 |
| Hiring + firing + holding + regular production (TRY) | 15 + 6 + 0 + 120 | 10 + 0 + 50 + 180 |
| Total cost (TRY) | **141** | **240** |

The first period requires three workers to produce 30 units. The level plan keeps all three workers through the lower-demand periods and ends with 30 units in stock. Both examples use illustrative data.

**Facility and inventory modules.** Every tab has a **Load example data** button. Expected results: from-to chart total cost **6,500**; Hungarian assignment total **15**; pairwise exchange from **6,000** to **3,100**; break-even (Akron / Bowling Green / Chicago) crossovers at **1,000**, **1,600** and **2,500** units with Bowling Green cheapest at 2,000 units; all-units discount (Nahmias paper bags) **Q = 500** at **198.10** per year; EOQ example **Q = 289**, reorder point **71** units with one order on the way. The item list in `examples/inventory_items.csv` (or `.xlsx`) can be uploaded in **Inventory Planning**; `examples/newsvendor_demand.csv` is a discrete demand table for the newsvendor tab.

## Reading the results

Forecast errors use actual minus forecast. The first periods needed to initialize a model and the next period with unknown demand are omitted from error calculations. Where parameters are chosen from the data, the reported selection-period errors describe that sample. Box–Jenkins models also show ACF/PACF, coefficients, residual checks and prediction intervals.

Inventory planning converts every input to a yearly basis before calculating: one year equals the working days entered, 52 weeks or 12 months. Order quantities and reorder points are rounded up to whole units, and the tables show both the exact optimum and the cost of the rounded policy.

Aggregate planning uses forecasts and working days uploaded in its own tab. Costs and productivity refer to the chosen planning units. The plan displays the continuous workforce solution alongside the rounded result when applicable, with feasibility and final inventory reported. Transportation offers both starting allocations and a cost-minimizing solution.

## Verification

From the extracted project folder, run the following in a terminal with Rscript on the path.

```sh
Rscript --vanilla tests/run_tests.R
Rscript --vanilla tests/run_integration.R
Rscript --vanilla tests/run_aggregate_methods.R
Rscript --vanilla tests/run_facility_inventory.R
```

The integration suite writes one-step holdout results for the bundled synthetic series to `tests/holdout_results.csv`. The included `manifest.json` describes the application entry point and R dependencies for Connect Cloud.

## Project origin

This edition adapts Eren Yaman Kendi's public Group 75 course project (revision `55dc880`) to the provided Group 6 starter. It retains the starter's choice of MAD, MSE or MAPE for moving-average window selection. [Group 75 reference project](https://github.com/erenyamankendi/production_planning_group75/tree/55dc88075b072fc5a128e9bee80f0fe1d9ff68e8)


## Interface edition

This edition applies a separate visual theme and navigation labels. Forecasting, aggregate-planning and data-processing calculations remain in the existing R modules. The project-origin note above is retained.

Assignments 4 and 5 add `R/facility_core.R`, `R/facility_layout.R`, `R/facility_location.R`, `R/inventory_core.R`, `R/inventory_planning.R` and `R/ui_helpers.R`. The calculations live in the `*_core.R` files, separate from the interface, and are checked by `tests/run_facility_inventory.R` (the Hungarian method is cross-checked against `lpSolve`). Excel downloads use the `writexl` package, which `setup.R` installs with the others.
