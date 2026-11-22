# EMU 341 | Production Planning Studio · Group 6

This R Shiny application brings forecasting, aggregate production planning and the unit learning curve into one project. The interface and code are in English.

## Open the application

1. Extract the entire ZIP and open `production_planning_group6.Rproj` in RStudio.
2. In the RStudio Console, run `source("setup.R")`. The script installs any missing packages in your R user library. An internet connection is needed for installation.
3. Open `app.R` and click **Run App**. From a console in the project folder, you can also run `shiny::runApp(".")`.

## Workspaces

| Workspace | What you can do |
| --- | --- |
| Data Management | Upload a CSV or XLSX, select the worksheet, target and period, and edit the series before forecasting. |
| Forecasting | Compare moving and weighted averages, simple exponential smoothing, quick seasonal factors, Holt, seasonal decomposition, Winters, AR, MA, ARMA, ARIMA and automatic ARIMA. |
| Aggregate Planning | Choose a chase, level or mixed workforce plan, solve an LP with overtime, idle time and subcontracting, compare transportation allocations, or split production among product families with the square-root rule. |
| Learning Curve | Change the learning rate to explore the time required for each of the first 50 units. |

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

**Learning curve.** Select **Learning Curve** and leave the learning rate at **80%**. With a first-unit time of 100, the second unit takes **80** and the fourth takes **64** time units. These are individual unit times.

## Reading the results

Forecast errors use actual minus forecast. The first periods needed to initialize a model and the next period with unknown demand are omitted from error calculations. Where parameters are chosen from the data, the reported selection-period errors describe that sample. Box–Jenkins models also show ACF/PACF, coefficients, residual checks and prediction intervals.

Aggregate planning uses forecasts and working days uploaded in its own tab. Costs and productivity refer to the chosen planning units. The plan displays the continuous workforce solution alongside the rounded result when applicable, with feasibility and final inventory reported. Transportation offers both starting allocations and a cost-minimizing solution.

## Verification

From the extracted project folder, run the following in a terminal with Rscript on the path.

```sh
Rscript --vanilla tests/run_tests.R
Rscript --vanilla tests/run_integration.R
Rscript --vanilla tests/run_aggregate_methods.R
```

The integration suite writes one-step holdout results for the bundled synthetic series to `tests/holdout_results.csv`. The included `manifest.json` describes the application entry point and R dependencies for Connect Cloud.

## Project origin

This edition adapts Eren Yaman Kendi's public Group 75 course project (revision `55dc880`) to the provided Group 6 starter. It retains the starter's individual-unit learning curve and its choice of MAD, MSE or MAPE for moving-average window selection. [Group 75 reference project](https://github.com/erenyamankendi/production_planning_group75/tree/55dc88075b072fc5a128e9bee80f0fe1d9ff68e8)


## Interface edition

This edition applies a separate visual theme and navigation labels. Forecasting, aggregate-planning, data-processing and learning-curve calculations remain in the existing R modules. The project-origin note above is retained.
