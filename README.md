# Production Planning Studio | Group 6

> **Automated testing on December 31, 2026.** All 57 checks in the four project test scripts and 74 additional checks passed. Browser interaction was not verified.

**EMU 341 · Production Planning & Control**

This R Shiny application helps users forecast demand, compare production plans, evaluate facility layouts and locations, and set inventory policies. Start with the included examples or upload your own data.

## Getting started

Install [R](https://cloud.r-project.org/) and extract the entire ZIP archive. Keep the `R/` folder next to `app.R`. The first launch may take a few minutes if the application needs to download missing packages from CRAN.

- **Windows** — Double-click `Run_App_Windows.bat` and keep the terminal window open while using the app.
- **RStudio** — Open `production_planning_group6.Rproj`, open `app.R`, and click **Run App**.

If package installation fails, check your internet connection and run `source("setup.R")` in the RStudio Console from the project folder. Then click **Run App** again.

## Workspaces

| Workspace | What you can do |
| --- | --- |
| Data Management | Upload a CSV or XLSX, select the worksheet, target and period, and edit the series before forecasting. |
| Forecasting | Compare moving and weighted averages, simple exponential smoothing, quick seasonal factors, Holt, seasonal decomposition, Winters, AR, MA, ARMA and ARIMA. Box-Jenkins parameters are estimated by conditional least squares for the orders you enter. |
| Aggregate Planning | Choose a chase, level or mixed workforce plan, solve an LP with overtime, idle time and subcontracting, compare transportation allocations, or split production among product families with the square-root rule. |
| Facility Layout | From-to chart (cost matrix, row and column totals, largest cells) and an assignment model with the Hungarian method (M for pairs that are not allowed, dummy machines when there are more locations). |
| Facility Location | Weighted factor rating and break-even analysis (cost lines, crossover volumes, cheapest site for a volume), load-distance scores with the centre of gravity, and the single new facility problem: weighted median rule (rectilinear) and Weiszfeld iterations (Euclidean). |
| Inventory Planning | Upload an item list (Excel or CSV) or enter one item by hand. ABC analysis with a Pareto chart, EOQ with the reorder point (also when the lead time is longer than the cycle), production lot size (EPQ), all-units quantity discount, newsvendor (normal or discrete demand) and a policy table for all items. Results can be downloaded as CSV or Excel. |

## Entering data

Enter the model inputs before running a calculation. Table sizes, display controls, solver settings and the ABC limits remain available at startup. Example buttons only fill data when clicked. For inventory calculations, enter the working days per year in the item data panel.

For EPQ, the setup must fit between production runs. If the lead time exceeds the downtime or a rounded trigger exceeds peak inventory, the app warns you and leaves that trigger unavailable. The displayed cycle is theoretical until the setup is feasible.

## Where to find the sample data

The first three workspaces appear in the navigation bar as **Data Workspace**, **Forecast Lab**, and **Production Plans**, respectively.

| Task | Where to start |
| --- | --- |
| Forecast demand | Upload `forecasting_test_data.xlsx` or `tests/fixtures/seasonal_demand.csv` in **Data Workspace**. Select the series there, then open **Forecast Lab**. |
| Compare production plans | Upload `examples/aggregate_plan.csv` directly in **Production Plans**. This workspace uses its own demand and working-day data. |
| Evaluate a layout or location | Open a method in **Facility Layout** or **Facility Location** and click **Load example data**. |
| Analyze inventory | Click **Load example item list** or upload `examples/inventory_items.xlsx` or `examples/inventory_items.csv`. For discrete newsvendor demand, use `examples/newsvendor_demand.csv`. |

## Three worked examples

Use these examples to check your results against known values. All file paths start at the project folder.

### 1. Forecast demand for period 49

1. In **Data Workspace**, upload `tests/fixtures/seasonal_demand.csv`. Select `Demand` as the target and `Period` as the period.
2. In **Forecast Lab**, open **Stationary Series** and select **Moving Average**.
3. Set **Window selection** to **Manual**, enter **N = 3**, and click **Run Forecast**.

**Expected forecast: 197 units.** The last three observations are 195, 209, and 187. Their average is (195 + 209 + 187) / 3 = 197.

### 2. Compare chase and level production plans

In **Production Plans**, upload `examples/aggregate_plan.csv`. Demand is 30, 10, and 20 units over three one-day periods. Use the same settings for both plans.

| Setting | Value |
| --- | --- |
| Demand and production units | Units |
| Working time and currency | Days and TRY |
| Initial workforce | 1 worker |
| Initial and target ending inventory | 0 units each |
| Ending inventory rule | Minimum |
| Productivity (K) | 10 units per worker per day |
| Hiring and firing costs | 5 and 3 TRY per worker, respectively |
| Holding cost | 1 TRY per unit per period |
| Regular production cost | 2 TRY per unit |
| Overtime premium and subcontracting cost | 0 each |

Run **Chase** and **Level** separately and compare the results.

| Expected result | Chase | Level |
| --- | --- | --- |
| Workers by period | 3, 1, 2 | 3, 3, 3 |
| Ending inventory by period | 0, 0, 0 | 0, 20, 30 |
| Total cost | **141 TRY** | **240 TRY** |

The level plan keeps all three workers after the first period. It produces 30 extra units and incurs 50 TRY in holding costs. The chase plan saves **99 TRY** overall, even after accounting for hiring and firing.

### 3. Check material handling costs

Open **Facility Layout**, select **From-To Chart**, and click **Load example data**. Keep the four departments and the unit cost of 2.

**Expected total cost: 6,500.** Each cell equals the number of trips multiplied by distance and unit cost. For example, the first department sends 20 trips to the second over a distance of 10, so that cell contributes 20 × 10 × 2 = 400. The total includes every direction of travel.

## Automated tests

To check the models from a terminal, open the project folder and run the following commands with `Rscript` on your PATH.

```sh
Rscript --vanilla tests/run_tests.R
Rscript --vanilla tests/run_integration.R
Rscript --vanilla tests/run_aggregate_methods.R
Rscript --vanilla tests/run_facility_inventory.R
```

The integration test saves one-step forecast results to `tests/holdout_results.csv`.
