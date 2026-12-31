# Production Planning Studio | Group 6

**EMU 341 | Production Planning and Control**

## Project Objectives

We developed this R Shiny application to help planners estimate demand, decide how much to produce and manage inventory. It also helps them compare facility locations and reduce the cost of moving materials between departments.

The five planning modules use tables, charts and cost measures to show how different decisions affect the results. Each of the 11 forecasting methods has its own dataset. Uploading or editing data in one method leaves all other methods unchanged.

## Getting Started

Install [R](https://cloud.r-project.org/) and extract the entire ZIP archive. Keep the `R/` folder next to `app.R`. The first launch may take a few minutes if the application needs to download missing packages from CRAN.

- **Windows** — Double-click `Run_App_Windows.bat` and keep the terminal window open while using the app.
- **RStudio** — Open `production_planning_group6.Rproj`, open `app.R`, and click **Run App**.

If package installation fails, check your internet connection and run `source("setup.R")` in the RStudio Console from the project folder. Then click **Run App** again.

## Workspaces

| Workspace | What you can do |
| --- | --- |
| Forecasting | Compare moving and weighted averages, simple exponential smoothing, quick seasonal factors, Holt, seasonal decomposition, Winters, AR, MA, ARMA and ARIMA. Box-Jenkins parameters are estimated by conditional least squares for the orders you enter. |
| Aggregate Planning | Choose a chase, level or mixed workforce plan, solve an LP with overtime, idle time and subcontracting, compare transportation allocations, or split production among product families with the square-root rule. |
| Facility Layout | From-to chart (cost matrix, row and column totals, largest cells) and an assignment model with the Hungarian method (M for pairs that are not allowed, dummy machines when there are more locations). |
| Facility Location | Weighted factor rating and break-even analysis (cost lines, crossover volumes, cheapest site for a volume), load-distance scores with the centre of gravity, and the single new facility problem: weighted median rule (rectilinear) and Weiszfeld iterations (Euclidean). |
| Inventory Planning | Upload an item list (Excel or CSV) or enter one item by hand. ABC analysis with a Pareto chart, EOQ with the reorder point (also when the lead time is longer than the cycle), production lot size (EPQ), all-units quantity discount, newsvendor (normal or discrete demand) and a policy table for all items. Results can be downloaded as CSV or Excel. |

### Using a forecasting method

1. Open **Forecasting**, choose a series type and select a method.
2. Upload an Excel or CSV file under **Input data**. For dates, select the correct calendar interval.
3. Open **Data preview** to check, sort or edit the rows. You can also enter data manually with **Add row**.
4. Enter the model settings and click **Run Forecast**. Run it again after changing the data or settings.

To compare methods on the same series, upload the same file in each method.

## Input and Output Guide

The table lists the main inputs and results for each module. The exact fields depend on the method you choose.

| Module | Main inputs | Results |
| --- | --- | --- |
| Forecasting | Historical demand, period labels and model settings | Next-period forecast, fitted values, charts and forecast errors (MAD, MSE and MAPE) |
| Aggregate Planning | Demand by period, working days, workforce, productivity, inventory targets and costs | Production and staffing plans, inventory levels and a cost breakdown |
| Facility Layout | Trips, distances and handling cost, or a machine-location cost matrix | Handling costs by department or a minimum-cost machine assignment |
| Facility Location | Site scores and weights, fixed and variable costs, or coordinates and loads | Site rankings, break-even volumes, distance scores or a proposed location |
| Inventory Planning | Demand, ordering and holding costs, lead time and working days per year | ABC classes, order or production quantities, reorder points and policy costs |

For EPQ, the app warns you if setup takes longer than the time between production runs or if the rounded reorder point exceeds maximum stock.

## Sample Data

Sample data loads only when you choose a file or click an example button.

| Task | Where to start |
| --- | --- |
| Forecast demand | Upload `forecasting_test_data.xlsx` or `tests/fixtures/seasonal_demand.csv` in the selected **Forecasting** method. Select the worksheet for Excel, then choose the target series and period column. |
| Compare production plans | Upload `examples/aggregate_plan.csv` directly in **Aggregate Planning**. This workspace uses its own demand and working-day data. |
| Evaluate a layout or location | Open a method in **Facility Layout** or **Facility Location** and click **Load example data**. |
| Analyze inventory | Click **Load example item list** or upload `examples/inventory_items.xlsx` or `examples/inventory_items.csv`. For discrete newsvendor demand, use `examples/newsvendor_demand.csv`. |

## Testing and Validation

On December 31, 2026, a Codex AI agent ran **131 automated checks**. All passed. The four scripts in this repository account for 57 checks. The other 74 ran separately and covered startup, navigation labels, numerical comparisons and invalid inputs.

The project tests cover forecasting, file imports, production costs, facility decisions and inventory policies. The integration test replaces one CSV with an Excel worksheet, edits its values and checks that the other ten forecasts stay unchanged. Browser interactions and deployment on Posit Cloud were not verified.

To repeat the 57 project checks, run these commands in a terminal from the project folder with `Rscript` on your PATH.

```sh
Rscript --vanilla tests/run_tests.R
Rscript --vanilla tests/run_integration.R
Rscript --vanilla tests/run_aggregate_methods.R
Rscript --vanilla tests/run_facility_inventory.R
```

The integration test saves one-step forecast results to `tests/holdout_results.csv`.
