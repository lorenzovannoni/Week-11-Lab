# Week-11-Lab
Repository for the STAT 1560 Week 11 and Week 12/13 labs. Danny and Lorenzo

# Bike-Share Placement Simulation

We use past bike-share trips to estimate when users request trips, simulate those requests, and compare two ways of placing a fixed fleet of bikes at stations at the start of the day: an even placement and one based on estimated demand.

## Files

- `bike_functions.R` – all of the functions:
  - `make_events()` and `track_inventory()` – helpers from Week 10 that rebuild each station's bike count over time.
  - `measure_availability(trips, window_start, window_end)` – the fraction of each hour that each station had at least one bike.
  - `estimate_arrival_rates(data, window_start, window_end)` – hourly request rate for each origin–destination pair, adjusted for times the origin had no bikes. Returns `NA` when the origin never had a bike in that hour.
  - `simulate_arrivals(rates, start_time, end_time)` – simulates requests from the rates using thinning.
  - `fill_na_rates(rates)` – replaces each `NA` rate with the average of that pair's other hours (0 if every hour is `NA`).
  - `round_to_fleet(weights, stations, fleet_size)` – turns weights into whole bike counts that add up to the fleet size.
  - `make_demand_placement(rates, stations, fleet_size)` – places bikes in proportion to each station's expected daily departures.
  - `evaluate_placement(requests, placement)` – plays out one day of requests and counts served and unserved requests.
  - `run_comparison(rates, even_placement, demand_placement, n_sim_days, day_start, day_end)` – simulates many days and evaluates both placements on the same requests each day.
- `tests/test_bikes.R` – checks with known answers for every function.
- `run_analysis.R` – the main analysis. The settings (observation window, number of simulated days, seed) are at the top.
- `results/` – output from `run_analysis.R`:
  - `daily_results.csv` – served and unserved requests for each simulated day and placement.
  - `summary_table.csv` – mean served and unserved requests per day for each placement.
  - `served_difference.png` – histogram of the daily difference in requests served (demand minus even).
- `Week-11-Lab.Rproj` – RStudio project file.

## Data

The raw data is `sample_bike.csv`, from the STAT 1560 course data folder. It is not in this repository. Put it in a folder named `data/` in the main project folder, so the path is `data/sample_bike.csv`. The `.gitignore` keeps `data/` out of Git.

## Required packages

- `tidyverse` (we use `readr`, `dplyr`, `tidyr`, `lubridate` and `ggplot2`)
- `testthat`

Install them with `install.packages(c("tidyverse", "testthat"))`.

## How to run

Open `Week-11-Lab.Rproj` in RStudio (or set the main project folder as the working directory), then:

```r
source("tests/test_bikes.R")   # run the tests; ends with "All tests passed"
source("run_analysis.R")       # run the analysis and save the results to results/
```
