# Week-11-Lab
Repository for the STAT 1560 Week 11 and Week 12/13 labs. Danny and Lorenzo

# Bike-Share Arrival Simulation

We estimate when users request bike-share trips from past trip data, simulate those requests, and use the simulation to compare ways of placing bikes at stations at the start of the day.

## Files

- `bike_functions.R` – all of the functions:
  - `estimate_arrival_rates(data, window_start, window_end)` estimates the hourly request rate for each origin–destination station pair, adjusting for times when the origin station had no bikes.
  - `simulate_arrivals(rates, start_time, end_time)` uses those rates to simulate customer requests over a time window.
  - `make_events()` and `track_inventory()` are helpers from Week 10 that rebuild station inventories for `estimate_arrival_rates()`.
- `tests/test_bikes.R` – checks with known answers for the functions.
- `run_analysis.R` – the main analysis. All settings (fleet size, number of simulated days, seed, observation window) are at the top.
- `results/` – tables and figures made by `run_analysis.R`.

## Data

The raw data is `sample_bike.csv` from the STAT 1560 course data. It is not in this repository. Put it in a folder named `data/` in the main project folder, so the path is `data/sample_bike.csv`. The `.gitignore` keeps `data/` out of Git.

## Required packages

- `tidyverse` (includes `lubridate`)
- `testthat`

## How to run

Open the main project folder in R (or set it as the working directory), then:

```r
source("tests/test_bikes.R")   # run the tests
source("run_analysis.R")       # run the analysis
```
