# Main analysis for the Week 12/13 lab
# Run from the main project folder with: source("run_analysis.R")

library(tidyverse)
source("bike_functions.R")

# Settings -------------------------------------------------------------------
seed <- 1560
fleet_size <- 224   # bikes stocked on Feb 15 in the sample data
n_days <- 150       # simulated days (the lab asks for 100-200)
window_start <- ymd_hms("2022-02-16 00:00:00")
window_end <- ymd_hms("2022-02-22 00:00:00")

set.seed(seed)

# Load the data --------------------------------------------------------------
bike <- read_csv("data/sample_bike.csv",
                 col_types = cols(start_station = col_character(),
                                  end_station = col_character(),
                                  start_time = col_datetime(),
                                  end_time = col_datetime())) %>%
  rename(row_id = 1)

# Estimate arrival rates -----------------------------------------------------
rates <- estimate_arrival_rates(bike, window_start, window_end)

# Simulate one day of requests -----------------------------------------------
day_start <- window_end
one_day <- simulate_arrivals(rates, day_start, day_start + days(1))
nrow(one_day)

# Next: create and evaluate placements, then save tables and figures to results/
# (evaluate_placement() will go in bike_functions.R)
