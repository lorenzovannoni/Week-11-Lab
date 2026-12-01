# Main analysis for the Week 12/13 lab
# Run from the main project folder with: source("run_analysis.R")

library(tidyverse)
source("bike_functions.R")

# Settings -------------------------------------------------------------------
window_start <- ymd_hms("2022-02-16 00:00:00")
window_end   <- ymd_hms("2022-02-22 00:00:00")   # 6 days
n_days       <- 150
seed         <- 1560

# Load data ------------------------------------------------------------------
trips <- read_csv("data/sample_bike.csv",
                  col_types = cols(start_station = col_character(),
                                   end_station = col_character(),
                                   start_time = col_datetime(),
                                   end_time = col_datetime())) %>%
  rename(row_id = 1)

range(trips$start_time)   # check the window fits inside the data

stations   <- setdiff(unique(c(trips$start_station, trips$end_station)), "R")
fleet_size <- 3 * length(stations)   # explain your choice in the write-up

# Estimate and fill rates ----------------------------------------------------
rates <- estimate_arrival_rates(trips, window_start, window_end)
sum(is.na(rates$rate))    # how many NA rates
mean(is.na(rates$rate))   # what fraction

filled_rates <- fill_na_rates(rates)
stopifnot(!any(is.na(filled_rates$rate)))

# Placements -----------------------------------------------------------------
even_placement   <- round_to_fleet(rep(1, length(stations)), stations, fleet_size)
demand_placement <- make_demand_placement(filled_rates, stations, fleet_size)
stopifnot(sum(even_placement) == fleet_size, sum(demand_placement) == fleet_size)

# One simulated day ----------------------------------------------------------
set.seed(seed)
day_start <- ymd_hms("2022-02-23 00:00:00")
day_end   <- ymd_hms("2022-02-24 00:00:00")

requests <- simulate_arrivals(filled_rates, day_start, day_end)
nrow(requests)    # how many requests in one day
head(requests)

evaluate_placement(requests, even_placement)[1:2]     # served, unserved
evaluate_placement(requests, demand_placement)[1:2]

# Compare placements ---------------------------------------------------------
set.seed(seed)
results <- run_comparison(filled_rates, even_placement, demand_placement,
                          n_sim_days, day_start, day_end)
write_csv(results, "results/daily_results.csv")
