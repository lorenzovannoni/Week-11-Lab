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


#' Fill in NA arrival rates
#'
#' @description A rate is NA when the origin never had a bike during that hour,
#' so demand couldn't be measured. Each NA is replaced with the average of that
#' pair's non-NA rates. If every hour of a pair is NA, its rate is set to 0.
#'
#' @param rates data frame from estimate_arrival_rates()
#' @return the same data frame with no NA rates, plus a was_na column that marks
#' which rates were filled in
fill_na_rates <- function(rates) {
  stopifnot(is.data.frame(rates),
            c("origin", "destination", "hour", "rate") %in% names(rates))

  rates %>%
    group_by(origin, destination) %>%
    mutate(pair_mean = mean(rate, na.rm = TRUE),
           pair_mean = if_else(is.nan(pair_mean), 0, pair_mean),
           was_na = is.na(rate),
           rate = if_else(was_na, pair_mean, rate)) %>%
    ungroup() %>%
    select(-pair_mean)
}

#' Round fractional bike counts so they add up to fleet_size
#'
#' @param weights numeric vector, one per station (bigger = more bikes)
#' @param stations station names, same order as weights
#' @param fleet_size total number of bikes
#' @return named integer vector of bikes per station, summing to fleet_size
round_to_fleet <- function(weights, stations, fleet_size) {
  exact <- weights / sum(weights) * fleet_size
  bikes <- floor(exact)
  leftover <- fleet_size - sum(bikes)
  extra <- order(exact - bikes, decreasing = TRUE)[seq_len(leftover)]
  bikes[extra] <- bikes[extra] + 1
  setNames(bikes, stations)
}

#' Place bikes in proportion to expected daily departures
#'
#' @param rates filled rates (no NAs) from fill_na_rates()
#' @param stations all station names (not "R")
#' @param fleet_size total number of bikes
#' @return named integer vector of bikes per station
make_demand_placement <- function(rates, stations, fleet_size) {
  stopifnot(!any(is.na(rates$rate)), fleet_size >= 0)

  departures <- rates %>%
    group_by(origin) %>%
    summarize(daily = sum(rate), .groups = "drop")

  daily <- departures$daily[match(stations, departures$origin)]
  daily[is.na(daily)] <- 0

  if (sum(daily) == 0) daily <- rep(1, length(stations))  # no demand → even
  round_to_fleet(daily, stations, fleet_size)
}

# evaluate_placement() will go here next
