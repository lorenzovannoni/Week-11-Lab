# Tests for bike_functions.R
# Run from the main project folder with: source("tests/test_bikes.R")

library(tidyverse)
library(testthat)
source("bike_functions.R")
set.seed(1560)

bike <- read_csv("data/sample_bike.csv",
                 col_types = cols(start_station = col_character(),
                                  end_station = col_character(),
                                  start_time = col_datetime(),
                                  end_time = col_datetime())) %>%
  rename(row_id = 1)

window_start <- ymd_hms("2022-02-16 00:00:00")
window_end <- ymd_hms("2022-02-22 00:00:00")
rates <- estimate_arrival_rates(bike, window_start, window_end)

# estimate_arrival_rates() ---------------------------------------------------

# A bike is added to A at 9:00 on day 1 and taken from A to B at 9:00 on day 2.
# Over two days: observed rate = 1/2, availability = 1/2, so rate = 1
tiny <- tibble(
  row_id = c(1, 2),
  start_station = c("R", "A"),
  end_station = c("A", "B"),
  start_time = ymd_hms(c("2022-02-16 09:00:00", "2022-02-17 09:00:00")),
  end_time = ymd_hms(c("2022-02-16 09:00:00", "2022-02-17 09:10:00"))
)
tiny_rates <- estimate_arrival_rates(tiny, ymd_hms("2022-02-16 00:00:00"),
                                     ymd_hms("2022-02-18 00:00:00"))

# A station that never has a bike
no_bikes <- tibble(
  row_id = 1,
  start_station = "A",
  end_station = "B",
  start_time = ymd_hms("2022-02-16 09:00:00"),
  end_time = ymd_hms("2022-02-16 09:10:00")
)
no_bike_rates <- estimate_arrival_rates(no_bikes, ymd_hms("2022-02-16 00:00:00"),
                                        ymd_hms("2022-02-17 00:00:00"))

test_that("estimate_arrival_rates gives known answers", {
  hour_9 <- tiny_rates %>% filter(hour == 9)
  expect_equal(hour_9$observed_rate, 0.5)
  expect_equal(hour_9$availability, 0.5)
  expect_equal(hour_9$rate, 1)
  expect_equal(nrow(tiny_rates), 24)
  # zero availability gives NA even when there is a departure
  expect_true(all(no_bike_rates$availability == 0))
  expect_true(all(is.na(no_bike_rates$rate)))
})

test_that("the rate table has the right structure", {
  expect_equal(names(rates), c("origin", "destination", "hour", "observed_rate",
                               "availability", "rate"))
  expect_true(all(rates$hour %in% 0:23))
  expect_true(all(rates$availability >= 0 & rates$availability <= 1))
  expect_true(all(is.na(rates$rate) == (rates$availability == 0)))
})

test_that("estimate_arrival_rates rejects invalid inputs", {
  expect_error(estimate_arrival_rates(bike, window_end, window_start))
  expect_error(estimate_arrival_rates(bike, window_start, ymd_hms("2022-02-21 12:00:00")))
  expect_error(estimate_arrival_rates(bike %>% select(-end_time), window_start, window_end))
  expect_error(estimate_arrival_rates(bike, "2022-02-16", window_end))
})

# simulate_arrivals() --------------------------------------------------------

sim_start <- ymd_hms("2022-02-23 00:00:00")
sim_end <- ymd_hms("2022-02-24 00:00:00")
arrivals <- simulate_arrivals(rates, sim_start, sim_end)

one_pair <- tibble(origin = "A", destination = "B", hour = 0:23,
                   rate = if_else(hour == 8, 3, 0))
constant <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 2)

test_that("zero rates or an empty window give an empty table", {
  empty_window <- simulate_arrivals(rates, sim_start, sim_start)
  expect_equal(nrow(empty_window), 0)
  expect_equal(names(empty_window), c("origin", "destination", "arrival_time"))

  zero_rates <- simulate_arrivals(rates %>% mutate(rate = 0), sim_start, sim_end)
  expect_equal(nrow(zero_rates), 0)
  expect_equal(names(zero_rates), c("origin", "destination", "arrival_time"))
})

test_that("arrivals follow the rates", {
  hour_8_only <- simulate_arrivals(one_pair, sim_start, sim_start + days(5))
  expect_true(all(hour(hour_8_only$arrival_time) == 8))

  # rate 2 per hour for 500 hours: about 1,000 arrivals
  constant_arrivals <- simulate_arrivals(constant, sim_start, sim_start + hours(500))
  expect_true(abs(nrow(constant_arrivals) - 1000) < 100)
})

test_that("arrivals are valid", {
  expect_true(all(arrivals$arrival_time >= sim_start & arrivals$arrival_time < sim_end))
  expect_false(is.unsorted(arrivals$arrival_time))
  stations <- unique(c(rates$origin, rates$destination))
  expect_true(all(arrivals$origin %in% stations))
  expect_true(all(arrivals$destination %in% stations))
})

test_that("simulate_arrivals rejects invalid inputs", {
  expect_error(simulate_arrivals(rates, sim_end, sim_start))
  expect_error(simulate_arrivals(rates %>% select(-rate), sim_start, sim_end))
  expect_error(simulate_arrivals(rates %>% mutate(rate = -1), sim_start, sim_end))
})

# fill_na_rates: NA becomes the pair's average --------------------------------
test_rates <- tibble(origin = "A", destination = "B", hour = 0:2,
                     rate = c(2, NA, 4))
filled <- fill_na_rates(test_rates)
stopifnot(filled$rate == c(2, 3, 4),
          !any(is.na(filled$rate)),
          filled$was_na == c(FALSE, TRUE, FALSE))

# round_to_fleet: matches the hand-worked example -----------------------------
p <- round_to_fleet(c(5, 3, 1), c("A", "B", "C"), 10)
stopifnot(p == c(6, 3, 1), sum(p) == 10, names(p) == c("A", "B", "C"))

# make_demand_placement: adds up to the fleet, no negatives ------------------
test_rates2 <- tibble(origin = c("A", "A", "B"), destination = c("B", "C", "A"),
                      hour = 8, rate = c(3, 2, 3))
dp <- make_demand_placement(test_rates2, c("A", "B", "C"), 10)
stopifnot(sum(dp) == 10, all(dp >= 0), dp["C"] == 0)

# evaluate_placement: hand-traced example ------------------------------------
reqs <- tibble(origin      = c("A", "A", "B", "C"),
               destination = c("B", "C", "B", "A"),
               arrival_time = ymd_hms(c("2022-02-23 08:00:00", "2022-02-23 08:10:00",
                                        "2022-02-23 08:20:00", "2022-02-23 08:30:00")))
start <- c(A = 1, B = 0, C = 0)
out <- evaluate_placement(reqs, start)

stopifnot(out$served == 2, out$unserved == 2,
          out$served + out$unserved == nrow(reqs),          # every request counted
          sum(out$final_inventory) == sum(start),           # bikes conserved
          all(out$final_inventory >= 0),                    # never negative
          out$final_inventory == c(A = 0, B = 1, C = 0))    # matches hand trace

# evaluate_placement: no requests means nothing changes ----------------------
empty <- reqs[0, ]
out0 <- evaluate_placement(empty, start)
stopifnot(out0$served == 0, out0$unserved == 0,
          out0$final_inventory == start)

# simulate_arrivals: zero rates → no requests --------------------------------
set.seed(1)
day_start <- ymd_hms("2022-02-23 00:00:00")
day_end   <- ymd_hms("2022-02-24 00:00:00")

zero_rates <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 0)
stopifnot(nrow(simulate_arrivals(zero_rates, day_start, day_end)) == 0)

# simulate_arrivals: valid times, stations and hours -------------------------
test_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                     rate = case_when(hour == 7 ~ 1, hour == 8 ~ 3, TRUE ~ 0))
sim <- simulate_arrivals(test_rates, day_start, day_end)

stopifnot(sim$arrival_time >= day_start,
          sim$arrival_time < day_end,
          hour(sim$arrival_time) %in% c(7, 8),   # never in a zero-rate hour
          sim$origin == "A",
          sim$destination == "B")

# simulate_arrivals: average counts ≈ expected -------------------------------
n_reps <- 500
count_7 <- numeric(n_reps)
count_8 <- numeric(n_reps)
for (k in 1:n_reps) {
  sim <- simulate_arrivals(test_rates, day_start, day_end)
  count_7[k] <- sum(hour(sim$arrival_time) == 7)
  count_8[k] <- sum(hour(sim$arrival_time) == 8)
}
mean(count_7)   # should be close to 1
mean(count_8)   # should be close to 3
stopifnot(abs(mean(count_7) - 1) < 0.2,
          abs(mean(count_8) - 3) < 0.3)

# run_comparison: same requests for both placements --------------------------
set.seed(2)
res <- run_comparison(test_rates, c(A = 1, B = 1), c(A = 2, B = 0),
                      n_sim_days = 5, day_start, day_end)
even_rows   <- res %>% filter(placement == "even")
demand_rows <- res %>% filter(placement == "demand")

stopifnot(nrow(res) == 10,   # 5 days × 2 placements
          even_rows$served + even_rows$unserved ==
            demand_rows$served + demand_rows$unserved)   # same total each day

# Only reached if every test above passed (a failing test stops the script)
message("All tests passed")
