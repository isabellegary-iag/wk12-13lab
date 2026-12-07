library(testthat)
library(lubridate)
source("../bike_functions.R")
# if the libraries are in the source, you don't need them again
set.seed(1560)

# Rate estimation: 
# Calculate a rate by hand, including days with no trips and the 
# adjustment for bike availability.
rate_test_df <- data.frame(
  X = 1:4,
  start_station = c("R", "R", "A", "A"),
  end_station   = c("A", "A", "B", "R"),
  start_time = as.POSIXct(c("2022-02-01 08:00:00", 
                            "2022-02-01 08:00:00",
                            "2022-02-01 08:30:00", 
                            "2022-02-01 09:00:00"), 
                          tz = "UTC"),
  end_time   = as.POSIXct(c("2022-02-01 08:00:00", 
                            "2022-02-01 08:00:00",
                            "2022-02-01 08:40:00", 
                            "2022-02-01 09:00:00"), 
                          tz = "UTC"),
  customer_type = c("None", "None", "Sub", "None")
)

test_that("Estimated rates match hand calculation", {
  output <- estimate_arrival_rates(rate_test_df, "2022-02-01", "2022-02-03")
  expect_equal(nrow(output), 24)
  # make sure the output has one row per hour (0-23)
  hour8 <- output[output$hour == 8,]
  # From Feb 1-Feb 3, hour 8 has 1 trip (over 2 days)
  # Rate = 0.5
  expect_equal(hour8$observed_rate, 0.5)
  # Bike was only available at half of the time
  expect_equal(hour8$availability, 0.5)
  # Actual demand is observed / availability 
  expect_equal(hour8$rate, 1)
})

test_that("zero availability gives NA rate", {
  out <- estimate_arrival_rates(rate_test_df, "2022-02-01", "2022-02-03")
  h3 <- out[out$hour == 3, ]
  # At hour 3, there were no trps and no available bikes
  expect_equal(h3$observed_rate, 0)
  expect_equal(h3$availability, 0)
  # Returns NA for demand 
  expect_true(is.na(h3$rate))
})

# Arrival simulation: Check that zero rates produce no requests and that 
# simulated times, stations, and acceptance probabilities are valid. 
# Compare average counts over repeated simulations with the expected counts.

s <- as.POSIXct("2022-02-16 00:00:00", tz = "UTC")
e <- s + 86400 # one full day
# rate table for a single pair A -> B, with one rate per hour (0-23)
mk_rates <- function(r) data.frame(origin = "A", 
                                   destination = "B",
                                   hour = 0:23, 
                                   rate = r)

test_that("zero rates produce no requests", {
  output <- simulate_arrival_rates(mk_rates(rep(0, 24)), s, e)
  # makes an empty table (no requests)
  expect_equal(nrow(output), 0)
  expect_named(output, c("origin", "destination", "arrival_time"))
})

test_that("simulated times and stations are valid", {
  # rate of 5 for A --> B of all hours of day
  output <- simulate_arrival_rates(mk_rates(rep(5, 24)), s, e)
  # should be greater than 0 rows
  expect_gt(nrow(output), 0)
  # arrival times are greater than or equal to start time
  # arrival times are less than end time
  expect_true(all(output$arrival_time >= s & output$arrival_time < e))
  # arrival times should be sorted
  expect_false(is.unsorted(output$arrival_time))  
  # stations are valid
  expect_true(all(output$origin == "A" & output$destination == "B"))
})

test_that("acceptance probabilities: hours with rate 0 get no requests", {
  # Only hour 8 has a positive rate
  # every other hour has acceptance probability 0 / 10 = 0
  # give hour 8 a rate of 10
  output <- simulate_arrival_rates(mk_rates(c(rep(0, 8), 
                                              10, 
                                              rep(0, 15))), s, e)
  expect_gt(nrow(output), 0)
  # all simulated arrivals should occur in hour 8
  # hours with rate 0 have probability 0 / 10 (that hour's rate divided by max rate)
  expect_true(all(hour(output$arrival_time) == 8))
})

test_that("average count over repeated simulations matches expected count", {
  # Constant rate 2 per hour for 24 hours -> expected 2 * 24 = 48 requests/day.
  # With 100 days the standard error of the mean is sqrt(48/100) ~ 0.7,
  # so a tolerance of 3 is about 4 standard errors
  # this is because the average of 100 days should be close to 48
  # variance = the mean (48), SE equals sqrt(48/100) --> 0.69
  counts <- replicate(100, nrow(
    simulate_arrival_rates(mk_rates(rep(2, 24)), s, e)))
  expect_lt(abs(mean(counts) - 48), 3)
})


# Placement evaluation: Trace a few requests by hand, including an empty origin 
# and a same-station trip. Check that inventories stay nonnegative, 
# bikes are conserved, and served plus unserved equals total requests.
test_that("demand placement matches hand calculation", {
  # Daily totals: A = 4 + 2 = 6, B = 3, C = 1 (sum 10)
  # Shares 0.6, 0.3, 0.1 -> with 10 bikes -->  6, 3, 1
  place_rates <- data.frame(origin = c("A", "A", "B", "C"),
                            destination = c("B", "C", "A", "A"),
                            hour = c(1, 2, 3, 4),
                            rate = c(4, 2, 3, 1))
  expect_equal(make_placements(place_rates, 10, weighted = TRUE),
               c(A = 6, B = 3, C = 1))
  even <- make_placements(place_rates, 10, weighted = FALSE)
  # whole fleet should be used
  expect_equal(sum(even), 10)  
  expect_true(all(even %in% c(3, 4)))
})


test_that("hand trace: empty origin and same-station trip", {
  # Start:  A = 1, B = 0
  # 08:00  A -> B   A has 1 -> served     A = 0, B = 1
  # 08:10  A -> B   A has 0 -> UNSERVED   A = 0, B = 1   (empty origin)
  # 08:20  B -> B   B has 1 -> served     A = 0, B = 1   (same station)
  # 08:30  B -> A   B has 1 -> served     A = 1, B = 0
  placement <- c(A = 1, B = 0)
  t0 <- as.POSIXct("2022-02-16 08:00:00", tz = "UTC")
  requests <- data.frame(origin = c("A", "A", "B", "B"),
                         destination = c("B", "B", "B", "A"),
                         arrival_time = t0 + c(0, 10, 20, 30) * 60)
  ev <- evaluate_placement(placement, requests)
  expect_equal(ev$served, 3)
  expect_equal(ev$unserved, 1)
  expect_equal(ev$final_inventory, c(A = 1, B = 0))
  expect_equal(as.vector(ev$unserved_by_station), c(1, 0))
  
  # General rules
  expect_equal(ev$served + ev$unserved, ev$total)          # every request counted
  expect_equal(sum(ev$final_inventory), sum(placement))    # bikes conserved
  expect_true(all(ev$final_inventory >= 0))                # never negative
})
