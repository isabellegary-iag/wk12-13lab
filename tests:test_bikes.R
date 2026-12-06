library(testthat)
source("bike_functions.R")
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
  hour8 <- output[output$hour == 8,]
  expect_equal(hour8$observed_rate, 0.5)
  expect_equal(hour8$availability, 0.5)
  expect_equal(hour8$rate, 1)
})

test_that("zero availability gives NA rate", {
  out <- estimate_arrival_rates(rate_test_df, "2022-02-01", "2022-02-03")
  h3 <- out[out$hour == 3, ]
  expect_equal(h3$observed_rate, 0)
  expect_equal(h3$availability, 0)
  expect_true(is.na(h3$rate))
})

test_that("day with no trips give 0 rate", {
  output <- estimate_arrival_rates(rate_test_df, "2022-02-01", "2022-02-03")
}
}

# Arrival simulation: Check that zero rates produce no requests and that 
# simulated times, stations, and acceptance probabilities are valid. 
# Compare average counts over repeated simulations with the expected counts.

# Placement evaluation: Trace a few requests by hand, including an empty origin 
# and a same-station trip. Check that inventories stay nonnegative, 
# bikes are conserved, and served plus unserved equals total requests.