# run_analysis.R
# analysis for the Week 12-13 bike-share placement project
# Estimates demand ONCE from the real trip data, builds two placements
# (even vs. demand-based), simulates many days of requests, evaluates both
# placements on the SAME requests each day, and saves tables/figures to results/.


library(tidyverse)
library(lubridate)
source("bike_functions.R")

# Settings
seed         <- 1560
fleet_size   <- 50     
n_days       <- 100
window_start <- "2022-02-16 00:00:00"  
window_end   <- "2022-02-22 00:00:00"   
data_path    <- "Week12-13 data/sample_bike.csv" 
results_dir  <- "results"
set.seed(seed)

# Import and clean data
trips <- clean_bike_data(read.csv(data_path))

# Estimate arrival rates
rates_raw <- estimate_arrival_rates(trips, window_start, window_end)
rates <- remove_NA_rates(rates_raw)

# Build the  placements
placements <- list(
  even   = make_placements(rates, fleet_size, weighted = FALSE),
  demand = make_placements(rates, fleet_size, weighted = TRUE)
)
# Gathers every station name that appears as an origin or destination
# removes duplicates, sorts them, n = number of stations
# Decide each station's share
# weighted = FALSE --> every station gets an equal share
# weighted = TRUE --> busier stations get a bigger share
# each station adds up all the rates of trips leaving it
# a station that is not an origin gets 0
# each total is divided by grand total 
# hand out whole bikes (multiply by fleet size, round down)
# leftover bikes given out with probability based on weights
# returns vector with stations + bike assigned to those stations

placement_tbl <- tibble(station = names(placements$even),
                        even    = as.numeric(placements$even),
                        demand  = as.numeric(placements$demand))
write_csv(placement_tbl, file.path(results_dir, "placements.csv"))

# use with one day
day0 <- as.POSIXct(window_start, tz = "UTC")   # rates repeat daily, so choose any day
# 86400 = seconds in a day (day 0 --> 24 hours later)
time_one_day <- system.time(
  req_check <- simulate_arrival_rates(rates, day0, day0 + 86400)
)

# run through the test day with both even and weighted placements
for (nm in names(placements)) {
  ev <- evaluate_placement(placements[[nm]], req_check)
  stopifnot(ev$served + ev$unserved == ev$total,     # every request counted
            sum(ev$final_inventory) == fleet_size,    # bikes conserved
            all(ev$final_inventory >= 0))             # no negative inventory
}

# create two empty tables for simulation of many days
results <- data.frame()   # one row per day per placement
station_results <- data.frame()   # one row per day per placement per station

# for each day 1-100, make a new random set of requests
# each day reuses day 0, but random requests are different
# run every strategy on the same set of requests
for (d in seq_len(n_days)) {
  req <- simulate_arrival_rates(rates, day0, day0 + 86400)   # new random day
  for (nm in names(placements)) {
    ev <- evaluate_placement(placements[[nm]], req)
    results <- rbind(results,
                     data.frame(day = d, placement = nm,
                                served = ev$served, 
                                unserved = ev$unserved,
                                total = ev$total))
    station_results <- rbind(station_results,
                             data.frame(day = d, 
                                        placement = nm,
                                        station  = names(ev$unserved_by_station),
                                        unserved = as.numeric(ev$unserved_by_station)))
  }
}

write_csv(results, file.path(results_dir, "daily_results.csv"))


# summary of results
summary_tbl <- results %>%
  # add a column for fraction of requests served each day
  # use 1 as denom for when a day had 0 requests
  mutate(pct_served = served / pmax(total, 1)) %>%
  # group by strategy
  group_by(placement) %>%
  # calculate statistics
  # CI = mean +- t value x standard error
  # qt - looks up value from t distribution
  # 95% interval leaves 5% outside of it, 2.5% on each side (so 1 - 0.025)
  # days - 1 is the degrees of freedom
  summarise(days            = n(),
            mean_requests   = mean(total),
            mean_served     = mean(served),
            sd_served       = sd(served),
            ci_low          = mean_served - qt(0.975, days - 1) * sd_served / sqrt(days),
            ci_high         = mean_served + qt(0.975, days - 1) * sd_served / sqrt(days),
            mean_unserved   = mean(unserved),
            mean_pct_served = mean(pct_served),
            .groups = "drop")

write_csv(summary_tbl, file.path(results_dir, "placement_summary.csv"))
print(summary_tbl)

# reshape data so each day is one row with two columns (demand, even)
# add a difference colun (how many more people the demand strat served than even strat)
wide <- results %>%
  select(day, placement, served) %>%
  pivot_wider(names_from = placement, values_from = served) %>%
  mutate(diff = demand - even)

# run a pair t test on the demand vs even strategy
# paired - both strats have the same requests on each day
paired <- t.test(wide$demand, wide$even, paired = TRUE)

# get numbers out of the test
paired_tbl <- tibble(mean_diff_served = unname(paired$estimate),   # demand - even
                     ci_low  = paired$conf.int[1],
                     ci_high = paired$conf.int[2],
                     t_stat  = unname(paired$statistic),
                     df      = unname(paired$parameter),
                     p_value = paired$p.value,
                     days_demand_better = sum(wide$diff > 0),
                     days_tied          = sum(wide$diff == 0),
                     days_even_better   = sum(wide$diff < 0))

write_csv(paired_tbl, file.path(results_dir, "paired_test.csv"))
print(paired_tbl)

# Figures
# make a boxplot
p_served <- ggplot(results, aes(x = placement, y = served)) +
  geom_boxplot() +
  labs(title = "Requests served per simulated day",
       x = "Placement", y = "Requests served")
ggsave(file.path(results_dir, "served_by_placement.png"), p_served,
       width = 6, height = 4)

# make a histogram
p_diff <- ggplot(wide, aes(x = diff)) +
  geom_histogram(bins = 30) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Daily difference in requests served (demand - even)",
       x = "Difference in requests served", y = "Number of days")
ggsave(file.path(results_dir, "paired_difference.png"), p_diff,
       width = 6, height = 4)