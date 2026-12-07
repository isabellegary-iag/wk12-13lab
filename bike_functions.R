# Functions for week 12 -13 lab to estimate arrival rates, simulate bike arrivals,
# make placements, and evaluate placements

# Load libraries
library(tidyverse)
library(lubridate)

#' Clean raw bike trip data
#'
#' @description Converts station IDs to character and times to POSIXct (UTC)
#'   so all functions use the same station labels and time format.
#' @param bike_df data frame read from sample_bike.csv
#' @return the same data frame with start_station/end_station as character
#'   and start_time/end_time as POSIXct
clean_bike_data <- function(bike_df) {
  bike_df %>%
    mutate(start_station = as.character(start_station),
           end_station   = as.character(end_station),
           start_time    = as.POSIXct(start_time, tz = "UTC"),
           end_time      = as.POSIXct(end_time,   tz = "UTC"))
}

#' Build a time-ordered table of inventory events
#'
#' @description Splits each trip into a departure (-1 bike at start station)
#'   and an arrival (+1 bike at end station). Drops  "R" side of
#'   rebalancing trips. Ties in time are ordered: rebalancing add, customer
#'   departure, customer arrival, rebalancing removal; then by original row X.
#' @param data cleaned trip data with X, start_station, end_station,
#'   start_time, end_time
#' @return data frame with columns station, time, inventory_change, event_type
build_events <- function(data) {
  data %>%
    mutate(event_type = if_else(start_station == "R" | end_station == "R", "R", "C")) %>%
    pivot_longer(cols = c(start_station, end_station, start_time, end_time),
                 names_to = c("time_point", ".value"),
                 names_pattern = "(start|end)_(station|time)") %>%
    filter(station != "R") %>%
    mutate(inventory_change = if_else(time_point == "end", 1, -1),
           priority = case_when(
             event_type == "R" & time_point == "end"   ~ 1,
             event_type == "C" & time_point == "start" ~ 2,
             event_type == "C" & time_point == "end"   ~ 3,
             event_type == "R" & time_point == "start" ~ 4)) %>%
    arrange(time, priority, X) %>%
    select(station, time, inventory_change, event_type) %>%
    as.data.frame()
}

#' Track bike inventory at each station over time
#'
#' @param event_df output of build_events()
#' @return event_df with an added column inventory (running total of bikes
#'   at that station after each event; stations start at 0)
inventory_tracker <- function(event_df) {
  event_df %>%
    group_by(station) %>%
    mutate(inventory = cumsum(inventory_change)) %>%
    ungroup() %>%
    as.data.frame()
}

#' Estimating bike arrivals
#'
#' @description Estimates the rate of user requests (requests per hour) to travel from each origin station to each destination station, for each hour of the day, by dividing observed departures by bike availability.
#' @param data A data frame of trips with columns start_station, end_station, start_time, end_time (POSIXct), X (row id), and customer_type
#' @param window_start Character or POSIXct. Start of the observation window (included).
#' @param window_end Character or POSIXct. End of the observation window (excluded). 
#' @return a dataframe, with columns origin, destination, hour (0-23),
#' observed_rate, availability, and rate. Returns NA for rate when availability is zero. 
#' @details Input checks: stops if required columns are missing, if a station or time is NA, or if end time is less than start time
estimate_arrival_rates <- function(data, window_start, window_end) {
  # input checks
  required <- c("X", "start_station", "end_station","start_time", "end_time", "customer_type")
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop("Missing columns: ", paste(missing_cols, collapse = ", "))}
  if (anyNA(data[c("start_station", "end_station", "start_time", "end_time")])) {
    stop("start/end stations and times must not contain NA")
  }
  if (any(data$end_time < data$start_time)) {
    stop("Found trips with end_time before start_time")
  }
  
  # Make inputs into correct format
  window_start <- as.POSIXct(window_start, tz = "UTC")
  window_end   <- as.POSIXct(window_end,   tz = "UTC")
  # Find observation period length in days
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  
  ## make the required tables
  event_data <- build_events(data)
  inventory_data <- inventory_tracker(event_data)
  
  ## xhat
  xhat_data <- data %>%
    # From the original dataframe, keep only customer departures inside time window
    filter(customer_type != "None",
           start_time >= window_start, 
           start_time < window_end) %>%
    # Make a column that has hour of the day
    mutate(hour = hour(start_time)) %>%
    # Group by origin, desination, and hour of the day
    group_by(start_station, end_station, hour) %>%
    # Calculate the number of departures for each origin-desination-hour pair
    summarise(num_departures = n(), .groups = "drop") %>%
    rename(origin = start_station, destination = end_station) %>%
    # Each pair should have all 24 hours, if no departures occurred = 0
    # nesting ensures only origin-desination pairs that exist are kept
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(num_departures = 0)) %>%
    # Calculate xhat (the number of observed departures divided by number of
    #complete observation days)
    mutate(xhat = num_departures / n_days)
  
  ## ahat
  # Create hour bins (3600 seconds by hour)
  # For example, hour 0 is from 00:00:00 to 01:00:00
  bins <- tibble(bin_start = 
                   seq(window_start, window_end - 3600, by = 3600)) %>%
    mutate(bin_end = bin_start + 3600,
           hour = hour(bin_start))
  
  available <- inventory_data %>%
    group_by(station) %>%
    # For each station, the interval start time is the time of that inventory event
    # The interval end goes until the next event of the window observation end
    mutate(int_start = time,
           int_end = lead(time, default = window_end)) %>%
    ungroup() %>%
    filter(inventory > 0) %>%
    # Trimming interval start/ends (to make sure they do not fall outside of 
    #observation window)
    mutate(int_start = pmax(int_start, window_start),
           int_end   = pmin(int_end, window_end)) %>%
    filter(int_end > int_start)
  
  alphahat_data <- available %>%
    # Each availability interval is matched to an hour bin
    # one interval can span several bins (hours), so many-to-many is used
    # and one bin (hour) can contain several intervals
    inner_join(bins, 
               join_by(int_start < bin_end, 
                       int_end > bin_start),
               relationship = "many-to-many") %>%
    # Calculate the seconds of overlap within each bin
    mutate(secs = 
             as.numeric(pmin(int_end, bin_end) - pmax(int_start, bin_start), 
                        units = "secs")) %>%
    group_by(station, hour) %>%
    # For each station / hour pair --> calculate availibility
    # Add up available seconds across all days for that hour
    # Then divide by total possible seconds
    summarise(availability = sum(secs) / (n_days * 3600), .groups = "drop")
  
  ## muhat = xhat / alphahat
  xhat_data %>%
    # Attach availbility to each origin-station-hour pair
    left_join(alphahat_data, by = c("origin" = "station", "hour")) %>%
    # turn missing availability into 0
    mutate(availability = coalesce(availability, 0),
           # rate is NA when availability is 0 (can't estimate)
           rate = if_else(availability > 0, xhat / availability, NA_real_)) %>%
    rename(observed_rate = xhat) %>%
    select(origin, destination, hour, observed_rate, availability, rate) %>%
    arrange(origin, destination, hour) %>%
    as.data.frame()
}

#' Remove rates that could not be estimated
#'
#' @description Drops rows where rate is NA (origin had zero bike availability).
#'   This treats those station-hours as zero demand, which likely underestimates
#'   demand at stations that often ran empty.
#' @param rates output of estimate_arrival_rates()
#' @return rates with no NA in the rate column
remove_NA_rates <- function(rates) {
  rates %>% filter(!is.na(rate))
}


#' Simulate customer requests during the interval
#' 
#' @description Simulates customer trip requests over the half-open interval over start_time to end_time. Candidate arrival times are determined from a homogenous Poisson process with the origin-destination pair maximum hourly rate M.
#' 
#' @param rates a data frame frome estimate_arrival_rates with columns origin, destination, hour, and rate
#' @param start_time Character or POSIXct. Start of the simulation (included)
#' @param end_time Character or POSIXct. End of the simulation (excluded)
#' @return a data frame with columns origin, destination, and arrival_time, sorted by arrival_time. Zero rows if there are no arrivals.
#' @details Stops if required columns are missing or if the times are NA or
#'   start_time > end_time. Pairs whose maximum rate is zero or NA are skipped.
#'   An hour with NA rate (no estimate) gets acceptance probability 0.
simulate_arrival_rates <- function(rates, 
                                   start_time, 
                                   end_time) {
  
  #input checks
  required <- c("origin", "destination", "hour", "rate")
  missing_cols <- setdiff(required, names(rates))
  if (length(missing_cols) > 0) {
    stop("Missing columns: ", paste(missing_cols, collapse = ", "))
  }
  
  if ((is.na(start_time)) |
      (is.na(end_time)) |
      (start_time > end_time)) {
    stop("start_time and end_time must be valid and start_time <= end_time")
  }
  
  # Create an empty arrival table
  empty_table <- data.frame(
    origin = character(0),
    destination = character(0),
    arrival_time = as.POSIXct(character(0), tz = "UTC"))
  
  # Convert start and end times to POSIXct
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  
  # Create origin-destination pairs and set M (the max rate of its 24 hourly rates)
  pairs_with_m <- rates %>%
    group_by(origin, destination) %>%
    summarize(M = max(rate, na.rm = TRUE), .groups = "drop") %>%
    # if M is zero, skip this pair (it has no arrivals)
    filter(is.finite(M), M > 0)
  
  # For each origin-destination pair
  for (i in seq_len(nrow(pairs_with_m))) {
    origin_i <- pairs_with_m$origin[i]
    destination_i <- pairs_with_m$destination[i]
    M <- pairs_with_m$M[i]
    
    # create an empty list of candidate times
    times <- c()
    
    # set candidate time to start time
    candidate_time <- start_time
    
    # repeat candidate arrival times
    repeat {
      # Draw waiting time from an exponential distribution
      waiting_time <- rexp(1, rate = M)
      
      # Advance candidate time (convert hours to seconds)
      candidate_time <- candidate_time + (waiting_time * 3600)
      
      # Stop if candidate time reaches end time
      if (candidate_time >= end_time) {
        break}
      
      # Store candidate time
      times <- c(times, as.numeric(candidate_time))}
    
    # For each candidate arrival time
    for (t in times) {
      # Convert candidate time back to POSIXct
      t <- as.POSIXct(t, tz = "UTC")
      
      # Find hour of candidate time
      hour_t <- lubridate::hour(t)
      
      # Look up hourly rate for this origin-destination pair
      hourly_rate <- rates %>%
        filter(
          origin == origin_i,
          destination == destination_i,
          hour == hour_t) %>%
        # pull will name the output
        pull(rate)
      
      # Calculate acceptance probability
      acceptance_probability <- hourly_rate / M
      
      # Draw uniform random number and accept/reject
      if ((length(acceptance_probability) == 1) &&
          (!is.na(acceptance_probability)) &&
          (runif(1) < acceptance_probability) ){
        
        # Add accepted arrival to table
        empty_table <- rbind(
          empty_table,
          data.frame(
            origin = origin_i,
            destination = destination_i,
            arrival_time = t))}}}
  
  # Sort arrivals by time
  empty_table <- empty_table %>%
    arrange(arrival_time)
  
  return(empty_table)
}

#' Allocate a fleet of bikes across stations
#'
#' @description Even: every station gets the same share. 
#' Demand-based: each station's share is proportional to its expected 
#' daily departures (sum of rate over all hours and destinations). 
#' Shares are rounded down; leftover bikes are assigned at random, 
#' weighted by the shares.
#' @param rates rate table with no NA (origin, destination, hour, rate)
#' @param fleet total number of bikes (positive whole number)
#' @param weighted FALSE = even split, TRUE = demand-based split
#' @return named numeric vector of bikes per station, summing to fleet.
#' Includes every station that appears as an origin or destination.
make_placements <- function(rates, fleet, weighted) {
  # list of stations (either origin or destination)
  stations <- sort(unique(c(rates$origin, rates$destination)))
  n <- length(stations)
  if (!weighted) {
    # every station gets the same share if weighted == FALSE
    weights <- rep(1 / n, n)
  } else {
    # for each origin station, add up all its rates
    totals <- tapply(rates$rate, rates$origin, sum)
    # put the summed rates in order
    totals <- totals[stations]
    totals[is.na(totals)] <- 0 # if a station has no origin, total is 0
    weights <- as.numeric(totals / sum(totals)) # make totals into shares
  }
  placement <- floor(fleet * weights) 
  # multiply each share by number of bikes available
  # round down (because need whole number of bikes)
  remainder <- fleet - sum(placement)
  # find bikes that were unused
  if (remainder > 0) {
    # pick one station at random for each leftover bike
    # busier stations more likely to get extra
    # replace = TRUE--> a station can be picked more than once (in the demand secnario)
    extra <- sample(seq_len(n), 
                    remainder, 
                    replace = weighted, 
                    prob = weights)
    placement <- placement + tabulate(extra, nbins = n)
    # add the extra bikes to the stations
  }
  names(placement) <- stations
  placement
}


#' Serve one day of requests starting from a placement
#'
#' @description Processes requests in time order. If the origin has a bike,
#'   the request is served (origin -1, destination +1);
#'   otherwise it is unserved. Same-station trips are served with no net change.
#' @param placement named vector from make_placements()
#' @param requests ONE day of requests from simulate_arrival_rates()
#'   (origin, destination, arrival_time)
#' @return list with served, unserved, total (counts), final_inventory
#'   (named vector), and unserved_by_station (counts of unserved requests
#'   by origin station)
evaluate_placement <- function(placement, requests) {
  #make sure every requested station is in the placement input
  stopifnot(all(c(requests$origin, 
                  requests$destination) %in% names(placement)))
  # put requests in time order (should already be the case)
  requests <- requests[order(requests$arrival_time), ]
  # inv keeps track of the placement throughout the day
  inv <- placement
  # served gives TRUE/FALSE for each request (if it was served)
  served <- logical(nrow(requests))
  for (i in seq_len(nrow(requests))) {
    # for each request, check if there is bike at the origin
    o <- requests$origin[i]
    d <- requests$destination[i]
    if (inv[o] > 0) {
      inv[o] <- inv[o] - 1
      inv[d] <- inv[d] + 1
      served[i] <- TRUE }
  }
  list(served   = sum(served),
       unserved = sum(!served),
       total    = nrow(requests),
       final_inventory = inv,
       unserved_by_station = table(factor(
         requests$origin[!served],
         levels = names(placement))))
}

# More information about evaluate placements:
# stopifnot(...) makes sure every station mentioned in the requests appears in the placement
# sorts requests by time, set up tracking (inv - a copy of placement that keeps a running count of the bikes at each station as the day goes on)
# served - list of TRUE/FALSE values per request, starts with all as FALSE
# go through requests one at a time (looks at their origin and destination)
# if there is at least one bike at origin --> bike leaves and request is TRUE
# if origin is empty --> nothing changes in inv and request stays FALSE
# returns a summary list of served, unserved, total (number of request),
# final_inventroy, unserved_by_station