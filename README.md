# Week 12-13 Lab

The goal of this lab is to decide how many bikes to place at each station of a bike-share network at the start of the day. Past trip data is used to estimate user demand, and then requests are simulated to compare different placements of the same fleet. The optimal placement will be evaluated by determining the number of requests served.

The model will be used from Lab 11: independent NHPPs for origin--destination pairs, with hourly rates that repeat each day. This process uses a time-varying arrival rate, and will model requests for each origin-destination pair. After estimating these hourly rates from observed trips and bike availability, then we will use the estimated rates to simulate user arrivals.

From the estimated hourly rates, placements will be generated. Specifically, an even allocation vs placement based on estimated demand will be compared for one fixed fleet size. The mean number of unserved vs served customer requests per day will be compared to determine the optimal placement.

The required packages for this lab is library(tidyverse), library(testthat), and library(lubridate). Seed is set to 1560 for all file settings. Data is stored in "../Data/sample_bike.csv".

**GIVE AN EXAMPLE:**

**EXPLAIN HOW TO RUN TESTS:**
