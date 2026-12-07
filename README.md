# Week 12-13 Lab

## Goal

The goal of this lab is to decide how many bikes to place at each station of a bike-share network at the start of the day, given past-bike share data. First, past trip data is used to estimate hourly request rates for every origin-destination pair. This model comes from Week 11 Lab, using independent NHPPs for origin--destination pairs, with hourly rates that repeat each day. This process uses a time-varying arrival rate, and will model requests for each origin-destination pair. After estimating these hourly rates from observed trips and bike availability, we will build two placements of the same fleet: an even split and a demand-based split (proportional to each station's expected daily departures). Then, we will simulate many days of requests (e.g. 100 days) and serve them from each placement, using the same requests for both placements on each day. Finally, the placements will be compared by comparing the mean number of requests served per day.

## Files/Setup

The required packages for this lab is library(tidyverse), library(testthat), and library(lubridate). Seed is set to 1560 for all file settings. Data is stored in "Week12-13 data/sample_bike.csv". The data/ folder is listed in .gitignore.

Files include:

- bike_functions.R - all functions

- run_analysis.R - main analysis, writes tables and figures to results/

- tests/test_bikes.R - tests with examples

- results/ - output tables and figures

## To Run

To run the tests,

source("tests/test_bikes.R")

To run the analysis,

source("run_analysis.R")
