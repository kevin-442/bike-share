# Bike-share placement simulation

Estimates hourly demand for each origin-destination pair from past trips,
simulates daily requests with independent non-homogeneous Poisson processes,
and compares an equal placement of the fleet with a demand-based placement.
Both placements are run on the same simulated requests each day, and the
measure is the mean number of requests served per day.

## Files

- `bike_functions.R`: all functions (rate estimation, request simulation,
  serving requests, placement comparison)
- `tests/test_bikes.R`: tests with small hand-checked examples
- `run_analysis.R`: main analysis script; fleet size, number of simulated
  days, and seed are set at the top
- `results/`: generated tables and figures

## Required packages

```r
install.packages(c("tidyverse", "lubridate", "testthat"))
```

## Data

The raw trip data is not in this repository (the `data/` folder is listed in
`.gitignore`). Put the CSV at `data/sample_bike.csv`. The first column is a
row index, followed by `start_station`, `end_station`, `start_time`, and
`end_time`. Station `R` marks rebalancing trips.
```

## Assumptions

- A bike arrives at its destination immediately after a request is served.
- Hourly rates repeat every day.
- A request at a station with no bikes is lost.
- Rates that cannot be estimated (no bike available in that hour) are filled
  with the mean of the same pair's other hours, or 0 if every hour is missing.