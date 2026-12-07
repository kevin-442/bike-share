library(tidyverse)
library(lubridate)

#' Estimate hourly request rates from bike-share trip data
#'
#' Rates are adjusted for bike availability, since a trip can only be
#' observed while the origin station has at least one bike.
#'
#' @param data Tibble with start_station, end_station, start_time, end_time.
#'   Station "R" marks a rebalancing trip.
#' @param window_start,window_end Observation window (UTC date-time strings),
#'   a positive whole number of days.
#' @return Tibble with origin, destination, hour (0-23), observed_rate,
#'   availability, and rate (requests per hour). rate is NA when the origin
#'   was never available in that hour.
estimate_arrival_rates <- function(data, window_start, window_end) {
  
  # check required columns
  required_columns <- c("start_station", "end_station",
                        "start_time", "end_time")
  
  if (!all(required_columns %in% names(data))) {
    stop("data must contain: ", paste(required_columns, collapse = ", "))
  }
  
  # check observation window
  window_start_time <- as_datetime(window_start, tz = "UTC")
  window_end_time <- as_datetime(window_end, tz = "UTC")
  
  num_days <- as.numeric(difftime(window_end_time, window_start_time,
                                  units = "days"))
  
  if (is.na(num_days) || num_days <= 0 || num_days != round(num_days)) {
    stop("window must be a positive whole number of days")
  }
  
  # prepare trip data
  trips <- data %>%
    mutate(
      start_time = ymd_hms(start_time, tz = "UTC"),
      end_time = ymd_hms(end_time, tz = "UTC"),
      row_id = row_number(),
      event_type = if_else(start_station == "R" | end_station == "R",
                           "R", "C")
    )
  
  if (anyNA(trips$start_time) || anyNA(trips$end_time)) {
    stop("start_time and end_time must be parseable date-times")
  }
  
  # create station arrival and departure events
  station_events <- trips %>%
    pivot_longer(
      cols = c(start_station, end_station, start_time, end_time),
      names_to = c("event", ".value"),
      names_pattern = "(start|end)_(station|time)"
    ) %>%
    filter(station != "R") %>%
    mutate(
      bike_change = if_else(event == "start", -1, 1),
      event_priority = case_when(
        event_type == "R" & bike_change == 1 ~ 1,
        event_type == "C" & bike_change == -1 ~ 2,
        event_type == "C" & bike_change == 1 ~ 3,
        event_type == "R" & bike_change == -1 ~ 4
      )
    ) %>%
    arrange(station, time, event_priority, row_id) %>%
    group_by(station) %>%
    mutate(bikes_available = cumsum(bike_change)) %>%
    ungroup()
  
  hourly_times <- head(seq(window_start_time, window_end_time,
                           by = "hour"), -1)
  
  hour_start_seconds <- as.numeric(hourly_times)
  
  # calculate station availability
  availability_data <- station_events %>%
    group_by(station) %>%
    group_modify(function(station_data, station_info) {
      
      event_start <- pmax(as.numeric(station_data$time),
                          as.numeric(window_start_time))
      
      event_end <- pmin(c(as.numeric(station_data$time)[-1], Inf),
                        as.numeric(window_end_time))
      
      bike_available <- station_data$bikes_available >= 1
      
      available_seconds <- sapply(hour_start_seconds, function(hour_start) {
        sum(pmax(0,
                 pmin(event_end[bike_available], hour_start + 3600) -
                   pmax(event_start[bike_available], hour_start)))
      })
      
      tibble(hour = hour(hourly_times),
             available_seconds = available_seconds)
      
    }) %>%
    group_by(station, hour) %>%
    summarise(available_seconds = sum(available_seconds),
              .groups = "drop")
  
  # count observed trips by origin, destination, and hour
  observed_trips <- trips %>%
    filter(event_type == "C",
           start_time >= window_start_time,
           start_time < window_end_time) %>%
    count(origin = start_station,
          destination = end_station,
          hour = hour(start_time),
          name = "num_trips")
  
  # calculate observed rates, availability, and arrival rates
  rates <- observed_trips %>%
    distinct(origin, destination) %>%
    crossing(hour = 0:23) %>%
    left_join(observed_trips,
              by = c("origin", "destination", "hour")) %>%
    left_join(availability_data,
              by = c("origin" = "station", "hour")) %>%
    mutate(
      observed_rate = coalesce(num_trips, 0L) / num_days,
      availability = coalesce(available_seconds, 0) / (num_days * 3600),
      rate = if_else(availability > 0,
                     observed_rate / availability, NA_real_)
    ) %>%
    select(origin, destination, hour, observed_rate, availability, rate)
  
  return(rates)
}


#' Simulate customer requests from independent NHPPs
#'
#' @param rates Table with origin, destination, hour (0-23), and rate
#'   (requests per hour), as returned by estimate_arrival_rates().
#'   NA rates are treated as 0.
#' @param start_time,end_time Interval [start_time, end_time) as date-time
#'   strings (UTC).
#' @return Tibble with origin, destination, and arrival_time, sorted by
#'   arrival_time. Has zero rows if there are no arrivals.
#' @details Stops if end_time is not after start_time or if any rate is
#'   negative.
simulate_arrivals <- function(rates, start_time, end_time) {
  
  # check observation window and rates
  window_start <- as_datetime(start_time, tz = "UTC")
  window_end <- as_datetime(end_time, tz = "UTC")
  
  if (is.na(window_start) || is.na(window_end) ||
      window_start >= window_end) {
    stop("end_time must be after start_time")
  }
  
  if (any(rates$rate < 0, na.rm = TRUE)) {
    stop("rates must be nonnegative")
  }
  
  window_hours <- as.numeric(difftime(window_end, window_start,
                                      units = "hours"))
  
  # create empty results table
  empty_results <- tibble(
    origin = character(),
    destination = character(),
    arrival_time = .POSIXct(numeric(0), tz = "UTC")
  )
  
  # separate data by origin-destination pair
  trip_pairs <- rates %>%
    mutate(rate = replace_na(rate, 0)) %>%
    group_by(origin, destination) %>%
    group_split()
  
  # simulate arrivals for each pair
  simulated_trips <- lapply(trip_pairs, function(pair_data) {
    
    hourly_rates <- numeric(24)
    hourly_rates[pair_data$hour + 1] <- pair_data$rate
    
    max_rate <- max(hourly_rates)
    
    if (max_rate == 0) return(NULL)
    
    # generate candidate arrival times at the max rate
    candidate_times <- numeric(0)
    last_time <- 0
    
    repeat {
      times <- last_time +
        cumsum(rexp(ceiling(max_rate * window_hours) + 10,
                    rate = max_rate))
      
      candidate_times <- c(candidate_times, times[times < window_hours])
      
      if (any(times >= window_hours)) break
      
      last_time <- max(times)
    }
    
    # thinning: keep candidates according to the hourly arrival rates
    candidate_arrivals <- window_start + candidate_times * 3600
    
    accepted <- runif(length(candidate_arrivals)) <
      hourly_rates[hour(candidate_arrivals) + 1] / max_rate
    
    tibble(
      origin = pair_data$origin[1],
      destination = pair_data$destination[1],
      arrival_time = candidate_arrivals[accepted]
    )
  })
  
  # combine and sort simulated arrivals
  bind_rows(c(list(empty_results), simulated_trips)) %>%
    arrange(arrival_time)
}


#' Serve one day of requests from a starting placement
#'
#' A request is served if its origin has a bike, and the bike moves to the
#' destination immediately. A same-station trip is served but changes
#' nothing. If the origin is empty the request is unserved.
#'
#' @param bikes Named numeric vector of starting bikes at each station.
#' @param requests Tibble with origin and destination, in time order.
#' @return List with served, unserved, and final (bikes at each station
#'   at the end of the day).
serve_requests <- function(bikes, requests) {
  
  served <- 0
  
  for (i in seq_len(nrow(requests))) {
    from <- requests$origin[i]
    to <- requests$destination[i]
    
    if (bikes[[from]] < 1) next
    
    served <- served + 1
    
    if (from != to) {
      bikes[[from]] <- bikes[[from]] - 1
      bikes[[to]] <- bikes[[to]] + 1
    }
  }
  
  list(served = served,
       unserved = nrow(requests) - served,
       final = bikes)
}


#' Compare an equal and a demand-based bike placement
#'
#' Rates are estimated from trip_data, NA rates are filled with the mean of
#' the same pair's other hours (0 if all are NA), and both placements are run
#' on the same simulated requests each day.
#'
#' @param trip_data Trip data as in estimate_arrival_rates().
#' @param fleet_size Total number of bikes.
#' @param n_days Number of simulated days.
#' @param window_start,window_end Window used to estimate rates.
#' @return Data frame with one row per day and placement: day, placement,
#'   total_requests, served, unhappy_customers.
simulate_requests <- function(trip_data, fleet_size, n_days = 100,
                              window_start = "2022-02-16",
                              window_end = "2022-02-22") {
  
  use_rates <- estimate_arrival_rates(trip_data, window_start, window_end)
  
  # fill NA rates with the mean of the other hours for the same pair
  start_end_pair <- paste(use_rates$origin, use_rates$destination)
  
  for (p in unique(start_end_pair)) {
    rows <- which(start_end_pair == p)
    
    average_rate <- mean(use_rates$rate[rows], na.rm = TRUE)
    if (is.na(average_rate)) { average_rate <- 0 }
    
    missing <- rows[is.na(use_rates$rate[rows])]
    use_rates$rate[missing] <- average_rate
  }
  
  # equal placement and demand-based placement
  stations <- unique(c(use_rates$origin, use_rates$destination))
  num_station <- length(stations)
  
  even <- rep(fleet_size %/% num_station, num_station) +
    as.numeric(seq_len(num_station) <= fleet_size %% num_station)
  names(even) <- stations
  
  # expected departures per day from each station
  weight <- sapply(stations, function(s) sum(use_rates$rate[use_rates$origin == s]))
  
  if (sum(weight) == 0) {
    demand <- even
  } else {
    ideal <- fleet_size * weight / sum(weight)
    demand <- floor(ideal)
    left <- fleet_size - sum(demand)
    if (left > 0) {
      top <- order(ideal - demand, decreasing = TRUE)[seq_len(left)]
      demand[top] <- demand[top] + 1
    }
  }
  
  placements <- list(equal = even, optimal = demand)
  
  # both placements see the same requests each day
  results <- data.frame()
  
  for (day in 1:n_days) {
    
    sim <- simulate_arrivals(use_rates, "2022-02-15", "2022-02-16")
    
    for (placement_type in names(placements)) {
      
      out <- serve_requests(placements[[placement_type]], sim)
      
      results <- rbind(
        results,
        data.frame(day = day,
                   placement = placement_type,
                   total_requests = nrow(sim),
                   served = out$served,
                   unhappy_customers = out$unserved))
    }
  }
  
  return(results)
}