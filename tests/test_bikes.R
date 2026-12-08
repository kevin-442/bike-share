library(testthat)
source("bike_functions.R")

tiny <- tibble(
  start_station = c("R", "A", "R"),
  end_station = c("A", "B", "A"),
  start_time = c(
    "2022-02-15 08:00:00",
    "2022-02-16 10:00:00",
    "2022-02-17 09:30:00"
  ),
  end_time = c(
    "2022-02-15 08:00:00",
    "2022-02-16 10:05:00",
    "2022-02-17 09:30:00"
  )
)

test_that("estimate_arrival_rates matches hand calculation", {
  
  out <- estimate_arrival_rates(tiny, "2022-02-16", "2022-02-18")
  
  # hour 10: available 1 of 2 days
  r10 <- filter(out, origin == "A", destination == "B", hour == 10)
  expect_equal(r10$observed_rate, 0.5)
  expect_equal(r10$availability, 0.5)
  expect_equal(r10$rate, 1)
  
  # hour 9: available 1.5 of 2 hours
  r9 <- filter(out, origin == "A", destination == "B", hour == 9)
  expect_equal(r9$availability, 0.75)
  expect_equal(r9$rate, 0)
  
  expect_equal(nrow(filter(out, origin == "A", destination == "B")), 24)
  
  # never available at hour 10
  out2 <- estimate_arrival_rates(tiny[1:2, ], "2022-02-16", "2022-02-18")
  expect_true(is.na(filter(out2, hour == 10)$rate))
  
  # input checks
  expect_error(estimate_arrival_rates(tiny[, 1:3], "2022-02-16", "2022-02-18"))
  expect_error(estimate_arrival_rates(tiny, "2022-02-18", "2022-02-16"))
  expect_error(estimate_arrival_rates(tiny, "2022-02-16", "2022-02-17 12:00:00"))
})

test_that("simulate_arrivals boundaries", {
  
  # all rates NA -> empty table with the right columns
  none <- simulate_arrivals(
    tibble(origin = "A", destination = "B", hour = 0:23, rate = NA_real_),
    "2022-02-22", "2022-02-23"
  )
  
  expect_equal(nrow(none), 0)
  expect_named(none, c("origin", "destination", "arrival_time"))
  
  # only hour 8 has demand -> all arrivals are in hour 8 
  r <- tibble(origin = "A", destination = "B", hour = 0:23,
              rate = c(rep(0, 8), 20, rep(0, 15)))
  
  s <- simulate_arrivals(r, "2022-02-22", "2022-02-25")
  
  expect_true(all(hour(s$arrival_time) == 8))
  expect_true(all(s$arrival_time >= as_datetime("2022-02-22") &
                    s$arrival_time < as_datetime("2022-02-25")))
  expect_false(is.unsorted(s$arrival_time))
  
  # invalid window and negative rates
  expect_error(simulate_arrivals(r, "2022-02-23", "2022-02-22"))
  expect_error(simulate_arrivals(mutate(r, rate = -1), "2022-02-22", "2022-02-23"))
})

test_that("simulate_arrivals counts match expected counts", {
  
  set.seed(1560)
  
  # constant rate 5 for 24 hours -> mean 120 arrivals per day
  c5 <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 5)
  counts <- replicate(200, nrow(simulate_arrivals(c5, "2022-02-22", "2022-02-23")))
  expect_equal(mean(counts), 120, tolerance = 0.03)
  
  # varying rates: hour 8 rate 20, hour 9 rate 10 -> means 20 and 10
  v <- tibble(origin = "A", destination = "B", hour = 0:23,
              rate = c(rep(0, 8), 20, 10, rep(0, 14)))
  h <- replicate(200, {
    s <- simulate_arrivals(v, "2022-02-22", "2022-02-23")
    c(sum(hour(s$arrival_time) == 8), sum(hour(s$arrival_time) == 9))
  })
  expect_equal(rowMeans(h), c(20, 10), tolerance = 0.1)
})

test_that("serve_requests matches a hand trace", {
  
  # Start: A = 1, B = 0
  # 1. A->B served (A = 0, B = 1)
  # 2. A->B unserved (A is empty)
  # 3. B->B served, same station so nothing changes
  # 4. B->A served (B = 0, A = 1)
  # 5. B->A unserved (B is empty)
  requests <- tibble(origin = c("A", "A", "B", "B", "B"),
                     destination = c("B", "B", "B", "A", "A"))
  
  out <- serve_requests(c(A = 1, B = 0), requests)
  
  expect_equal(out$served, 3)
  expect_equal(out$unserved, 2)
  expect_equal(out$final, c(A = 1, B = 0))
})

test_that("serve_requests conserves bikes + stays nonnegative", {
  
  set.seed(99)
  r <- bind_rows(
    tibble(origin = "A", destination = "B", hour = 0:23, rate = 4),
    tibble(origin = "B", destination = "C", hour = 0:23, rate = 3),
    tibble(origin = "C", destination = "C", hour = 0:23, rate = 1),
    tibble(origin = "C", destination = "A", hour = 0:23, rate = 2)
  )
  start <- c(A = 2, B = 1, C = 0)
  
  for (i in 1:20) {
    req <- simulate_arrivals(r, "2022-02-15", "2022-02-16")
    out <- serve_requests(start, req)
    
    expect_equal(out$served + out$unserved, nrow(req))
    expect_equal(sum(out$final), sum(start))
    expect_true(all(out$final >= 0))
  }
})