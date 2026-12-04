source("bike_functions.R")
library(testthat)
library(tidyverse)
library(tibble)

## RATE ESTIMATION TEST 
#calculate one rate by hand adjusted for bike availability 
toy2 <- tibble(start_station = c("R", "A"),
               end_station = c("A", "B"),
               start_time = ymd_hms(c("2024-01-01 06:00:00", "2024-01-01 06:30:00")),
               end_time = ymd_hms(c("2024-01-01 06:00:00", "2024-01-01 06:45:00")))

## hand calculations:
## bike starts at station A (rebalancing), stays at A for 30 minutes,
## until taken from A -> B

## OBSERVED RATE = 1 departure per day = 1
## AVAIL = 30 min / 60 min = 0.5
## ADJ RATE = 1 / 0.5 = 2

test_that("adjusted arrival rate matches hand calculation", {
  result <- estimate_arrival_rates(toy2, "2024-01-01", "2024-01-02" )
  
  row <- result %>%
    filter(origin == "A", destination == "B", hour == 6)
  
  ## checks hand calculations
  expect_equal(row$observed_rate, 1)
  expect_equal(row$availability, 0.5)
  expect_equal(row$rate, 2)
})


## ARRIVAL SIMULATION TEST  
#test to ensure all rates produce requests 
## -- means that the repeated simulations tests should produce requests for all station pairs without missing any

test_that("all rates produce requests", {
  ## creates fake tibble for example station pairs for given hours and rates
  rates <- tibble(origin = c("a", "b", "a"),
                  destination = c("c", "b", "c"),
                  hour = c(9, 10, 11),
                  rate = c(100, 100, 100))
  
  set.seed(65)
  
  ## creates list of simulated arrivals
  result <- simulate_arrivals(rates, "2026-12-02 00:00:00", "2026-12-03 00:00:00")
  
  ## checks if all pair combinations appear in origin and destination columns
  expect_true(all(c("a","b") %in% result$origin))
  expect_true(all(c("b","c") %in% result$destination))
})

#repeat simulation average over same day to ensure they are as expected 
## WORKS
test_that("repeated simulation avg are as we expect", {
  ## creates fake tibble for example a-b pair for all hours in a day
  rates <- tibble(origin = "a",
                  destination = "b",
                  hour = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23),
                  rate = 10)
  
  set.seed(65)
  
  ## repeats simulate function and puts rates in a vector
  simulations <- replicate(100, {nrow(simulate_arrivals(rates, "2026-12-02 00:00:00", "2026-12-03 00:00:00"))})
  
  ## checks that mean rate of the replicated simulation rates is equal to the given rate
  expect_equal(mean(simulations), 240, tolerance = 1)
})

## PLACEMENT EVALUATION TEST  
#test that iterating inventory in the estimate_percentage function doesn't go below zero 
test_that("inventory in the estimate_percentage function doesn't go below zero", {
  
  ## creates fake tibble for example station pairs
  simulation <- tibble(origin = c("a", "a"),
                       destination = c("b", "c"), 
                       arrival_time = c("2022-02-16 03:23:12", 
                                        "2022-02-16 04:34:34"))
  
  stations <- c("a","b","c")
  starting_inventory <- rep(1, 3) 
  names(starting_inventory) <- stations 
  
  result <- estimate_percentage(simulation, starting_inventory)
  
  #checks final cumulative inventory to make sure a doesn't go below zero 
  expect_true(all(result$cum_inventory >= 0))
})

#Test unserved and served equals total requests for each run of estimate_percentage function 
test_that("served and unserved equals total requests for each run", {
  
  simulation <- tibble(origin = c("a", "b", "a", "c", "c"),
                       destination = c("c", "b", "c", "c", "a"), 
                       arrival_time = c("2022-02-16 03:23:12", 
                                        "2022-02-16 04:34:34",
                                        "2022-02-16 05:26:42",
                                        "2022-02-16 05:41:28",
                                        "2022-02-16 05:57:27"))
  
  inventory <- c(a = 1, b = 2, c = 1)
  
  result <- estimate_percentage(simulation, inventory)
  
  ## stores unserved and served request totals
  served <- sum(result$simulation$satisfied == 1)
  unserved <- sum(result$simulation$satisfied == 0)
  
  ## is the sum of unserved and served requests equal to the count of all estimated percentages?
  expect_equal(served+unserved, nrow(simulation))
})

## tests to see if percent of requests satisfied is non-negative and between [0, 1]
test_that("percent is non-negative and between zero and one", {
  
  simulation <- tibble(origin = c("a", "b", "a"),
                       destination = c("c", "b", "c"), 
                       arrival_time = c("2022-02-16 05:26:42",
                                        "2022-02-16 05:41:28",
                                        "2022-02-16 05:57:27"))
  
  inventory <- c(a = 1, b = 2, c = 1)
  
  result <- estimate_percentage(simulation, inventory)
  
  expect_true(result$percentage >= 0 & result$percentage <= 1)
  expect_true(sign(result$percentage) != -1)
})
