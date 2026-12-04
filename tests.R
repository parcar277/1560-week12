source("bike_functions.R")
library(testthat)
library(tidyverse)

## RATE ESTIMATION TEST IDEAS
#calculate one rate by hand adjusted for bike avalibility 
# MAISIE WROTE THIS ALREADY??

## ARRIVAL SIMULATION TEST IDEAS 
#test to ensure all rates produce requests -- unsure what this means? 
## -- means that the repeated simulations tests should produce requests for all station pairs without missing any
## THIS TEST DOES NOT WORK, WILL FIX
test_that("all rates generate requests", {
  
  rates <- tibble(origin = c("a", "b", "a"),
                  destination = c("c", "b", "c"),
                  hour = c(9, 10, 11),
                  rate = c(100, 100, 100))
  
  set.seed(67)
  
  result <- simulate_arrivals(rates, "2026-12-02 00:00:00", "2026-12-03 00:00:00")
  
  expect_true(all(c("A","B") %in% result$origin))
  expect_true(all(c("B","C") %in% result$destination))
  
})

#repeat simulation average over same day to ensure they are as expected 
## adjusted audrey's code
## WORKS
test_that("repeated simulation avg are as we expect", {
  ## creates fake tibble for example a-b pair for all hours in a day
  rates <- tibble(origin = "a",
                  destination = "b",
                  hour = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23),
                  rate = 10)
  
  set.seed(67)
  
  ## repeats simulate function and puts rates in a vector
  simulations <- replicate(100, {nrow(simulate_arrivals(rates, "2026-12-02 00:00:00", "2026-12-03 00:00:00"))})
  
  ## checks that mean rate of the replicated simulation rates is equal to the given rate
  expect_equal(mean(simulations), 10, tolerance = 1)
})

## PLACEMENT EVALUATION TEST IDEAS 
#test that iterating inventory in the estimate_percentage function doesn't go below zero 


#Test unserved and served equals total requests for each run of estimate_percentage function 
