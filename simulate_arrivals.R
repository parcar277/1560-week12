# Function that simulates customer requests during the given time interval 

library(tidyverse)
library(testthat)
set.seed(1560)

##### ADD THIS TO TOP OF WEEK 12 CODE FILE
##### source("estimate_arrival_rates.R")
##### source("simulate_arrivals.R")

simulate_arrivals <- function(rates, start_time, end_time) {
  
  # 0. CHECK THE INPUT
  needed <- c("origin", "destination", "hour", "rate")
  if (!all(needed %in% names(rates))) {
    stop("`rates` must have columns: ", paste(needed, collapse = ", "))
  }
  if (any(rates$rate < 0, na.rm = TRUE)) stop("Rates cannot be negative.")
  if (!all(rates$hour %in% 0:23)) stop("`hour` must be between 0 and 23.")
  
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  total_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  if (is.na(total_hours) || total_hours < 0) {
    stop("end_time must be at or after start_time.")
  }
  
  # PREPARE EMPTY TABLE WITH THE RIGHT STRUCTURE
  arrivals <- tibble(origin = character(), destination = character(),
                     arrival_time = as.POSIXct(character(), tz = "UTC"))
  
  pairs <- distinct(rates, origin, destination)
  for (k in seq_len(nrow(pairs))) {
    pair <- rates %>%
      filter(origin == pairs$origin[k], destination == pairs$destination[k])
    
    # the pair's 24 hourly rates (position 1 = hour 0, ..., 24 = hour 23)
    hourly <- rep(0, 24)
    hourly[pair$hour + 1] <- pair$rate
    hourly[is.na(hourly)] <- 0
    M <- max(hourly)
    if (M == 0) next # means there were no arrivals for this pair
    
    # candidates from a constant-rate process with rate M: add exponential
    # waiting times (in hours) until we pass the end of the window
    candidates <- c()
    t <- 0
    repeat {
      t <- t + rexp(1, rate = M)
      if (t >= total_hours) break
      candidates <- c(candidates, t)
    }
    if (length(candidates) == 0) next
    times <- start_time + candidates * 3600   # hours -> seconds
    
    # thinning: keep a candidate in hour h with probability hourly[h] / M
    accept_prob <- hourly[hour(times) + 1] / M
    keep <- runif(length(times)) < accept_prob
    
    new_arrivals <- tibble(origin = as.character(pairs$origin[k]),
                           destination = as.character(pairs$destination[k]),
                           arrival_time = times[keep])
    arrivals <- bind_rows(arrivals, new_arrivals)
  }
  
  arrange(arrivals, arrival_time)
}

