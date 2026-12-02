# Function that estimates the rate of user requests to travel from 
# origin station to destination station during a certain hour, in requests per hour. 

library(tidyverse)
library(testthat)
set.seed(1560)

## not sure if we want to keep all these tests
## add roxygen?
bikes_raw <- read.csv("~/STAT1560/Data_export/sample_bike.csv")

## DATA CLEANING
bikes <- bikes_raw %>%
  select(-X) %>% # drop saved row index
  mutate(start_station = as.character(start_station),
         end_station = as.character(end_station),
         start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

## FUNCTION TO ESTIMATE REQUESTS
estimate_arrival_rates <- function(data, window_start, window_end) {
  
  # 1. CHECK THE INPUT (the data were already cleaned in Step 0)
  needed <- c("start_station", "end_station", "start_time", "end_time")
  if (!all(needed %in% names(data))) {
    stop("`data` must have columns: ", paste(needed, collapse = ", "))
  }
  if (!is.character(data$start_station) || !is.character(data$end_station) ||
      !inherits(data$start_time, "POSIXct") ||
      !inherits(data$end_time, "POSIXct")) {
    stop("Stations must be character and times POSIXct; clean the data first.")
  }
  
  trips <- data %>% 
    mutate(row = row_number())    # keep original row order
  
  if (anyNA(trips[needed])) {
    stop("Stations and times must not be missing.")
  }
  if (any(trips$end_time < trips$start_time)) {
    stop("Every end_time must be at or after its start_time.")
  }
  
  window_start <- as.POSIXct(window_start, tz = "UTC")
  window_end <- as.POSIXct(window_end, tz = "UTC")
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  
  if (is.na(n_days) || n_days < 1 || n_days != round(n_days) ||
      format(window_start, "%M:%S") != "00:00") {
    stop("The window must start on the hour and cover a whole number of days.")
  }
  
  # EVENT TABLE
  # priority orders events with the same time:
  # 1 = rebalancing addition, 2 = customer departure,
  # 3 = customer arrival, 4 = rebalancing removal
  customers <- trips %>% 
    filter(start_station != "R", end_station != "R")
  
  added <- trips %>% 
    filter(start_station == "R")
  
  removed <- trips %>% 
    filter(end_station == "R")
  
  events <- bind_rows(
    tibble(station = added$end_station, time = added$end_time,
           change = 1, priority = 1, row = added$row),
    
    tibble(station = customers$start_station, time = customers$start_time,
           change = -1, priority = 2, row = customers$row),
    
    tibble(station = customers$end_station, time = customers$end_time,
           change = 1, priority = 3, row = customers$row),
    
    tibble(station = removed$start_station, time = removed$start_time,
           change = -1, priority = 4, row = removed$row)
  )
  
  # 3. HOUR MARKERS
  # added a "no change" event at every hr mark (and at window end) for
  # every station
  # then, the gap between 2 consecutive events at a station is always in
  # a single hour!
  hour_marks <- seq(window_start, window_end, by = "hour")
  
  markers <- expand_grid(station = unique(events$station),
                         time = hour_marks) %>%
    mutate(change = 0, priority = 5, row = 0)
  
  # 4. INVENTORY AFTER EVERY EVENT (WEEK 10) 
  # every station starts at 0
  # cumsum() does the same job as the week 10 loop, this is just easier for me
  # next_time = when station next event happens 
  inventory <- bind_rows(events, markers) %>%
    arrange(time, priority, row) %>%
    group_by(station) %>%
    mutate(count = cumsum(change),
           next_time = lead(time)) %>%
    ungroup()
  
  if (any(inventory$count < 0)) {
    warning("Some station counts are negative (a bike left an empty ",
            "station); those periods count as unavailable.")
  }
  
  # 5. AVAILABILITY
  # calculates share of each hour with at least one bike
  # count stays the same from `time` until `next_time`
  availability <- inventory %>%
    filter(time >= window_start, time < window_end, !is.na(next_time)) %>%
    
    mutate(hour = hour(time),
           seconds = as.numeric(difftime(next_time, time, units = "secs")),
           seconds_with_bike = ifelse(count > 0, seconds, 0)) %>%
    
    group_by(origin = station, hour) %>%
    summarise(availability = sum(seconds_with_bike) / (n_days * 3600), .groups = "drop")
  
  # 6. OBSERVED DEPARTURES PER DAY (all 24 hours) 
  observed <- customers %>%
    filter(start_time >= window_start, start_time < window_end) %>%
    
    mutate(hour = hour(start_time)) %>%
    count(origin = start_station, destination = end_station, hour) %>%
    
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(n = 0)) %>%
    
    mutate(observed_rate = n / n_days)
  
  # 7. ADJUST FOR AVAILABILITY
  observed %>%
    left_join(availability, by = c("origin", "hour")) %>%
    mutate(rate = ifelse(availability > 0,
                         observed_rate / availability, NA)) %>%
    
    select(origin, destination, hour, observed_rate, availability, rate) %>%
    arrange(origin, destination, hour)
}