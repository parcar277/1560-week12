# ESTIMATE ARRIVAL RATES FUNCTION 

#Load libraries and set seed to prevent changed outputs 
library(tidyverse)

# Clean bike function
clean_bikes <- function(path) {
  read.csv(path) %>%
    select(start_station, end_station, start_time, end_time) %>%
    mutate(start_station = as.character(start_station),
           end_station   = as.character(end_station),
           start_time    = ymd_hms(start_time, tz = "UTC"),
           end_time      = ymd_hms(end_time, tz = "UTC"))
}

#Load data 
bikes_raw <- read.csv("/Users/ianzmccollum/Desktop/course_files_export/Data/sample_bike.csv")

#Clean data 
bikes <- bikes_raw |>
  #remove unessisary row number column 
  select(-X, -customer_type) 

#standardize data using lubridate function ymd_hms and as.character 
bikes <- bikes |>
  mutate(start_station = as.character(start_station),
         end_station = as.character(end_station),
         start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

## Create function to estimate arrival rates per hour
estimate_arrival_rates <- function(data, window_start, window_end) {

  #Create stop to ensure that the data inputted matches how we cleaned the data table above
  if (!is.character(data$start_station) || !is.character(data$end_station) ||
      !inherits(data$start_time, "POSIXct") ||
      !inherits(data$end_time, "POSIXct")) {
    stop("Stations must be character and times POSIXct; clean the data first.")
  }
  
  trips <- data %>% 
    mutate(row = row_number())    # keep original row order

  #Check if there are any NA values using anyNA function 
  must_have <- c("start_station", "end_station", "start_time", "end_time")

  if (anyNA(trips[must_have])) {
    stop("Stations and time values must have no NA values.")
  }

  #Check to ensure end time is after start time -- iterate accross using any 
  if (any(trips$end_time < trips$start_time)) {
    stop("All End_time values must be equal to or after given start_time.")
  }

  #Convert inputted start and end window to POSIXct date and time class 
  window_start <- as.POSIXct(window_start, tz = "UTC")
  window_end <- as.POSIXct(window_end, tz = "UTC")
  #calculate the difference between start and end time and convert to numeric value
  days <- as.numeric(difftime(window_end, window_start, units = "days"))

  #Use days to calculate stops, including days must be greater or equal to one because 
  #stated start_time has to be before end_time, must be whole days, and must be by hour not min or sec
  if (is.na(days) || days < 1 || days != round(days) ||
      format(window_start, "%M:%S") != "00:00") {
    stop("The window must start on the hour and cover a whole number of days.")
  }
  
  # Create an event table
  #Remove R values from start_station -- there are none on the end_station
  customers <- trips %>% 
    filter(start_station != "R")

  added <- trips %>% 
    filter(start_station == "R")

  #Create priority to break tie should times equal one another when doing cumulative sum later
  # 1 = rebalancing addition, 2 = bike departure (customer),
  # 3 = bike arrival (customer) 
  events <- bind_rows(
    tibble(station = added$end_station, time = added$end_time,
           change = 1, priority = 1, row = added$row),
    
    tibble(station = customers$start_station, time = customers$start_time,
           change = -1, priority = 2, row = customers$row),
    
    tibble(station = customers$end_station, time = customers$end_time,
           change = 1, priority = 3, row = customers$row)
  )
  
  # Add every hour listed and mark them as change = 0 becuase no bike movement at station for given hour 
  # Mark seperate priority 5 so all other activites recorded on hour happen and can calculate 
  # percentage of avalibility for each hour later 
  hour_marks <- seq(window_start, window_end, by = "hour")
  #ensure every hour is listed per station 
  markers <- expand_grid(station = unique(events$station),
                         time = hour_marks) %>%
    mutate(change = 0, priority = 5, row = 0)
  
  # Alternative to week #10 loop using grouping by station to calculate cumulative count 
  # Every station starts at 0
  #Create unified table with events and hour markers (made using expand grid) 
  inventory <- bind_rows(events, markers) %>%
    arrange(time, priority, row) %>%
    group_by(station) %>%
    #use mutate to count cumulative sum for change column (numeric) and 
    #create a new column called next_time to show how long the printed cumulative sum lasts for 
    mutate(count = cumsum(change),
           next_time = lead(time)) %>%
    ungroup()
  
  # calculate avalibility for every station for every hour. This allows you to do this accross day as well.
  availability <- inventory |>
  #filter to within start and end days 
    filter(time >= window_start, time < window_end, !is.na(next_time)) |>
    
    mutate(hour = hour(time),
           #creates seconds column to keep track of differences between current and next time 
           seconds = as.numeric(difftime(next_time, time, units = "secs")),
           #counts seconds if count is greater then zero and ignores if otherwise 
           seconds_with_bike = ifelse(count > 0, seconds, 0)) %>%
    
    group_by(origin = station, hour) %>%
    #gets sum of all seconds with bike after grouping by station and hour
    summarise(availability = sum(seconds_with_bike) / (days * 3600), .groups = "drop")
  
  # create observed rate table by pairing origin and destination 
  observed <- customers %>%
    #filter by start and end dates 
    filter(start_time >= window_start, start_time < window_end) %>%
    #isolate hour from the start_time 
    mutate(hour = hour(start_time)) %>%
    #counts number of trips per hour per station combination and creates new column n to tally 
    count(origin = start_station, destination = end_station, hour) %>%
    #similat to expand grid, compleate takes all show combinations of origin and destination and expands 
    #by hours (0-23). Those with no trips are listed as 0 trips but shown in table. 
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(n = 0)) %>%
    #divides by number of days to get observed_rate value -- this will be used to calculate mu
    mutate(observed_rate = n / days)
  
  # Using availability and observed rate calculate mu 
  observed %>%
    left_join(availability, by = c("origin", "hour")) %>%
    #Create rate (mu) based on the observed rate and bike availability  
    mutate(rate = ifelse(availability > 0,
                         #if avilabilty is 0 (no negatives), then make mu NA
                         observed_rate / availability, NA)) %>%
    #Select and arrange values 
    select(origin, destination, hour, observed_rate, availability, rate) %>%
    arrange(origin, destination, hour)
}

#SIMULATE ARRIVALS FUNCTION 

# Function that simulates customer requests during the given time interval 

library(tidyverse)
library(testthat)
set.seed(559)

simulate_arrivals <- function(rates, start_time, end_time) {
  
  # Creates stops to check in-put values 
  #same as above function, convert the start and end time to date-time class 
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  total_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  #ensure end time is after or equal to start time 
  if (total_hours < 0) {
    stop("end_time must be at or after start_time.")
  }
  
  # Create empty data table for the output of the simulated trips 
  arrivals <- tibble(origin = character(), destination = character(),
                     arrival_time = as.POSIXct(character(), tz = "UTC"))
  #identify the distinct pairs and rates 
  pairs <- distinct(rates, origin, destination)
  #create a for loop that loops through each combination of rates, origin, and destination seperatedly
  #seq_len allows for nrow(pairs) values to be 0 avoiding a 1:0 situation causing counting backwards 
  for (k in seq_len(nrow(pairs))) {
    pair <- rates %>%
    #Filters down to just 24 hours of one unique pair of origin and destination rates 
      filter(origin == pairs$origin[k], destination == pairs$destination[k])
    
    # create slots for all 24 hours and shift values from 0-23 to 1-24 using +1 
    hourly <- rep(0, 24)
    hourly[pair$hour + 1] <- pair$rate
    # skip hour if 0 bikes arrive during the entire hour. 
    # In above function listed as NA now convert to 0. 
    hourly[is.na(hourly)] <- 0
    # calculate max value for all rates for hours for particular pairing 
    M <- max(hourly)
    # end function is max value is 0, which means no arrivals for this pair 
    if (M == 0) next # means there were no arrivals for this pair
    
    # now using the max rate M, simulate arrivals 
    # create empty vector, simulated arrival times from start hour 0
    candidates <- c()
    t <- 0
    #using exponential dist. and rate M, draw random waiting time until next arrival 
    repeat {
      t <- t + rexp(1, rate = M)
      #if diff between start and end time (total_hours) reached ed repeat. If t is inside the window, 
      #add to end of the candidates for that particular pair. 
      if (t >= total_hours) break
      candidates <- c(candidates, t)
    }
    #if zero arrivals occured skip to next pair
    if (length(candidates) == 0) next
    #convert candidates in hours to seconds and add to start time 
    times <- start_time + candidates * 3600   
    
    # Use thinning to keep candidate arrivals in hour h with probability of hourly[h] / M 
    #create accept prob hourly[hour(times)] extracts actual hour rate and divides by M to 
    # get how many of simulated arrivals should keep 
    accept_prob <- hourly[hour(times) + 1] / M
    #then filter candidate arrivals by acceptence prob. Runif generates value between 0 and 1 for every 
    #candidate arrival. If value velow acceptance prob. kepts. 
    keep <- runif(length(times)) < accept_prob

    #construct data table for each origion destination pair and add kept arrival times. 
    new_arrivals <- tibble(origin = as.character(pairs$origin[k]),
                           destination = as.character(pairs$destination[k]),
                           arrival_time = times[keep])
    #add to bottom arrivals table to make one long list
    arrivals <- bind_rows(arrivals, new_arrivals)
  }
  #rearrange list for all origin dest pairs to get output by time. This is final simulation 
  arrange(arrivals, arrival_time)
}

# Fill NA rates function (0 if all NA, mean for non-NA hrs)
fill_na_rates <- function(rates) {
  rates |>
    group_by(origin, destination) |>
    mutate(rate = ifelse(is.na(rate), mean(rate, na.rm = TRUE), rate),
           rate = ifelse(is.nan(rate), 0, rate)) |>   # all-NA pair: mean is NaN
    ungroup()
}

# Estimate percentage function to see how many requests were satisified for one day
estimate_percentage <- function(requests, inventory) {
  stopifnot(all(c(requests$origin, requests$destination) %in% names(inventory)))
  n <- nrow(requests)
  cumulative_inventory <- satisfied <- numeric(n)
  for (i in seq_len(n)) {
    from <- requests$origin[i]
    to   <- requests$destination[i]
    cumulative_inventory[i] <- inventory[from] 
    if (inventory[from] >= 1) {
      satisfied[i] <- 1
      inventory[from] <- inventory[from] - 1
      inventory[to]   <- inventory[to] + 1       
    }
  }
  list(simulation = tibble(cumulative_inventory, satisfied),
       percentage = mean(satisfied),
       cum_inventory = inventory)
}

# Creating a confidence interval confidence_interval <- 
function(x, level = 0.95) {
  if (sd(x) == 0) return(c(lower = x[1], upper = x[1]))  
  ci <- t.test(x, conf.level = level)$conf.int
  c(lower = ci[1], upper = ci[2])
}
