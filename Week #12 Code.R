#This is Maisie's test function
#Clean data, same as in Lab 11
bikes <- bikes_raw %>%
  select(-X) %>%
  mutate(start_station = as.character(start_station),
         end_station = as.character(end_station),
         start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

#Settings
set.seed(1560)
fleet_side <- 1000

#Small dataset
#There are very many origins and destinations that have no requests, which makes sense
#There are 17 stations, each station will have a placement at the start of day
example_rates<- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")

#Rates is a dataframe, placement is a dataframe
example_placement <- data.frame(Station = c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4,
                                            5, 6, 7, 8, 9),
                                Placement = as.integer(c(50, 50, 50, 50, 50, 50, 50, 50, 50, 
                                                         50, 50,50, 50, 50, 50, 50, 50)))

sum_requests <- example_rates %>% group_by(origin) %>% summarize(sum = sum(rate))
sum_requests

#Developing function that takes rates and placement, and returns percentage
percentage_satisfied <- function(rates, placement) {
  
  #Find the sum of requests at each station
  sum_requests <- rates %>% group_by(origin) %>% summarize(sum = sum(rate))
  
  #Column bind sum_requests and placement 
  combined <- cbind(sum_requests, placement)
  
  #Create new column that is the rate of satisfied requests for each station
  combined$satisfied <- (combined$Placement) / (combined$sum)
  
  #Calculate the mean across all stations, this will be used as a blanket comparison value 
  mean <- mean(combined$satisfied, na.rm=TRUE)
  
  #If the mean is greater than one, this means that all requests are satisfied
  if(mean > 1) {
    mean = 1
  } else {
    mean = mean
  }
  
  #The return value of this function is the mean percentage
  return(mean)
}

test_result <- percentage_satisfied(example_rates, example_placement)
test_result

#_______________________

#Maisie's approach to creating the columns, still a work in progress :)
#Clean data, same as in Lab 11
bikes <- bikes_raw %>%
  select(-X) %>%
  mutate(start_station = as.character(start_station),
         end_station = as.character(end_station),
         start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")
simulation_one_day <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")
#calculate number of unique stations --> 17
unique(rates$origin)


#Simulation for one day
simulation_one <- simulation_one_day
#This output has origin station, destination, and arrival/depature time
#We want to add a column that prints the number of bikes that are available before than trip, and then updates the count of bikes

#Placement
stations <- c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4,
             5, 6, 7, 8, 9)
cumulative_inventory <- rep(25, 17) #There are 17 stations, thus 17 inventory sums 
names(cumulative_inventory) <- stations 
cumulative_inventory

#Print the cumulative inventory for each origin station before the trip
#Subtract origin station inventory
#Add to destination station inventory 
for(i in 1:nrow(simulation_one)) {
  
  origin_station <- simulation_one$origin[i] #Find origin station
  simulation_one$cumulative_inventory[i] <- cumulative_inventory[origin_station] #Print supply
  
  if(simulation_one$cumulative_inventory[i] > 0) {
  cumulative_inventory[origin_station] <- (cumulative_inventory[origin_station] - 1) #Subtract
  
  }
  
  destination_station <- simulation_one$destination[i] #Find destination station
  cumulative_inventory[destination_station] <- (cumulative_inventory[destination_station] + 1)
  
}


simulation_one
percentage <- sum(simulation_one$satisfied) / nrow(simulation_one)
percentage

#Creating the function 
estimate_percentage <- function(rates, placement) {
  
  
  
}




###################################################################################################################
###################################################################################################################
###################################################################################################################

# simulation_one <- simulation_one_day
# #This output has origin station, destination, and arrival/depature time
# #We want to add a column that prints the number of bikes that are available before than trip, and then updates the count of bikes
# 
# #Placement
# stations <- c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4,
#               5, 6, 7, 8, 9)
# cumulative_inventory <- rep(5, 17) #There are 17 stations, thus 17 inventory sums 
# names(cumulative_inventory) <- stations 
# cumulative_inventory  ## pre-trip inventory!
# 
# #Create new column that compares the cumulative inventory to zero
# simulation_one$satisfied <- NA
# 
# ## create column that tells if a trip is viable
# simulation_one$station_state <- NA_character_
# 
# #Print the cumulative inventory for each origin station before the trip
# #Subtract origin station inventory
# #Add to destination station inventory 
# for(i in 1:nrow(simulation_one)) {
#   
#   origin_station <- simulation_one$origin[i] #Find origin station
#   simulation_one$cumulative_inventory[i] <- cumulative_inventory[origin_station] #Print supply
#   
#   ## added if statement to stop negative values, but we might want to store those somewhere to measure demand.
#   if (simulation_one$cumulative_inventory[i] > 0 & simulation_one$cumulative_inventory[i] <= 5) { 
#     simulation_one$satisfied[i] <- 1
#     simulation_one$station_state[i] <- "trip completed"
#     
#     cumulative_inventory[origin_station] <- (cumulative_inventory[origin_station] - 1) #Subtract
#     
#   } else if (simulation_one$cumulative_inventory[i] > 5) {
#     simulation_one$station_state[i] <- "inventory full"
#     simulation_one$satisfied[i] <- 0
#     
#   } else {
#     simulation_one$station_state[i] <- "inventory empty"
#     simulation_one$satisfied[i] <- 0
#   }
#   
#   destination_station <- simulation_one$destination[i] #Find destination station
#   cumulative_inventory[destination_station] <- (cumulative_inventory[destination_station] + 1)
#   
# }
# 

#Create function to simulate one day 

estimate_percentage <- function(rates, cumulative_inventory) {
  
  for(i in 1:nrow(rates)) {
    
    origin_station <- rates$origin[i] #Find origin station
    rates$cumulative_inventory[i] <- cumulative_inventory[origin_station] #Print supply
    
    if(rates$cumulative_inventory[i] > 0) {
    cumulative_inventory[origin_station] <- (cumulative_inventory[origin_station] - 1) #Subtract
      
    }
    
    destination_station <- rates$destination[i] #Find destination station
    cumulative_inventory[destination_station] <- (cumulative_inventory[destination_station] + 1)
    
  }
  
  for(i in 1:nrow(rates)) {
    if (rates$cumulative_inventory[i] == 0) {
      rates$satisfied[i] <- 0
    } else {
      rates$satisfied[i] <- 1
    }
  }
  
  simulation_one
  percentage <- sum(rates$satisfied) / nrow(simulation_one)
  return(percentage)
  
  
}


rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")
simulation_one_day <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")

stations <- c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4,
              5, 6, 7, 8, 9)
cumulative_inventory <- rep(25, 17) #There are 17 stations, thus 17 inventory sums 
names(cumulative_inventory) <- stations 
cumulative_inventory

result <- estimate_percentage(simulation_one_day, cumulative_inventory)
result

#Using the same function, update to simulate 100 - 200 days 

estimate_percentage <- function(rates, cumulative_inventory) {
  
  for(i in 1:nrow(rates)) {
    
    origin_station <- rates$origin[i] #Find origin station
    rates$cumulative_inventory[i] <- cumulative_inventory[origin_station] #Print supply
    
    if(rates$cumulative_inventory[i] > 0) {
      cumulative_inventory[origin_station] <- (cumulative_inventory[origin_station] - 1) #Subtract
      
    }
    
    destination_station <- rates$destination[i] #Find destination station
    cumulative_inventory[destination_station] <- (cumulative_inventory[destination_station] + 1)
    
  }
  
  for(i in 1:nrow(rates)) {
    if (rates$cumulative_inventory[i] == 0) {
      rates$satisfied[i] <- 0
    } else {
      rates$satisfied[i] <- 1
    }
  }
  
  simulation_one
  percentage <- sum(rates$satisfied) / nrow(simulation_one)
  return(percentage)
  
  
}


rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")
simulation_one_day <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")

stations <- c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4,
              5, 6, 7, 8, 9)
cumulative_inventory <- rep(25, 17) #There are 17 stations, thus 17 inventory sums 
names(cumulative_inventory) <- stations 
cumulative_inventory

result <- estimate_percentage(simulation_one_day, cumulative_inventory)
result


#SIMULATION

cumulative_inventory <- rep(25, 17) #There are 17 stations, thus 17 inventory sums 
names(cumulative_inventory) <- stations 
rates1 <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")


p <- rep(0,100)
for(i in 1:100) {
  
  rates <- simulate_arrivals(rates1, "2022-02-16", "2022-02-17")
  p[i] <- estimate_percentage(rates, cumulative_inventory)
  
}

summary(p)

#Confidence interval function from Staack Overflow
confidence_interval <- function(vector, interval) {
  # Standard deviation of sample
  vec_sd <- sd(vector)
  # Sample size
  n <- length(vector)
  # Mean of sample
  vec_mean <- mean(vector)
  # Error according to t distribution
  error <- qt((interval + 1)/2, df = n - 1) * vec_sd / sqrt(n)
  # Confidence interval as a vector
  result <- c("lower" = vec_mean - error, "upper" = vec_mean + error)
  return(result)
}

confidence_interval(p, 0.95)


#Simulation with uneven allocation
cumulative_inventory <- c(85, 85, 85, 85, 85, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0) 
names(cumulative_inventory) <- stations 
rates1 <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")


p <- rep(0,100)
for(i in 1:100) {
  
  rates <- simulate_arrivals(rates1, "2022-02-16", "2022-02-17")
  p[i] <- estimate_percentage(rates, cumulative_inventory)
  
}

summary(p)


confidence_interval(p, 0.95)
