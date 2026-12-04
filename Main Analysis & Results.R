# Functions in this file are listed in the following folder: 
# bike_functions.R" 

#Create function to simulate one day

estimate_percentage <- function(simulation, cumulative_inventory) {

  simulation$cumulative_inventory <- numeric(nrow(simulation))
  simulation$satisfied <- numeric(nrow(simulation))
  
  for(i in 1:nrow(simulation)) {
    
    origin_station <- simulation$origin[i] #Find origin station
    #Print supply
    simulation$cumulative_inventory[i] <- cumulative_inventory[origin_station] 
    
    if(simulation$cumulative_inventory[i] > 0) {
    #Subtract
    cumulative_inventory[origin_station] <- 
      (cumulative_inventory[origin_station] - 1) 
    
    destination_station <- simulation$destination[i] #Find destination station
    cumulative_inventory[destination_station] <- 
      (cumulative_inventory[destination_station] + 1)
      
    }
    
  }
  
  for(i in 1:nrow(simulation)) {
    if (simulation$cumulative_inventory[i] == 0) {
      simulation$satisfied[i] <- 0
    } else {
      simulation$satisfied[i] <- 1
    }
  }
  
  percentage <- sum(simulation$satisfied) / nrow(simulation)
  
  return(list(simulation = simulation, 
              percentage = percentage, 
              cum_inventory = cumulative_inventory))
}

#Call the above function to estimate percentage satisfied for one day
rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")

#Set seed to ensure final output is the same 
set.seed(1560)
simulation_one_day <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")

stations <- c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4,
              5, 6, 7, 8, 9)
cumulative_inventory <- rep(25, 17) #17 stations, thus 17 inventory sums 
names(cumulative_inventory) <- stations 
cumulative_inventory

result <- estimate_percentage(simulation_one_day, cumulative_inventory)
result

#end set.seed 
set.seed(NULL)

#Calling the same estimate_percentage function, calculate a single percentage 
#over 100 days  

#Simulation w/ even allocation 
cumulative_inventory <- rep(25, 17) #17 stations, thus 17 inventory sums 
names(cumulative_inventory) <- stations 
rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")

p <- rep(0,100)

#use a for loop replicate 
#set seed to ensure output of the loop is the same 
set.seed(1560)
for(i in 1:100) {
  
  simulation <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")
  p[i] <- estimate_percentage(simulation, cumulative_inventory)$percentage
  
}

#end set.seed 
set.seed(NULL)

summary(p)

#Confidence interval function 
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

#Simulation w/ uneven allocation
cumulative_inventory <- c(85, 85, 85, 85, 85, 
                          0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0) 
names(cumulative_inventory) <- stations 
rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-17")

p <- rep(0,100)
for(i in 1:100) {
  
  simulation <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")
  p[i] <- estimate_percentage(simulation, cumulative_inventory)$percentage
  
}

summary(p)

confidence_interval(p, 0.95)
