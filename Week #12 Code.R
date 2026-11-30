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
