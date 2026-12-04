# cleaning data/estimating rates
bikes <- clean_bikes("data/sample_bike.csv")
rate <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")
rates <- fill_na_rates(rates)
stations <- c(10, 11, 12, 13, 16, 17, 18, 19, 21, 22, 23, 4, 5, 6, 7, 8, 9)

# calling function to caluclate satisfied percentage for one day
set.seed(1560)
simulation_one_day <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")
result <- estimate_percentage(simulation_one_day, even)
result

# replicating for 100 days for even and uneven
p_even <- rep(0, 100)
p_uneven <- rep(0, 100)

set.seed(1560)
for(i in 1:100) {
  simulation <- simulate_arrivals(rates, "2022-02-16", "2022-02-17")
  p_even[i] <- estimate_percentage(simulation, even)$percentage
  p_uneven[i] <- estimate_percentage(simulation, uneven)$percentage
}
set.seed(NULL)

# summaries and confidence intervals for both
summary(p_even)
summary(p_uneven)
confidence_interval(p_even, 0.95)
confidence_interval(p_uneven, 0.95)

# checking for the daily difference
p_difference <- p_even - p_uneven
summary(p_diff)
confidence_interval(p_diff, 0.95)
