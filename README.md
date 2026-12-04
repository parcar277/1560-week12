# 1560-week12

## INTRODUCTION
This repository contains four RStudio files to estimate demand for various bike stations 
in order to produce the optimal fleet size and allocation that meets all customer requests.

## PACKAGES
The required packages are testthat and tidyverse. 

## GITIGNORE
This file contains the raw CSV file used for this analysis.

## HOW TO USE THIS PROGRAM
To implement this program and evaluate placements, first clean your data, and use the estimate rates function to calculate customer requests. Plug the resulting dataset into the estimate percentage function along with your placement. To add simulation, use the a loop to run the simulate function 100-200 times, saving the results each time, and calculating summary statistics with the vector. 

## MAIN ANALYSIS & RESULTS
This file contains our updated functions for evaluating placements. 

## PSEUDOCODE 
This file contains the approach we took to completing this lab. 

## BIKE_FUNCTION
This file contains the estimate_arrivals and simulate functions from the previous lab, which were used to evaluate placements. 

## PLACEMENT RECOMMENDATION
With an even allocation of 25 bikes per station, on average, the simulation results for 100 days demonstrate that 93.01 percent of the requests are satisfied. The confidence interval is [0.9277676, 0.9327861] and the minimum and maximum values are .8876 and .9570, respectively. This suggests that for a fleet size of 25*17=425, the even allocation placement is satisfying a significant proportion of requests. 

With an uneven allocation of 85 bikes for five stations and 0 bikes for the remaining stations, on average, the simulation results for 100 days demonstrate that 81.88 percent of the requests are satisfied. The confidence interval is [0.8146251 0.8206200] and the minimum and maximum values are .7824 and .8699, respectively. This suggests that the drastically uneven allocation is satisfying a large majority of requests, however not as many as in the even allocation. 

These statistics suggest that of the two allocations studied, given a fleet size of 425, the even allocation should be implemented and 25 bikes should be placed at each station. On average, 93.01 percent of requests are satisfied with this allocation on a given day. 

## TESTS
This file contains the tests we implemented to ensure that the functions were behaving as expected. 
