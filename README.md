# 1560-week12

This repository contains four RStudio files to estimate demand for various bike stations 
in order to produce the optimal fleet size and allocation that meets all customer requests.

NOTES:
Say what the project does, list the requirements (including packages), 
give an example, and explain how to run the tests. 

Placement Recommendation
With an even allocation of 25 bikes per station, on average, the simulation results for 100 days demonstrate that 93.01 percent of the requests are satisfied. The confidence interval is [0.9277676, 0.9327861] and the minimum and maximum values are .8876 and .9570, respectively. This suggests that for a fleet size of 25*22=550, the even allocation placement is satisfying a significant proportion of requests. 

With an uneven allocation of 85 bikes for five stations and 0 bikes for the remaining stations, on average, the simulation results for 100 days demonstrate that 81.88 percent of the requests are satisfied. The confidence interval is [0.8146251 0.8206200] and the minimum and maximum values are .7824 and .8699, respectively. This suggests that the drastically uneven allocation is satisfying a large majority of requests, however not as many as in the even allocation. 

These statistics suggest that of the two allocations studied, given a fleet size of 425, the even allocation should be implemented and 25 bikes should be placed at each station. On average, 93.01 percent of requests are satisfied with this allocation on a given day. 
