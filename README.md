# Arrival-process
An interactive shiny R app to simulate the arrival process, modeling M/M/s and M/M/s/k

The app works through functions that help to simulate different arrival process on shiny app build in Rstudio. The functions simulate_mm1, simulate_mms, simulate_mm1k, simulate_mmsk are made to recreat a queueing proccess given an arrival rate per minute, services served rate per minute, time horizon and system max capacity.

The user is able to visualize charts about the simulation with its respective theoretical average number of customers at time t, besides, there is a download button to get an csv file and review the time of each arrival.
