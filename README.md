# Bonfire-Night-Air-Pollution-Data-Science-IJC437
Exploratory data science analysis of Bonfire Night air pollution using DEFRA UK-AIR AURN data, including regression and PCA across Northern English cities.


## Overview
This repository contains the R workflow for analysing Bonfire Night impacts on air pollution using DEFRA UK-AIR AURN hourly data across multiple UK cities. The analysis includes exploratory visualisation, linear regression, and PCA.

## Research Questions
- RQ1: What are the distributions of PM2.5, PM10, and NO2 across all observations?
- RQ2: How does PM2.5 differ across baseline, Bonfire Night, and recovery periods by city?
- RQ3: What is the relationship between PM2.5 and wind_factor, and how does this change when event timing is included?
- RQ4: Do Bonfire Night patterns differ between COVID (2020–2021) and non-COVID years?
- RQ6: What multivariate structure is revealed by PCA of aggregated pollution and wind variables?

## How to run
1. Install packages:
   ```r
   install.packages(c("tidyverse","lubridate"))

