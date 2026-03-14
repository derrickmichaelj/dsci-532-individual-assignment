# Crime Trends Dashboard (R Shiny)

This repository contains an R Shiny reimplementation of my group project's original Python Shiny dashboard.

## Features
- Select a crime metric
- Filter by year range
- View:
  - average crime rate
  - trend over time
  - top 10 cities table

## Required packages
Install the required packages in R with:

```r
install.packages(c("shiny", "dplyr", "ggplot2", "arrow"))