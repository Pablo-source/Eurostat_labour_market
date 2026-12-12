# 11 Components population change - script
# Script: 11 Components population change.R

library(readxl)
library(here)
library(dplyr)
library(janitor)
library(lubridate)
library(ggplot2)
library(scales)


# 1. Read input files

read.csv("data_demography/INE population figures 1971 2025.csv",
         colClasses = c(
           X = "NULL", # Skip column X
           date_fmtd = "Date",      # Ensure date_fmt parsed as date
           population = "integer")) |> 
  clean_names() |> 
  select(date_fmtd, population) -> INE_population_figures_1971_2025

head(INE_population_figures_1971_2025)
str(INE_population_figures_1971_2025)

