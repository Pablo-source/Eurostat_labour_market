# 11 Components population change - script
# Script: 11 Components population change.R

install.packages("readxl",dependencies = TRUE)

installed.packages()
if(!"pacman" %in% installed.packages()) install.packages("pacman")

# Replacing library() function by p_load() from pacman
pacman::p_load(readxl, here, dplyr, janitor, lubridate, ggplot2, scales, stats)


# 1. Read input files

read.csv("data_demography/INE population figures 1971 2025.csv",
         colClasses = c(
           X = "NULL", # Skip column X
           date_fmtd = "Date",      # Ensure date_fmt parsed as date
           population = "integer")) |> 
  clean_names() |> 
  select(date_fmtd, population) -> Spain_population_1971_2025



head(INE_population_figures_1971_2025)
str(INE_population_figures_1971_2025)

