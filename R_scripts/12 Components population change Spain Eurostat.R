# Spain comnponents of population change
# Using Eurostat "demo_gind" table, selecting "CNMIGRAT" and "NATGROW" Indicators

# 1. Restore environment after cloning repo from github
renv::restore()

# 1. Load required libraries
pacman::p_load(readxl, here, dplyr, janitor, lubridate, ggplot2, scales, stats,paletteer)

# 2. Check Eurosta input file contents
data_dir <- here("data_demography")
names(read_excel(file.path(data_dir,"EUROSTAT_demo_gind_custom_1960_2025.xlsx",sheet = "sheet01")))