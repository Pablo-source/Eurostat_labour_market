# 10 Components of population change_Spain

# Date period 1993-2025

# 1. Read in both files from \processed folder

library(readxl)
library(here)
library(dplyr)
library(janitor)
library(lubridate)
library(ggplot2)
library(scales)

# Population figures data: INE population figures 1971 2025.csv
# Vital Statistics figures data: INE vital stats figures 1971 2025.csv
here()

input_files <- list.files(here("data_demography"))
input_files

# 1. POPULATION DATA

# 1.1 Read in Population figures - apply required format - keep just necessary columns
# function read.csv() {utils}
read.csv("data_demography/INE population figures 1971 2025.csv",
                                             colClasses = c(
                                               X = "NULL", # Skip column X
                                               date_fmtd = "Date",      # Ensure date_fmt parsed as date
                                               population = "integer")) |> 
                                    clean_names() |> 
                                    select(date_fmtd, population) -> INE_population_figures_1971_2025

head(INE_population_figures_1971_2025)
str(INE_population_figures_1971_2025)

# 1.2 Minimal chart - Spain total population figures
options(scipen=999)