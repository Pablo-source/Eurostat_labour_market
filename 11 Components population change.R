# 11 Components population change - script
# Script: 11 Components population change.R

install.packages("readxl",dependencies = TRUE)

installed.packages()
if(!"pacman" %in% installed.packages()) install.packages("pacman")

# Replacing library() function by p_load() from pacman
pacman::p_load(readxl, here, dplyr, janitor, lubridate, ggplot2, scales, stats)


# 1. Read input files
# 1.1 Population figures
read.csv("data_demography/INE population figures 1971 2025.csv",
         colClasses = c(
           X = "NULL", # Skip column X
           date_fmtd = "Date",      # Ensure date_fmt parsed as date
           population = "integer")) |> 
  clean_names() |> 
  select(date_fmtd, population) -> Spain_population_1971_2025

min_population_date <- min(Spain_population_1971_2025$date_fmtd)
max_population_date <- max(Spain_population_1971_2025$date_fmtd)
  
# 1.2 Natural increase figures
read.csv("data_demography/INE vital stats figures 1993 2025.csv",
          colClasses = c(
         X = "NULL", # Skip column X
        date_fmtd = "Date",      # Ensure date_fmt parsed as date
        births = "integer",
        deaths = "integer",
        natural_growth = "integer")) |> 
  clean_names() -> Spain_natural_increase_1993_2024

min_natural_increase_date <- min(Spain_natural_increase_1993_2024$date_fmtd)
max_natural_increase_date <- max(Spain_natural_increase_1993_2024$date_fmtd)

head(INE_population_figures_1971_2025)
str(INE_population_figures_1971_2025)

# 1.3 Subset data for common dates in both data sets (1993-2024)
Natural_increse_data_1993_2024<- Spain_natural_increase_1993_2024  %>% 
  filter(date_fmtd >= "1993-01-01") %>% arrange(date_fmtd)

min(Natural_increse_data_1993_2024$date_fmtd)
max(Natural_increse_data_1993_2024$date_fmtd)

tail(Natural_increse_data_1993_2024)

Population_data_1993_2024 <-  Spain_population_1971_2025 %>% 
  filter(date_fmtd >= "1993-01-01" & date_fmtd <= "2024-01-01") %>% 
  arrange(date_fmtd)

tail(Population_data_1993_2024)


# 2. Merge both filtered files into a single file
names(Natural_increse_data_1993_2024)
names(Population_data_1993_2024)

# using left_join() from {dplyr} to join all datasets.
comp_pop_change_joined_data <- left_join( x = Natural_increse_data_1993_2024, 
                              y = Population_data_1993_2024,
                              by = "date_fmtd")

comp_pop_change_data <- comp_pop_change_joined_data %>% mutate(
  population_change = population - lag(population)
    ) %>% select(date_fmtd,natural_growth,population_change)

# 3. The demographic balancing equation
# The demographic balancing equation calculates population change from births, deaths, and migration:
# \(P(t_{2})=P(t_{1})+B-D+(I-E)\)

# The demographic balancing equation calculates population change from births, deaths, and migration:
#   \(P(t_{2})=P(t_{1})+B-D+(I-E)\)
# or written as total change (\(\Delta P\)):
#  \(\Delta P=(B-D)+(I-E)\)
# Delta P = (B-D)+(I-E) > Population change = Natural increase + Net migration 
# Net migration = Population change - Natural increase

comp_pop_change_components <- comp_pop_change_data %>% 
  select(date = date_fmtd, 
         population_change,
         natural_increase = natural_growth, 
         ) %>% 
  mutate(net_migration = population_change - natural_increase)

# 4. Initial plots

# 4.1 Total population change

# 4.2 Stacked bar plot components of population change
# ( Total population change = Natural increase + Net migration)



