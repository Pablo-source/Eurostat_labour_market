# 11 Components population change - script
# Script: 11 Components population change.R

install.packages("readxl",dependencies = TRUE)

installed.packages()
if(!"pacman" %in% installed.packages()) install.packages("pacman")

# Replacing library() function by p_load() from pacman
pacman::p_load(readxl, here, dplyr, janitor, lubridate, ggplot2, scales, stats,paletteer)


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

head(Spain_population_1971_2025)
str(Spain_population_1971_2025)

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

comp_pop_change_data <- comp_pop_change_joined_data %>% 
  mutate(population_change = population - lag(population)) %>% 
  select(date_fmtd,natural_growth,population_change)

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
# Using {paletter} package
# I choose the FridaKahlo palette for these plots below
my_colours <- paletteer::paletteer_d("lisa::FridaKahlo")
# <colors>
#121510FF #6D8325FF #D6CFB7FF #E5AD4FFF #BD5630FF 

str(comp_pop_change_components)

options(scipen=999)

# Using second colour from my adhoc colour palette based on FridaKahlo

# 4.1 Total population change
spain_total_population_change <- comp_pop_change_components %>% 
  ggplot(aes(x= date, y = population_change)) +
  geom_bar(stat = "identity", fill = my_colours[4]) +
  labs(title = "Total population change in Spain. 2005-2025 period",
       substile = "Source: INE Spanish Office for National Statistics") +
  scale_x_date(date_labels="%Y",date_breaks  ="2 year",
               limits = as.Date(c("1993-01-01", "2025-01-01"))) +
  theme_light() +
  theme(axis.title.x = element_blank(),axis.title.y=element_blank())

ggsave("demography_plots/07_Spain_total_population_change_1993_2025.png", width = 6.38, height = 5.80)


#theme(axis.text.x = element_text(angle = + 90, hjust = 0.5, vjust = 0.5)) +
#geom_text(aes(label = foreign_population),size = 1.8,position = position_dodge(width = 0.2),vjust = -0.30,hjust = 0.50) +
#coord_cartesian( ylim=c(0,7500000), expand = FALSE )

forign_population_plot
# 4.2 Stacked bar plot components of population change
# ( Total population change = Natural increase + Net migration)

pop_change_data_stacked_plot <- comp_pop_change_components |> select(date,natural_increase,net_migration)

comp_pop_change_stacked <- pop_change_data_stacked_plot %>% 
  pivot_longer(!date, names_to = "component", values_to = "value") |> 
  drop_na()
tail(comp_pop_change_stacked)

# From previous adhoc palette, I choose colour 2 and 3 from Fidakahlo palette to fill stacked bar chart below
# my_colours <- paletteer::paletteer_d("lisa::FridaKahlo")

nationality_stacked_plot <- ggplot(comp_pop_change_stacked,
                                   aes(x = date, y = value, fill = component)) +
  geom_bar(stat = "identity") +
  labs(title = "Components of population change in Spain (Natural Increase, Net Migration).1993-2024",
       subtitle = "Source: INE Spanish Office for National Statistics") + # Fixed typo from 'substile'
  scale_fill_manual(
    values = c(my_colours[2], my_colours[3]),          
    labels = c("Natural Increase", "Net Migration")
  ) +
  theme_light() +
  theme(    panel.grid.major.x = element_blank(), 
            panel.grid.minor.x = element_blank()) +
  scale_x_date(date_labels = "%Y", date_breaks = "2 year",
               limits = as.Date(c("1993-01-01", "2025-01-01"))) +
  scale_y_continuous(labels = scales::label_comma()) 

nationality_stacked_plot

ggsave("demography_plots/08_population_change_components_1993_2025.png", width = 6.38, height = 5.80)

# 5. Finally display both charts on the same image 
library(patchwork)

# 5.1 Combine previous charts stack top-to-bottom
combined_plot <- spain_total_population_change / nationality_stacked_plot
combined_plot
# Save as a single image
ggsave("demography_plots/09_combined_population_charts.png", plot = combined_plot, width = 12, height = 6, dpi = 300)