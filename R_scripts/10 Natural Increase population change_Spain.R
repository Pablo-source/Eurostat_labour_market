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
options(scipen=999) # Avoid scientific notation Y axis labels

spain_population_plot <- INE_population_figures_1971_2025 |> 
  ggplot(aes(x=date_fmtd, y = population)) +
  geom_col(show.legend = FALSE, fill = "cornflowerblue") +
  scale_x_date(date_labels="%Y",date_breaks  ="4 year") +
  labs(title = "Spain total poulation. 1971-2025 period",
       subtitle = "Source: INE Spanish Office for National Statistics",
       x = "Date", 
       y = "Population",
       caption = "Source: INE Spanish Office for National Statistics.Population Continuous Statistics")  +
  theme_classic() +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line( size=.1, color="black"),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)),labels = comma)

ggsave("demography_plots/01_Spain_total_population_1971_2025.png", width = 6.38, height = 5.80)

# 2. VITAL STATISTSICS DATA

# 2.1 Read in Vital Statistics data.
INE_vital_stats_1993_2025 <- read.csv("data_demography/INE vital stats figures 1993 2025.csv",
                                      colClasses = c(
                                        X = "NULL", # Skip column X
                                        date_fmtd = "Date",      # Ensure date_fmt parsed as date
                                        births = "integer",
                                        deaths = "integer",
                                        natural_growth = "integer")) |> 
  clean_names()

names(INE_vital_stats_1993_2025)
# [1] "date_fmtd"      "births"         "deaths"         "natural_growth"
str(INE_vital_stats_1993_2025)

# 2.2 Vital Statistics plot
min(INE_vital_stats_1993_2025$natural_growth)
# [1] -152461
max(INE_vital_stats_1993_2025$births)
# [1] 519779

# 2.2.1 Include flag for negative values
nudge <- 16000

INE_vital_stats_chart_flag <- INE_vital_stats_1993_2025 %>% 
  select(date_fmtd, ,births,deaths, natural_growth) %>% 
  mutate(direction = ifelse(natural_growth <0, 
                            "negative", "positive"),  # Color for negative and positive values
         label_y = if_else(natural_growth < 0, 
                           natural_growth - nudge,natural_growth + nudge)) # Label for POSITIVE AND NEGATIVE VALUES

names(INE_vital_stats_chart_flag)

INE_vital_stats_chart <- INE_vital_stats_chart_flag |> 
  ggplot() +
  # Each line come from a different column - using individual geom_line() for each of them
  geom_col(aes(x=date_fmtd, y = natural_growth,fill =direction),
           show.legend = FALSE) +
  geom_line(aes(x=date_fmtd,y = births, color = "Series A"), linewidth = 1) +
  geom_line(aes(x=date_fmtd,y = deaths, color = "Series B"), linewidth = 1) +
  scale_x_date(date_labels="%Y",date_breaks  ="1 year") +
  labs(title = "Spain yearly births deaths and natural growth - 1993-2025 period",
       subtitle = "Source: INE Spanish Office for National Statistics",
       x = "Date", 
       y = "Population",
       caption = "Source: INE Spanish Office for National Statistics.Vital Statistcs ")  +
  theme_classic() +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line( size=.1, color="black"),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    legend.position = "bottom"
  ) +
  scale_fill_manual(breaks = c("negative", "positive"),values = c("coral","cornflowerblue")) +
  scale_color_manual(breaks = c("negative","positive"),values = c("coral","cornflowerblue")) +
  scale_color_discrete(labels = c("Births", "Deaths")) 

ggsave("demography_plots/02_Spain_births_deaths_natural_growth_1993_2025.png", width = 6.38, height = 5.80)

Spain_natural_growth_chart <- INE_vital_stats_chart_flag |> 
  ggplot() +
  # Each line come from a different column - using individual geom_line() for each of them
  geom_col(aes(x=date_fmtd, y = natural_growth,fill =direction),show.legend = FALSE) +
  scale_x_date(date_labels="%Y",date_breaks  ="1 year") +
  labs(title = "Spain Natural Growth (births - deaths) - 1993-2025 period",
       subtitle = "Source: INE Spanish Office for National Statistics",
       x = "Date", 
       y = "Natural growth",
       caption = "Source: INE Spanish Office for National Statistics.Vital Statistcs ")  +
  theme_classic() +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line( size=.1, color="black"),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    legend.position = "bottom"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), 
                     labels = comma,
                     limits = c(-180000, 150000))

ggsave("demography_plots/03_Spain_natural_growth_1993_2025.png", width = 6.38, height = 5.80)


# Include data labels in bar plots
nudge <- 16000

INE_vital_stats_chart_flag <- INE_vital_stats_1993_2025 %>% 
  select(date_fmtd, ,births,deaths, natural_growth) %>% 
  mutate(direction = ifelse(natural_growth <0, "negative", "positive"),  # Colour for negative and positive values
         label_y = if_else(natural_growth < 0, natural_growth - nudge,natural_growth + nudge)) # Label for POSITIVE AND NEGATIVE VALUES

Natural_growth_chart_labels <- INE_vital_stats_chart_flag |> 
  ggplot() +
  # Each line come from a different column - using individual geom_line() for each of them
  geom_col(aes(x=date_fmtd, y = natural_growth,fill =direction),show.legend = FALSE) +
  scale_x_date(date_labels="%Y",date_breaks  ="1 year") +
  # Add labels using your pre-calculated label_y column at the end of each bar chart
  geom_text(
    aes(x = date_fmtd, y = label_y, label = comma(natural_growth)),size = 2.5,angle = 90 ) +  
  labs(title = "Spain Births Deaths and Natural Growth - 1993-2025 period",
       subtitle = "Source: INE Spanish Office for National Statistics",
       x = "Date", 
       y = "Natural growth",
       caption = "Source: INE Spanish Office for National Statistics.Vital Statistcs ")  +
  theme_classic() +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line( size=.1, color="black"),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    legend.position = "bottom") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), 
                     labels = comma,
                     limits = c(-180000, 150000))

ggsave("demography_plots/04_Spain_natural_growth_1993_2025_labels_nudge.png", width = 6.38, height = 5.80)


# • 2020 (-151,812). Due to the COVID-19 pandemic, Spain's natural growth dropped to -151,812 in 2020.
# • Because the chart creator manually set the y-axis lower limit to -150,000, the 2020 value fell slightly outside the chart's plot bounds and was dropped or clipped entirely by the graphing software.

nudge_subset_plot <- 12000

INE_vital_stats_chart_flag <- INE_vital_stats_1993_2025 %>% 
  select(date_fmtd, ,births,deaths, natural_growth) %>% 
  mutate(direction = ifelse(natural_growth <0, "negative", "positive"),  # Color for negative and positive values
         label_y = if_else(natural_growth < 0, natural_growth - nudge_subset_plot,natural_growth + nudge_subset_plot)) # Label for POSITIVE AND NEGATIVE VALUES

INE_vital_stats_chart_flag_2014 <- INE_vital_stats_chart_flag |> filter(date_fmtd >= '2014-01-01')

plot_2014_2025 <- INE_vital_stats_chart_flag_2014 |> 
  ggplot() +
  # Each line come from a different column - using individual geom_line() for each of them
  geom_col(aes(x=date_fmtd, y = natural_growth,fill =direction),show.legend = FALSE) +
  scale_x_date(date_labels="%Y",date_breaks  ="1 year") +
  # Add labels using your pre-calculated label_y column at the end of each bar chart
  geom_text(
    aes(x = date_fmtd, y = label_y, label = comma(natural_growth)),
    size = 2.5,
    angle = 90 # Rotates text vertically so 50+ labels don't overlap horizontally
  ) +
  labs(title = "Spain Natural Growth (births - deaths) - 2014-2024 period",
       subtitle = "Source: INE Spanish Office for National Statistics",
       x = "Date", 
       y = "Natural growth",
       caption = "Source: INE Spanish Office for National Statistics.Vital Statistcs ")  +
  # geom_text(size=3,aes(y = label_y)) + # Plot data labels top bars, included size to reduce default font size.
  theme_classic() +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line( size=.1, color="black"),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    legend.position = "bottom"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), 
                     labels = comma,
                     limits = c(-180000, 150000))  ## CHANGED limit to -180000 to account for 2020 Natural Growth drop


ggsave("demography_plots/05_Spain_natural_growth_2014_2024_labels_nudge.png", width = 6.38, height = 5.80)

# 2.3 Vital statistics - 

INE_vital_stats_chart_flag_2014_2025 <- INE_vital_stats_1993_2025 |> filter(date_fmtd >= '2014-01-01')

nudge <- 16000

INE_vital_stats_chart_flag <- INE_vital_stats_chart_flag_2014_2025 %>% 
  select(date_fmtd, ,births,deaths, natural_growth) %>% 
  mutate(direction = ifelse(natural_growth <0, 
                            "negative", "positive"),  # Color for negative and positive values
         label_y = if_else(natural_growth < 0, 
                           natural_growth - nudge,natural_growth + nudge)) # Label for POSITIVE AND NEGATIVE VALUES

names(INE_vital_stats_chart_flag)

INE_vital_stats_chart <- INE_vital_stats_chart_flag |> 
  ggplot() +
  # Each line come from a different column - using individual geom_line() for each of them
  geom_col(aes(x=date_fmtd, y = natural_growth,fill =direction),
           show.legend = FALSE) +
  geom_line(aes(x=date_fmtd,y = births, color = "Series A"), linewidth = 1) +
  geom_line(aes(x=date_fmtd,y = deaths, color = "Series B"), linewidth = 1) +
  scale_x_date(date_labels="%Y",date_breaks  ="1 year") +
  labs(title = "Spain yearly births deaths and natural growth - 2014-2025 period",
       subtitle = "From 2014 onwards natural growth turns negative, more deaths than births",
       x = "Date", 
       y = "Population",
       caption = "Source: INE Spanish Office for National Statistics.Vital Statistcs ")  +
  theme_classic() +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line( size=.1, color="black"),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    legend.position = "bottom"
  ) +
  scale_fill_manual(breaks = c("negative", "positive"),values = c("coral","cornflowerblue")) +
  scale_color_manual(breaks = c("negative","positive"),values = c("coral","cornflowerblue")) +
  scale_color_discrete(labels = c("Births", "Deaths")) 

ggsave("demography_plots/06_Spain_births_deaths_natural_growth_2014_2025.png", width = 6.38, height = 5.80)
