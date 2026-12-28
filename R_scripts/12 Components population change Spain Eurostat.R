# Spain comnponents of population change
# Using Eurostat "demo_gind" table, selecting "CNMIGRAT" and "NATGROW" Indicators

# 1. Restore environment after cloning repo from github
renv::restore()

# 1. Load required libraries
pacman::p_load(readxl, here, dplyr, janitor, lubridate, ggplot2, scales, stats,paletteer,purrr)

# 2. Check Eurostat input file contents

# 2.1 Get tab_names from Excel file
here::here() # Where the project starts using here() library
# "/home/pablo-nostromo/Documents/popos_pablo/R_github/Eurostat_labour_market"

dir.exists("/home/pablo-nostromo/Documents/popos_pablo/R_github/Eurostat_labour_market/data_demography") # Check if folder exists - TRUE (it does)
list.files("/home/pablo-nostromo/Documents/popos_pablo/R_github/Eurostat_labour_market/data_demography") # List files

dir.exists(here("data_demography"))
list.files(here("data_demography"))

# Display tab names
file_path <- here("data_demography","EUROSTAT_demo_gind_custom_1960_2025.xlsx")
tab_names <- excel_sheets(file_path)
print(tab_names)

# 2.1.1 Actually this file from Eurostat provide just generic tab names 
[1] "Summary"   "Structure" "Sheet 1"   "Flags 1"   "Sheet 2"   "Flags 2"   "Sheet 3"   "Flags 3"  
[9] "Sheet 4"   "Flags 4"   "Sheet 5"   "Flags 5"

# I will have to check each of them to see which one I am interested in
data_dir <- here("data_demography")

# 2.2 Now I know which specific tab I want to import
# I need to check which indicator I want to import, so I better read range="A6:D6" to obtain the INDICATOR NAME
# on each tab.

my_file_path <- here("data_demography","EUROSTAT_demo_gind_custom_1960_2025.xlsx")

read_excel(
  file.path(here("data_demography","EUROSTAT_demo_gind_custom_1960_2025.xlsx")),
  sheet = "Sheet 1",
  range = "A6:D6",col_names = FALSE
  )

# 2.3 Create a table to decide which tab to obtain using {purr}
#  {purr} Functions: set_names() : Creates a named vector each item named after itself
# we have loaded purrr using pacman (similar to library(purrr))
tab_names <- excel_sheets(file_path)
my_file_path <- here("data_demography","EUROSTAT_demo_gind_custom_1960_2025.xlsx")

combined_df <- tab_names |> 
  set_names() |> 
  map(~ read_excel(path = my_file_path, sheet = .x, range = "A6:D6", col_names = FALSE) 
)
names(combined_df)

# 2.3.1 Finally I can present all indicators into a single table
# combined_df |>: Takes your existing named list of data frames (created by map()) and passes it forward using R's native pipe operator (|>).
# list_rbind(): A purrr function that takes every individual table inside that list and glues them together row-by-row (vertically) into one unified tibble/data frame.
# names_to = "source_sheet": Creates a new column named source_sheet and fills it with the name of the list element (the Excel tab name from set_names()) for each respective row.

combined_df_table <- combined_df |> 
  list_rbind(names_to = "source_sheet")

# Putting together all the required code using {purrr}
# NOW I CAN OBTAIN AT A GLANCE WITCH TAB INCLUDES THE INDICATOR I AM INTERESTED IN IMPORTING 
combined_df_metrics <- tab_names |> 
  set_names() |>  # Running tab_names %>% set_names() creates a named vector where each item is named after itself:
  map(~ read_excel(path = my_file_path, sheet = .x, range = "A6:D6", col_names = FALSE) 
  ) |> 
  list_rbind(names_to = "source_sheet")


# 2.4 Extract the sheet names that correspond to the indicators I want to plot
# Getting the specific indicator on each tab from column 4 of combined_df_metrics dataframe
combined_df_metrics[4]

# 2.4.1 Extract relevant indicators

# Net migration data from tab called "Net migration plus statistical adjustment"
target_sheets_NET_MIGRATION <- combined_df_metrics |> 
  filter(...3 == "Net migration plus statistical adjustment") |> 
  pull(source_sheet) # I extract from source_sheet metric just the column where metric equals to "Net migration plus statistical adjustment"

# Natural change of population data data from tab called "Natural change of population "
target_sheets_NATURAL_CHANGE <- combined_df_metrics |> 
  filter(...3 == "Natural change of population") |> 
  pull(source_sheet) 


# 3. Read the full data from only the matching tabs
# 3.1 Net migration - indicator
final_data_NET_MIGRATION <- target_sheets_NET_MIGRATION |> 
  set_names() |> 
  map(~ read_excel(
    path = my_file_path, 
    sheet = .x
  )) |> 
  list_rbind(names_to = "source_sheet")

# 3.2 Natural change of population - indicator
final_data_NATURAL_CHANGE <- target_sheets_NATURAL_CHANGE |> 
  set_names() |> 
  map(~ read_excel(
    path = my_file_path, 
    sheet = .x
  )) |> 
  list_rbind(names_to = "source_sheet")


# Then I only need to cleanse previous two datasets and wrap all previous steps into a function