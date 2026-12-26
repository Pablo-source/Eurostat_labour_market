# Spain comnponents of population change
# Using Eurostat "demo_gind" table, selecting "CNMIGRAT" and "NATGROW" Indicators

# 1. Restore environment after cloning repo from github
renv::restore()

# 1. Load required libraries
pacman::p_load(readxl, here, dplyr, janitor, lubridate, ggplot2, scales, stats,paletteer)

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

# 2.2 Read in 

data_dir <- here("data_demography")
names(read_excel(file.path(data_dir,"EUROSTAT_demo_gind_custom_1960_2025.xlsx",sheet = "sheet01")))