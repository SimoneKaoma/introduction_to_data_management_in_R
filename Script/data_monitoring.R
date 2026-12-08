# =============================================================================
# INSTALL AND LOAD PACKAGES FOR THE R TRAINING
# =============================================================================
# We will use p_load() from the pacman package.
# p_load() installs a package if it is not already installed,
# and loads it if it is already available.

# Ensure the pacman package is installed
if (!require("pacman")) install.packages("pacman")

# Install and load packages used during the training
pacman::p_load(
  here,       # helps manage file paths relative to the R project
  tidyverse,  # data manipulation, tidying, visualisation and reading .csv files
  janitor,    # cleaning variable names and simple tabulations
  readxl,     # importing Excel .xls and .xlsx files
  haven,      # importing Stata .dta files
  lubridate,  # working with dates and times
  sf,         # modern spatial data objects
  sp,         # older S4 spatial data objects
  S7,         # newer R object-oriented system
  shiny,       # building interactive dashboards
  here,
  tidyverse,
  janitor,
  readxl,
  haven,
  lubridate,
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer     # export formatted tables to Word
)


#create main folders
if (!dir.exists ("Data")) dir.create ("Data")
if (!dir.exists ("Script")) dir.create ("Script")
if (!dir.exists ("Output")) dir.create ("Output")


#Reads in CSV file
census_data <- read_csv("C:/intro_to_datamanagement/Data/01_census_data.csv")

#Explore the structures of the data 

dim(census_data)
str(census_data)
class(census_data)
names(census_data)
glimpse(census_data)
slice_head(census_data, n = 10)
slice_tail(census_data, n = 10)
slice_min


library(dplyr)

# Renaming variables
census_data <-
  
  rename ( date = Census_data <-
          community_code = PIN_Community_code,
          zone =  Census_zone_number,
          block = Census_block_number,
          age = Census_Age,
          sex =  Census_Sex,
          consent =  Census_Consent,
          aseent =  Census_Assent
  )
     

# assign into the object

census_data_2 |> 
  
  rename ( date = census_date,
           community_code = PIN_Community_code,
           zone =  Census_zone_number,
           block = Census_block_number,
           age = Census_Age,
           sex =  Census_Sex,
           consent =  Census_Consent,
           aseent =  Census_Assent
  )


#use janitor package instead



census_data3 <- census_data3 |>
  janitor::clean_names() |>
  mutate(
    census_age_grp = case_when(
      between(census_age, 15, 17) ~ "15–17",
      between(census_age, 18, 24) ~ "18–24",
      between(census_age, 25, 29) ~ "25–29",
      between(census_age, 30, 39) ~ "30–39",
      between(census_age, 40, 49) ~ "40–49",
      between(census_age, 50, 59) ~ "50–59",
      census_age >= 60           ~ "60+",
      
    )
  )

# Select variables
census_data3 |>
  select(pin, census_age, census_sex)

# Exclude both ID columns
census_data3 |>
  select(-pin, -pin_community_code)

# Select only the ID columns
census_data3 |>
  select(pin, pin_community_code)

# Summarise age overall
census_data3 |>
  summarise(
    mean_age = mean(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE)
  )

# Summarise age by sex
census_data3 |>
  group_by(census_sex) |>
  summarise(
    mean_age = mean(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE),
    .groups = "drop"
  )

# Summarise age by sex and community
census_data3 |>
  group_by(census_sex, pin_community_code) |>
  summarise(
    mean_age = mean(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE),
    .groups = "drop"
  )

# Count everyone by sex
census_data3 |>
  count(census_sex)

# Count everyone by community and sex
census_data3 |>
  count(pin_community_code, census_sex)

# Count eligible people (age 15 or older) by sex
census_data3 |>
  filter(census_age >= 15) |>
  count(census_sex)