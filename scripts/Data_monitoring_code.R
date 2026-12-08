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
  officer,# export formatted tables to Word
  dplyr,)

#create folders 

if (!dir.exists ("Data")) dir.create ("Data")
if (!dir.exists ("scripts")) dir.create ("scripts")
if (!dir.exists ("outputs")) dir.create ("outputs")

census_data <- read.csv(file= "Data/01_census_data.csv",
                        header = T,
                        sep = ",")
census_data <- read.csv(file= "Data/01_census_data.csv")

#explore the structure of the data

dim(census_data)
class(census_data)
str(census_data)
names (census_data)
glimpse(census_data)
tail(census_data)
slice_min(census_data,census_data$Census_Age )

#rename using Tidyverse
names (census_data)
census_data1 <-  census_data |> rename(
   age = Census_Age ,
   date = Census_date ,
   community_code = PIN_Community_code,
   zone = Census_zone_number ,
   consent= Census_Consent ,
   assent = Census_Assent ,
   sex = Census_Sex ,
   block = Census_block_number ,
)

names (census_data)
View(census_data1)
library(janitor)

#use janitor package to clean names 
census_data2  <-  census_data |> clean_names()
View(census_data2)

#using mutate function & case_when function 
census_data2 <-  census_data2 |> 
  mutate(
    census_age_grp = 
      case_when(census_age<= 15~ "<15",
                census_age>= 15 & census_age<= 17 ~ "15-17",
                census_age>= 18 & census_age<= 24 ~ "18-14",
                census_age>= 25 & census_age<= 29 ~ "25-29",
                census_age>= 30 & census_age<= 39 ~ "30-39",
                census_age>= 40 & census_age<= 49 ~ "40-49",
                census_age>= 50 & census_age<= 59 ~ "50-59",
                census_age>= 60 ~ "60+"  )
  )

#select shows rows and columns selected
  census_data2 |> 
    select( pin, census_age, census_sex, census_age_grp)
  
#select everything apart from "pin"
  census_data2 |> 
    select( -pin)

  #select everything apart from "pin" & "pin_community_code
  census_data2 |> 
    select( -pin, -pin_community_code)

  census_data2 |> 
    select [-c(pin, pin_community_code)]
  
  census_data2 |> 
    select [c(-pin, -pin_community_code)]
  
  #summarize 
  census_data2 |> 
    summarise(mean_age =  mean(census_age),
               min_age = min(census_age),
              max_age = max (census_age))
              #age_quantile = quantile(census_age)), works in Base r 
  
  #group_by & summarise
  census_data2 |> 
    group_by(census_sex, pin_community_code) |> 
    summarise(mean_age= mean(census_age),
              min_age = min(census_age),
              max_age = max (census_age)
              )
  
  
  #count
  census_data2 |> 
    count(census_consent)
  
  census_data2 |> 
    count(census_age)

  census_data2 |> 
    count(census_age, census_sex)  

  #filter
  census_data2 |> 
    filter(census_age >= 15) |> 
             count(census_sex)
          
    
    
    
    
