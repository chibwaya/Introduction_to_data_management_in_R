#practical
#1. Before you start
#Assume you have already imported and cleaned the variable names in the census dataset. The examples below use the object name census_data.

#loading libraries
library (janitor)
library(tidyverse)

census_data <- read.csv(file= "Data/01_census_data.csv")


census_data_mini <-  census_data |> clean_names()

View(census_data_mini)

#Useful variables for this exercise include 
#census_age, census_sex, census_consent and census_assent.
census_data_mini |> 
  select(
  census_age, census_sex, census_consent, census_assent) 


# 2. Create simple indicator variables
# First create logical variables that answer simple yes/no questions for each participant. In R, these are stored as TRUE or FALSE.
census_data_mini <- census_data_mini |>
  mutate(
  #sex
  male= census_sex== 1,female = census_sex== 2,
  #age
  age_15_17 = between(census_age, 15, 17),
  adult = census_age >= 18,
  # Consent / assent
  consented = census_consent == 1,
  assented = census_assent == 1
)
glimpse(census_data_mini)

# 3. Indicator 1: How many people were enumerated?
#   The simplest monitoring indicator is a count of records. Inside summarise(), n() returns the number of rows.
census_data_mini |> 
  summarise(
    enumerated = n ()
  )
# What does one row in the dataset represent? participants
#Why does n() answer this question? 
#because it n counts the number of rows excepte the header = number of participants

# 4. Indicator 2: How many were male and female?
#   Logical values behave like 1 and 0 when summed: TRUE contributes 1 and FALSE contributes 0.

 census_data_mini |>
  summarise(
    male = sum(male, na.rm = TRUE),
    female = sum(female, na.rm = TRUE)
  )

# An alternative is count(), which is convenient when you simply want the number of observations in each category.
 census_data_mini |>
   count(census_sex)
 
 #5. Indicator 3: What percentage were male?
  # For a logical variable, mean() gives the proportion that are TRUE. Multiplying by 100 gives a percentage.
 census_data_mini |>
   summarise(
     enumerated = n(),
     males = sum(male, na.rm = TRUE),
     percentage_male = 100 * mean(male, na.rm = TRUE)
   )
 

 census_data_mini |>
   summarise(
     enumerated = n(),
     females = sum(female, na.rm = TRUE),
     percentage_female = 100 * mean(female, na.rm = TRUE)
   )

 #6. Indicator 4: What percentage consented?
   #Now apply the same logic to a study-process indicator.
 
 census_data |>
   summarise(
     enumerated = n(),
     consented = sum(consented, na.rm = TRUE),
     percentage_consented = 100 * mean(consented, na.rm = TRUE)
   )
     
  