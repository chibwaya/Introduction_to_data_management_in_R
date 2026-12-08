#Clear any R object

rm(list=ls())


# Install (if needed) and load the packages used during the training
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
  janitor,  #converts names to lower case
  readxl,
  haven,
  lubridate,
  stringr,  #removing spaces in dates
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer,     # export formatted tables to Word
  dplyr, 
  labelled #adding variable labels
)


# Create each folder only if it does not already exist
if (!dir.exists("Data")) dir.create("Data")
if (!dir.exists("scripts")) dir.create("scripts")
if (!dir.exists("outputs")) dir.create("outputs")
if (!dir.exists("outputs/follow_up")) dir.create("outputs/follow_up")
if (!dir.exists("outputs/tables")) dir.create("outputs/tables")
#---------------------------------------------------------------------#
# 3] IMPORT DATASETS
#---------------------------------------------------------------------#


census_raw <- read_csv(
  "Data1/01_census_data.csv") |> 
  clean_names()

mfs_raw <- read_csv(
  "Data1/02_mfs_data.csv")|> 
  clean_names()

sput_elig_raw <- read_csv(
  "Data1/03_sputum_eligible_data.csv")|> 
  clean_names()

sput_res_raw <- read_csv(
  "Data1/04_sputum_results_long.csv")|> 
  clean_names()


#---------------------------------------------------------------------#
# 4] CREATE ONE COMBINED DATASET
#---------------------------------------------------------------------#
#step one: join census + mfs
census_mfs <- census_raw |> 
  left_join(mfs_raw,
            by = "pin")

census_mfs_sput_eli <- census_mfs |> 
  left_join(sput_elig_raw,
            by = "pin")

census_mfs_sput_eli_res <- census_mfs_sput_eli |> 
  left_join(sput_res_raw,
            by = "pin")
names(sput_res_raw)

#step2
#however sputum results data is in long format so we must 
#convert it to a wider format using pivot_wider 
sput_res_wide <-sput_res_raw |> 
pivot_wider(id_cols = pin,
            names_from = sputum_sample,
            values_from = -c(pin, sputum_sample))



#if we want to change the order of names eg s1_hhjs from hhjs_s1  
#we can use a function called names_glue
sput_res_wide2 <-sput_res_raw |> 
  pivot_wider(id_cols = pin,
              names_from = sputum_sample,
              values_from = -c(pin, sputum_sample),
              names_glue = "{sputum_sample}_{.value}") |> 
  clean_names()


#step 3: (census+mfs+sput_elig) + sput res

combined_data <- census_mfs_sput_eli |> 
  left_join(sput_res_wide2,
            by = "pin")
names(combined_data)

glimpse(combined_data)

#---------------------------------------------------------------------#
# 5] STANDARDISE VARIABLES
#---------------------------------------------------------------------#
#the function str_trim removes spaces from the start and end of a string
library(lubridate)
library(stringr)

combined_data <- combined_data |> 
  mutate(
    census_date = str_trim(census_date),
    census_date_clean = parse_date_time(
      census_date, orders = c("dmy", "mdy", "ydm", "dym")
    ) |> 
      as.Date()
  ) |> 
  relocate(census_date_clean, .after = census_date)
 
#check
combined_data |> 
  filter(!is.na(census_date), is.na(census_date_clean)) |> 
  select (pin, census_date)

standardised_data<- combined_data|>
  mutate(
    #enumerated 
    enumerated = "Yes",
    
    census_age_grp = case_when(
      census_age < 15 ~ "<15",
      census_age >= 15 & census_age <= 17 ~ "15 - 17",
      census_age >= 18 & census_age <= 24 ~ "18 - 24",
      census_age >= 25 & census_age <= 29 ~ "25 - 29",
      census_age >= 30 & census_age <= 39 ~ "30 - 39",
      census_age >= 40 & census_age <= 49 ~ "40 - 49",
      census_age >= 50 & census_age <= 59 ~ "50 - 59",
      census_age >= 60 ~ "60+",
      TRUE ~ NA_character_
    ),

#census sex
 census_sex = factor(census_sex, levels = c(1,2),
                    labels = c("Male" , "Female")),
#census eligibility
census_eligible = factor(census_eligible, levels = c(1,2),
                    labels = c("Yes" , "No")),
#census invited
census_invited = factor(census_invited, levels = c(1,2),
                         labels = c("Yes" , "No")),
#census consent
census_consent = factor(census_consent, levels = c(1,2,3),
                         labels = c("Yes" , "Not at home during enumeration","Refused participation")),
#census assent
census_assent = factor(census_assent, levels = c(1,2,3),
                         labels = c("Yes" , "Not at home during enumeration","Refused participation")),
#ReceptionIn consent
reception_in_consent = factor(reception_in_consent, levels = c(1,2),
                        labels = c("Yes" , "No")),
#sputum eligible status
sputum_eligible_status = factor(sputum_eligible_status, levels = c(1,2,8),
                        labels = c("Sputum eligible", "Not sputum eligible", "Pending")),

#using across to standardize similar variables
#TB symptoms 
across (
  c(symp_cough, symp_fever, symp_chestpain, symp_nightsweats, 
    symp_weightlost), 
  ~factor(.x, levels =c(1,2), labels = c("Yes", "No"))),
  
across (
  c(s1_gxp_sample_appearance, s2_gxp_sample_appearance),
~factor(.x,levels = c(1,2,3,4,5,8), 
        labels= c("Mucoid","Salivary", "Watery", "Bloody",
                  "Contains visible food particles","Other" ))
  )
) |> 
  set_variable_labels(
    pin                       = "Participant unique identifier",
    census_age                = "Age in years at census",
    census_sex                = "Sex",
    census_eligible           = "Eligible to participate",
    census_invited            = "Invited to participate",
    census_consent            = "Participant consent",
    census_assent             = "Parental consent/assent",
    reception_in_date          = "Date participant attended reception",
    reception_in_consent       = "Consent recorded at reception",
    sputum_eligible_status    = "Sputum eligibility status",
    s1_sputum_container_given = "S1 container given",
    s1_sputum_field_done      = "S1 sample provided",
    s1_gxp_sample_volume      = "S1 sample volume",
    s1_gxp_sample_appearance  = "S1 sample appearance",
    s1_gxp_test_result_txt    = "S1 GeneXpert result",
    s2_sputum_container_given = "S2 container given",
    s2_sputum_field_done      = "S2 sample provided",
    s2_gxp_sample_volume      = "S2 sample volume",
    s2_gxp_sample_appearance  = "S2 sample appearance",
    s2_gxp_test_result_txt    = "S2 GeneXpert result"
  )
#How to check for duplicates
combined_data$cx

#---------------------------------------------------------------------#
# 6] DEFINE DERIVED MONITORING INDICATORS
#---------------------------------------------------------------------#

#1]enumerated 
# monitoring_indicators <- standardised_data |> 
#   mutate(
#     enumerated = enumerated == "Yes",
#     
#     #2]invited
#     invited = census_invited == "Yes",
#     
#     #attended 
#     attended = reception_in_av_pin == 1,
#     
#     #consented receptiion 
#      consented = reception_in_consent == "Yes",
#   
#   #screened
#   screened = if_any (c(symp_weightlost,symp_nightsweats,
#                symp_chestpain, symp_cough,symp_fever), 
#                ~!is.na(.x)),
#     
#   # cxr done
#     cxr_done = cxr_field_taken.y, cxr_field_taken.x == 1,
#   
#   # sputum eligible among those who had cxr done 
#   sput_eli_cxr = cxr_field_taken.y, cxr_field_taken.x == 1,
#   # sputum eligible among those who consented
#   sput_eli_cons = reception_in_consent == "Yes",
#   # container given
#   cont_given = if
#   # sample provided
#   # volume and appearance recorded
#   # gxp processed
#   # result recorded
#   )

# Before we define these, lets define participant pathway indicators,
# This is the discussion we did during the other day

monitoring_indicators <- standardised_data |>
  mutate(
    #1] enumerated
    enumerated = enumerated=="Yes",
    #2] invited
    invited = census_invited =="Yes",
    #eligible
    eligible = census_eligible == "Yes", 
    #3]Attended reception
    attended = reception_in_av_pin ==1,
    #4] consented
    consented = reception_in_consent == "Yes",
    #5] screened for TB symptoms
    # screened = !is.na(symp_date),
    #I purposefully dropped date so that we can learn a new function
    screened = if_any(c(symp_cough, symp_fever, symp_chestpain,
                        symp_nightsweats, symp_weightlost),
                      ~ !is.na(.x)
    ),
    #6] cxr done
    cxr_field_done = !is.na(cxr_field_date),
    
    #7] sputum eligible
    sputum_eligible = sputum_eligible_status == "Sputum eligible",
    
    #9] container given
    s1_container_given = s1_sputum_container_given == "Yes",
    s2_container_given = s2_sputum_container_given == "Yes",
    
    #10] sample provided
    s1_sample_provided = s1_sputum_field_done == "Sample provided",
    s2_sample_provided = s2_sputum_field_done == "Sample provided",
    
    #11] volume and appearance recorded
    s1_volume_recorded = !is.na(s1_gxp_sample_volume),
    s2_volume_recorded = !is.na(s2_gxp_sample_volume),
    
    #11] volume okay
    s1_volume_ok = s1_gxp_sample_volume >= 1,
    s2_volume_ok = s2_gxp_sample_volume >= 1,
    
    #12] gxp processed
    s1_gxp_processed = !is.na(s1_gxp_test_date),
    s2_gxp_processed = !is.na(s2_gxp_test_date),
    
    #13] result recorded
    s1_result_recorded = !is.na(s1_gxp_test_result_txt),
    s2_result_recorded = !is.na(s2_gxp_test_result_txt)
  )


#---------------------------------------------------------------------#
# 7] CALCULATE PROCESS AND EPI INDICATORS
#---------------------------------------------------------------------#
output <- monitoring_indicators |>
summarise(
  #Enumerated
  enumerated_num = sum(enumerated, na.rm = TRUE),
  eligible_deno = sum (enumerated, na.rm = TRUE),
  pct_enumerated = 100 * enumerated_num / eligible_deno,

  #invited
  invited_num = sum(invited, na.rm = TRUE),
  enumerated_deno = sum (enumerated, na.rm = TRUE),
  pct_invited = 100 * invited_num / enumerated_deno,

  #attended
  attended_num = sum( attended, na.rm = TRUE),
  invited_deno = sum (invited, na.rm = TRUE),
  pct_attended = 100 * attended_num / invited_deno,

  #consented
  consented_num = sum( consented, na.rm = TRUE),
  attended_deno = sum (attended, na.rm = TRUE),
  pct_consented = 100 * consented_num / attended_deno,

  #screened
  screened_num = sum( screened, na.rm = TRUE),
  consented_deno = sum (consented, na.rm = TRUE),
  pct_screened = 100 * screened_num / consented_deno,

  #cxr_done
  cxr_field_done_num = sum( cxr_field_done, na.rm = TRUE),
  consented_deno = sum (consented, na.rm = TRUE),
  pct_cxr_done = 100 *  cxr_field_done_num / consented_deno,

  #sputum_eligible
  sputum_eligible_num = sum( sputum_eligible, na.rm = TRUE),
  consented_deno = sum (consented, na.rm = TRUE),
  pct_sput_elig = 100 *  sputum_eligible_num / consented_deno,

  #container given
  s1_container_given_num = sum(  s1_container_given, na.rm = TRUE),
  sputum_eligible_deno = sum (sputum_eligible, na.rm = TRUE),
  pct_S1_cont_given = 100 *    s1_container_given_num / sputum_eligible_deno,

  s2_container_given_num = sum(  s2_container_given, na.rm = TRUE),
  sputum_eligible_deno = sum (sputum_eligible, na.rm = TRUE),
  pct_s2_cont_given = 100 *    s2_container_given_num / sputum_eligible_deno,

  #sample provided
  s1_sample_provided_num = sum(  s1_sample_provided, na.rm = TRUE),
  s1_container_given_deno = sum ( s1_container_given, na.rm = TRUE),
  pct_S1_sample_provided = 100 *    s1_sample_provided_num / s1_container_given_deno ,

  s2_sample_provided_num = sum(  s2_sample_provided, na.rm = TRUE),
  s2_container_given_deno = sum (s2_container_given, na.rm = TRUE),
  pct_s2_sample_provided = 100 *    s2_sample_provided_num / s2_container_given_deno,

  #11] volume and appearance recorded
  s1_volume_recorded_num = sum(  s1_volume_recorded, na.rm = TRUE),
  s1_sample_provided_deno = sum ( s1_container_given, na.rm = TRUE),
  pct_S1_vol_rec = 100 *    s1_volume_recorded_num / s1_sample_provided_deno ,

  s2_volume_recorded_num = sum(  s2_volume_recorded, na.rm = TRUE),
  s2_sample_provided_deno = sum ( s2_sample_provided, na.rm = TRUE),
  pct_S2_vol_rec = 100 *    s2_volume_recorded_num / s2_sample_provided_deno ,

  #12] gxp processed
  s1_gxp_processed_num = sum(  s1_gxp_processed, na.rm = TRUE),
  s2_sample_provided_deno = sum ( s2_sample_provided, na.rm = TRUE),
  pct_S1_gxp_processed = 100 *    s1_volume_recorded_num / s1_sample_provided_deno ,

  s2_gxp_processed_num = sum(  s1_gxp_processed, na.rm = TRUE),
  s2_sample_provided_deno = sum ( s2_sample_provided, na.rm = TRUE),
  pct_S2_gxp_processed = 100 *    s2_gxp_processed_num / s2_sample_provided_deno ,

  #result recorded
  s1_result_recorded_num = sum(  s1_result_recorded, na.rm = TRUE),
  s1_gxp_processed_deno = sum ( s1_gxp_processed, na.rm = TRUE),
  pct_S1_res_rec = 100 *    s1_gxp_processed_deno / s1_sample_provided_deno ,

  s2_result_recorded_num = sum(  s2_result_recorded, na.rm = TRUE),
  s2_gxp_processed_deno = sum ( s2_gxp_processed, na.rm = TRUE),
  pct_S2_res_rec = 100 *    s2_gxp_processed_deno / s2_sample_provided_deno


)
t(output)

# output <- monitoring_indicators |>
#   summarise(
#     #1] Enumerated
#     #---------------
#     #Numerator
#     enumerated_num = sum(enumerated, na.rm = TRUE),
#     #Denominator
#     enumerated_deno = sum(enumerated, na.rm = TRUE),
#     #percentage
#     pct_enumerated = 100 * enumerated_num / enumerated_deno,
# 
#     #2] Invited
#     #---------------
#     #Numerator
#     invited_num = sum(invited, na.rm = TRUE),
#     #Denominator
#     invited_deno = sum(eligible, na.rm = TRUE),
#     #percentage
#     pct_invited = 100 * invited_num / invited_deno,
# 
#     #3] attended reception
#     #----------------------
#     #Numerator
#     attended_num = sum(attended, na.rm = TRUE),
#     #Denominator
#     attended_deno = sum(invited, na.rm = TRUE),
#     #percentage
#     pct_attended = 100 * attended_num / attended_deno,
# 
#     #2] consented
#     #------------
#     #Numerator
#     consented_num = sum(consented, na.rm = TRUE),
#     #Denominator
#     consented_deno = sum(attended, na.rm = TRUE),
#     #percentage
#     pct_consented = 100 * consented_num / consented_deno,
# 
#     # screened for TB symptoms
#     #----------------------------
#     #Numerator
#     screened_num = sum(screened, na.rm = TRUE),
#     #Denominator
#     screened_deno = sum(consented, na.rm = TRUE),
#     #percentage
#     pct_screened = 100 * screened_num / screened_deno,
# 
#     # cxr done
#     #----------------------------
#     #Numerator
#     cxr_done_num = sum(cxr_field_done, na.rm = TRUE),
#     #Denominator
#     cxr_done_deno = sum(consented, na.rm = TRUE),
#     #percentage
#     pct_cxr_done = 100 * cxr_done_num / cxr_done_deno,
# 
#     # sputum eligible among those who had cxr done
#     # and or screened for TB symptoms
#     #---------------------------------------------
#     #Numerator
#     sputum_elig_num1 = sum(sputum_eligible, na.rm = TRUE),
#     #Denominator
#     sputum_elig_deno1 = sum(symp_cxr_done, na.rm = TRUE),
#     #percentage
#     pct_sputum_elig1 = 100 * sputum_elig_num1 / sputum_elig_deno1,
# 
#     # sputum eligible among those who consented
#     #---------------------------------------
#     #Numerator
#     sputum_elig_num2 = sum(sputum_eligible, na.rm = TRUE),
#     #Denominator
#     sputum_elig_deno2 = sum(consented, na.rm = TRUE),
#     #percentage
#     pct_sputum_elig2 = 100 * sputum_elig_num2 / sputum_elig_deno2,
# 
#     # container given
#     #----------------------------
#     # S1]
#     #Numerator
#     container_given_num1 = sum(s1_container_given, na.rm = TRUE),
#     #Denominator
#     container_given_deno1 = sum(sputum_eligible, na.rm = TRUE),
#     #percentage
#     pct_container_given1 = 100 * container_given_num1 /container_given_deno1,
# 
#     # S2]
#     #Numerator
#     container_given_num2 = sum(s2_container_given, na.rm = TRUE),
#     #Denominator
#     container_given_deno2 = sum(sputum_eligible, na.rm = TRUE),
#     #percentage
#     pct_container_given2 = 100 * container_given_num2 /container_given_deno2,
# 
#     # sample provided
#     #----------------------------
#     # S1]
#     #Numerator
#     sample_provided_num1 = sum(s1_sample_provided, na.rm = TRUE),
#     #Denominator
#     sample_provided_deno1 = sum(s1_container_given, na.rm = TRUE),
#     #percentage
#     pct_sample_provided1 = 100 * sample_provided_num1 /sample_provided_deno1,
# 
#     # S2]
#     #Numerator
#     sample_provided_num2 = sum(s2_sample_provided, na.rm = TRUE),
#     #Denominator
#     sample_provided_deno2 = sum(s2_container_given, na.rm = TRUE),
#     #percentage
#     pct_sample_provided2 = 100 * sample_provided_num2 /sample_provided_deno2,
# 
#     # volume and or appearance recorded
#     #----------------------------------
#     # S1]
#     #Numerator
#     vol_app_recorded_num1 = sum(s1_app_vol_recorded, na.rm = TRUE),
#     #Denominator
#     vol_app_recorded_deno1 = sum(s1_sample_provided, na.rm = TRUE),
#     #percentage
#     pct_vol_app_recorded1 = 100 * vol_app_recorded_num1 /vol_app_recorded_deno1,
# 
#     # S2]
#     #Numerator
#     vol_app_recorded_num2 = sum(s2_app_vol_recorded, na.rm = TRUE),
#     #Denominator
#     vol_app_recorded_deno2 = sum(s2_sample_provided, na.rm = TRUE),
#     #percentage
#     pct_vol_app_recorded2 = 100 * vol_app_recorded_num2 /vol_app_recorded_deno2,
# 
#     # gxp processed
#     #----------------------------
#     # S1]
#     #Numerator
#     gxp_processed_num1 = sum(s1_gxp_processed, na.rm = TRUE),
#     #Denominator
#     gxp_processed_deno1 = sum(s1_sample_provided, na.rm = TRUE),
#     #percentage
#     pct_gxp_processed1 = 100 * gxp_processed_num1 /gxp_processed_deno1,
# 
#     # S2]
#     #Numerator
#     gxp_processed_num2 = sum(s2_gxp_processed, na.rm = TRUE),
#     #Denominator
#     gxp_processed_deno2 = sum(s2_sample_provided, na.rm = TRUE),
#     #percentage
#     pct_gxp_processed2 = 100 * gxp_processed_num2 /gxp_processed_deno2,
# 
#     # result recorded
#     #----------------------------
#     # S1]
#     #Numerator
#     result_recorded_num1 = sum(s1_result_recorded, na.rm = TRUE),
#     #Denominator
#     result_recorded_deno1 = sum(s1_gxp_processed, na.rm = TRUE),
#     #percentage
#     pct_gxp_result_recorded1 = 100 * result_recorded_num1 /result_recorded_deno1,
# 
#     # S2]
#     #Numerator
#     result_recorded_num2 = sum(s2_result_recorded, na.rm = TRUE),
#     #Denominator
#     result_recorded_deno2 = sum(s2_gxp_processed, na.rm = TRUE),
#     #percentage
#     pct_gxp_result_recorded2 = 100 * result_recorded_num2 /result_recorded_deno2,
# 
#   )
#---------------------------------------------------------------------#
# 8] INDETIFY RECORDS BREAKING THE EXPECTED PROCESS
#---------------------------------------------------------------------#
# Functions select and filter
# 1] eligible but not invited
# include community, census_block, census date, RA, comment, household
elig_not_invited <- monitoring_indicators |> 
  filter(eligible==1 & invited!=1) |> 
  select(census_date, pin_community_code, 
         census_block_number, census_sex) |> 
  mutate(
    add_a_reason_here = ""
  )


# 2] consented (or show-up at the MFS) but were not screened 
# community, census_block, date, consent
consented_not_screened <- monitoring_indicators |> 
  filter(consented==1 & screened!=1) |> 
select(reception_in_date, pin_community_code, 
         census_block_number, census_sex) |> 
  mutate(
    add_a_reason_here = ""
  )
# 3] sputum eligible but did not provide sputum 

sputelig_but_no_sput <- monitoring_indicators |> 
  filter((sputum_eligible==1 & s1_sample_provided!=1) |
  (sputum_eligible==1 & s2_sample_provided!=1))|> 
  select(reception_in_date, census_date, pin_community_code, 
         census_block_number, census_sex, s1_sputum_container_given,
         s1_sputum_field_done, s2_sputum_container_given,
         s2_sputum_field_done) |> 
  mutate(
    add_a_reason_here = ""
  )
# 4]Sputum not received 
# 
# 5] Quality of sputum (vol and appearance) not optimum among those 
# that might need repeat samples/tests

#---------------------------------------------------------------------#
# 9] EXPORT RECORDS TO RESOLVE
#---------------------------------------------------------------------#
#1] Eligible but noit invited 
write_xlsx(elig_not_invited,
           "outputs/follow_up/Eligible_but_not_invited.xlsx")

write_xlsx(consented_not_screened,
           "outputs/follow_up/consented_but_not_screened.xlsx")

write_xlsx(sputelig_but_no_sput,
           "outputs/follow_up/sputelig_but_no_sput.xlsx")

#---------------------------------------------------------------------#
# 10] PRODUCE SUMMARY INDICATORS
#---------------------------------------------------------------------#
#create a helping function (to caculate the %)  
prcnt <- function(numerator, denominator) {
  ifelse(
    denominator == 0 | is.na(denominator),
    paste0(numerator, " (NA)"),
    paste0(numerator, " (", round(100 * numerator / denominator, 1), "%)")
  )
}

process_table <- function(data, group_vars = character(0)) {
  data |>
    group_by(across(all_of(group_vars))) |>
    summarise(
      enumerated = n(),
      eligible = sum(eligible, na.rm = TRUE),
      invited = sum(invited, na.rm = TRUE),
      attended_reception = sum(attended, na.rm = TRUE),
      consented = sum(consented, na.rm = TRUE),
      screened = sum(screened, na.rm = TRUE),
      sputum_eligible = sum(sputum_eligible, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      enumerated_out = prcnt(enumerated, enumerated),
      eligible_out = prcnt(eligible, enumerated),
      invited_out = prcnt(invited, eligible),
      attended_reception_out = prcnt(attended_reception, invited),
      consented_out = prcnt(consented, attended_reception),
      screened_out = prcnt(screened, consented),
      sputum_eligible_out = prcnt(sputum_eligible, screened)
    ) |>
    select(
      all_of(group_vars),
      enumerated = enumerated_out,
      eligible = eligible_out,
      invited = invited_out,
      attended_reception = attended_reception_out,
      consented = consented_out,
      screened = screened_out,
      sputum_eligible = sputum_eligible_out
    )
}

#call the function
process_table(monitoring_indicators)
process_table(monitoring_indicators, "pin_community_code")
process_table(monitoring_indicators, "census_sex")
output_table <- process_table(monitoring_indicators, c("pin_community_code","census_sex"))

write_xlsx(output_table, 
           "outputs/tables/Indicators_table_by_community_sex_agegrp.xlsx")
 
 
 
 