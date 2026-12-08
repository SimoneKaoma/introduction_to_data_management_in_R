
# clear any R object

rm(list = ls())

# ============================================================================
# 1. LOAD REQUIRED PACKAGES
# ============================================================================

# Install and load packages used during the training
pacman::p_load(
  here,        # manage file paths relative to the project
  tidyverse,   # data manipulation and visualization
  janitor,     # clean variable names
  readxl,      # import Excel files
  haven,       # import Stata files
  lubridate,   # work with dates and times
  stringr,     # string/text manipulation
  writexl,     # export Excel files
  flextable,   # formatted tables
  officer,     # export tables to Word
  dplyr,       # data manipulation
  sf,          # spatial data
  sp,          # older spatial data classes
  S7,          # object-oriented system
  shiny,       # dashboards
  labelled     # variable labels
)


# ============================================================================
# 2. CREATE WORKING FILES AND FOLDERS
# ============================================================================

#create main folders
if (!dir.exists ("Data")) dir.create ("Data")
if (!dir.exists ("Script")) dir.create ("Script")
if (!dir.exists ("Output")) dir.create ("Output")
if (!dir.exists ("Output/follow_up")) dir.create ("Output/follow_up")

# ============================================================================
# 3. IMPORT SOURCE DATASETS
# ============================================================================

#Reads in CSV file
census_raw <- read_csv("C:/intro_to_datamanagement/Data/01_census_data.csv") |> 
  clean_names()
mfs_raw <- read_csv("C:/intro_to_datamanagement/Data/02_mfs_data.csv") |> 
  clean_names()
sput_elig_raw <- read_csv("C:/intro_to_datamanagement/Data/03_sputum_eligible_data.csv") |> 
  clean_names()
sput_results_raw <- read_csv("C:/intro_to_datamanagement/Data/04_sputum_results_long.csv") |> 
  clean_names()

# ============================================================================
# 4. CREATE A COMBINED ANALYTICAL DATASET
# ============================================================================

#step 1: census + mfs
census_mfs <- census_raw |> 
  left_join(mfs_raw,
            by = "pin")

#step 2: (census + mfs) + sput_elig
census_mfs_sputelig <- census_mfs |>  
  left_join (sput_elig_raw,
             by = "pin")

#step 3: (census + mfs+sput_elig) + results
#the sputum results data is long format so we 
# have to convert first to wide format

?pivot_wider

sputum_results_wide <- sput_results_raw |> 
  pivot_wider(id_cols = pin, 
              names_from = sputum_sample,
              values_from = -c(pin, sputum_sample))

#what if 
sputum_results_wide2 <- sput_results_raw |> 
  pivot_wider(id_cols = pin, 
              names_from = sputum_sample,
              values_from = -c(pin, sputum_sample),
              names_glue = "{sputum_sample}_{.value}"
              ) |> 
  
  clean_names()

#step 4: (census + mfs + sput_elig) + sputum_results

combined_data <- census_mfs_sputelig |> 
  left_join(sputum_results_wide2,
                by = "pin")

glimpse(combined_data)

# what would be more efficient way of doing this?
# Remember using the tidyverse pipeline, we can combine all
# this into one code
# using data:

      #census_raw
      #mfs_raw
      #sput_elig_raw
      #sputum_results_wide2

#sputum_results_wide2 <- sput_results_raw |> 
 # pivot_wider(id_cols = pin, 
             # names_from = sputum_sample,
             # values_from = -c(pin, sputum_sample),
             # names_glue = "{sputum_sample}_{.value}"
             #  ) |> 
   #clean_names()


#combined_data <- census_raw |> 
  #left_join(mfs_raw, by "pin") |> 
  #left_join(sput_elig_raw, by "pin") |> 
  #left_join(sputum_results_wide2, by "pin") 


# ============================================================================
# 5. STANDARDIZE VARIABLES
# ============================================================================

   standardised_data  <- combined_data |> 
   mutate (
     
     # 1. creating age categories
     
     case_when(census_age <15 ~ "< 15",
               census_age >=15 & census_age <=17 ~ "15-17" ,
               census_age >=18 & census_age <=24 ~ "18-24" ,
               census_age >=25 & census_age <=29 ~ "25-29" ,
               census_age >=30 & census_age <=39 ~ "30-39" ,
               census_age >=40 & census_age <=49 ~ "40-49" ,
               census_age >=50 & census_age <=59 ~ "50-59" ,
               census_age >=60 ~ "60+" ,
               TRUE ~ NA_character_
     ), 
     
     # 2. census_sex
     census_sex = factor (census_sex, levels = c(1,2),
                          labels = c( "Male", "Female")),
     
     
     # 3. census eligibility
     
     census_eligible = factor (census_eligible, levels = c(1,2),
                               labels = c( "Yes", "No")),
     
     #4. census invited
     
     census_invited = factor (census_invited, levels = c(1,2),
                              labels = c( "Yes", "No")),
     #5 census consent
     
     census_consent = factor (census_consent, levels = c(1,2, 3),
                              labels = c( "Yes", "Not at home during enumeration", "Refused to participate")),
     
     #6 census assent
     
     census_assent = factor (census_assent, levels = c(1,2, 3),
                             labels = c( "Yes", "Not at home during enumeration", "Refused to participate")),                                                                                                                                  
     #7 receptionin consent
     
     reception_in_consent = factor(reception_in_consent,levels = c(1, 2),
                                   labels = c("Yes", "No")),
     
     #8 sputum eligible status
     
     Sputum_eligible_status = factor (sputum_eligible_status,levels = c(1,2,8),
                                      labels = c( "Sputum eligible", "Not sputum eligible", " Pending")), 
     
   )  
   

# ============================================================================
# 6. DEFINE DERIVED MONITORING INDICATORS
# ============================================================================
 # Before we define these, lets define participant pathway indicators,
 # This is the discussion we did during the other day
 
 monitoring_indicators <- standardised_data |> 
   mutate(
     #1] enumerated	
     enumerated = TRUE,
     #2] eligible
     eligible = census_eligible =="Yes",
     #2] invited
     invited = census_invited =="Yes",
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
     
     #] screened for TB symptoms and or had cxr done
     symp_cxr_done = cxr_field_done ==TRUE |  screened == TRUE ,
     
     #7] sputum eligible 
     sputum_eligible = sputum_eligible_status == "Sputum eligible",
     
     #9] container given
     s1_container_given = s1_sputum_container_given == "Yes",
     s2_container_given = s2_sputum_container_given == "Yes",
     
     #10] sample provided
     s1_sample_provided = s1_sputum_field_done == "Sample provided",
     s2_sample_provided = s2_sputum_field_done == "Sample provided",
     
     #11.1] volume recorded	
     s1_volume_recorded = !is.na(s1_gxp_sample_volume),
     s2_volume_recorded = !is.na(s2_gxp_sample_volume),
     
     #11.2]appearance recorded	
     s1_appearance_recorded = !is.na(s1_gxp_sample_appearance),
     s2_appearance_recorded = !is.na(s2_gxp_sample_appearance),
     
     #11.3] appearance and or volume recorded	
     s1_app_vol_recorded = s1_gxp_sample_volume==TRUE | s1_gxp_sample_appearance==TRUE ,
     s2_app_vol_recorded = s2_gxp_sample_volume==TRUE | s2_gxp_sample_appearance==TRUE ,
     
     #11.4] volume okay	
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
 monitoring_indicators_output <- monitoring_indicators |> 
   summarise(
     #1] Enumerated
     #---------------
     #Numerator
     enumerated_num = sum(enumerated, na.rm = TRUE),
     #Denominator
     enumerated_deno = sum(enumerated, na.rm = TRUE),
     #percentage
     enumerated_pct = 100 * enumerated_num / enumerated_deno,
     
     #2] Invited
     #---------------
     #Numerator
     invited_num = sum(invited, na.rm = TRUE),
     #Denominator
     invited_deno = sum(eligible, na.rm = TRUE),
     #percentage
     invited_pct = 100 * invited_num / invited_deno,
     
     #3] attended reception
     #----------------------
     #Numerator
     attended_num = sum(attended, na.rm = TRUE),
     #Denominator
     attended_deno = sum(invited, na.rm = TRUE),
     #percentage
     attended_pct = 100 * attended_num / attended_deno,
     
     #2] consented
     #------------
     #Numerator
     consented_num = sum(consented, na.rm = TRUE),
     #Denominator
     consented_deno = sum(attended, na.rm = TRUE),
     #percentage
     consented_pct = 100 * consented_num / consented_deno,
     
     # screened for TB symptoms
     #----------------------------
     #Numerator
     screened_num = sum(screened, na.rm = TRUE),
     #Denominator
     screened_deno = sum(consented, na.rm = TRUE),
     #percentage
     screened_pct = 100 * screened_num / screened_deno,
     
     # cxr done
     #----------------------------
     #Numerator
     cxr_done_num = sum(cxr_field_done, na.rm = TRUE),
     #Denominator
     cxr_done_deno = sum(consented, na.rm = TRUE),
     #percentage
     cxr_done_pct = 100 * cxr_done_num / cxr_done_deno,
     
     # sputum eligible among those who had cxr done 
     # and or screened for TB symptoms
     #---------------------------------------------
     #Numerator
     sputum_elig_num1 = sum(sputum_eligible, na.rm = TRUE),
     #Denominator
     sputum_elig_deno1 = sum(symp_cxr_done, na.rm = TRUE),
     #percentage
     sputum_elig_pct1 = 100 * sputum_elig_num1 / sputum_elig_deno1,
     
     # sputum eligible among those who consented
     #---------------------------------------
     #Numerator
     sputum_elig_num2 = sum(sputum_eligible, na.rm = TRUE),
     #Denominator
     sputum_elig_deno2 = sum(consented, na.rm = TRUE),
     #percentage
     sputum_elig_pct2 = 100 * sputum_elig_num2 / sputum_elig_deno2,
     
     # container given
     #----------------------------
     # S1]
     #Numerator
     container_given_num1 = sum(s1_container_given, na.rm = TRUE),
     #Denominator
     container_given_deno1 = sum(sputum_eligible, na.rm = TRUE),
     #percentage
     container_given_pct1 = 100 * container_given_num1 /container_given_deno1,
     
     # S2]
     #Numerator
     container_given_num2 = sum(s2_container_given, na.rm = TRUE),
     #Denominator
     container_given_deno2 = sum(sputum_eligible, na.rm = TRUE),
     #percentage
     container_given_pct2 = 100 * container_given_num2 /container_given_deno2,
     
     # sample provided
     #----------------------------
     # S1]
     #Numerator
     sample_provided_num1 = sum(s1_sample_provided, na.rm = TRUE),
     #Denominator
     sample_provided_deno1 = sum(s1_container_given, na.rm = TRUE),
     #percentage
     sample_provided_pct1 = 100 * sample_provided_num1 /sample_provided_deno1,
     
     # S2]
     #Numerator
     sample_provided_num2 = sum(s2_sample_provided, na.rm = TRUE),
     #Denominator
     sample_provided_deno2 = sum(s2_container_given, na.rm = TRUE),
     #percentage
     sample_provided_pct2 = 100 * sample_provided_num2 /sample_provided_deno2,
     
     # volume and or appearance recorded
     #----------------------------------
     # S1]
     #Numerator
     vol_app_recorded_num1 = sum(s1_app_vol_recorded, na.rm = TRUE),
     #Denominator
     vol_app_recorded_deno1 = sum(s1_sample_provided, na.rm = TRUE),
     #percentage
     vol_app_recorded_pct1 = 100 * vol_app_recorded_num1 /vol_app_recorded_deno1,
     
     # S2]
     #Numerator
     vol_app_recorded_num2 = sum(s2_app_vol_recorded, na.rm = TRUE),
     #Denominator
     vol_app_recorded_deno2 = sum(s2_sample_provided, na.rm = TRUE),
     #percentage
     vol_app_recorded_pct2 = 100 * vol_app_recorded_num2 /vol_app_recorded_deno2,
     
     # gxp processed
     #----------------------------
     # S1]
     #Numerator
     gxp_processed_num1 = sum(s1_gxp_processed, na.rm = TRUE),
     #Denominator
     gxp_processed_deno1 = sum(s1_sample_provided, na.rm = TRUE),
     #percentage
     gxp_processed_pct1 = 100 * gxp_processed_num1 /gxp_processed_deno1,
     
     # S2]
     #Numerator
     gxp_processed_num2 = sum(s2_gxp_processed, na.rm = TRUE),
     #Denominator
     gxp_processed_deno2 = sum(s2_sample_provided, na.rm = TRUE),
     #percentage
     gxp_processed_pct2 = 100 * gxp_processed_num2 /gxp_processed_deno2,
     
     # result recorded
     #----------------------------
     # S1]
     #Numerator
     result_recorded_num1 = sum(s1_result_recorded, na.rm = TRUE),
     #Denominator
     result_recorded_deno1 = sum(s1_gxp_processed, na.rm = TRUE),
     #percentage
     gxp_result_recorded_pct1 = 100 * result_recorded_num1 /result_recorded_deno1,
     
     # S2]
     #Numerator
     result_recorded_num2 = sum(s2_result_recorded, na.rm = TRUE),
     #Denominator
     result_recorded_deno2 = sum(s2_gxp_processed, na.rm = TRUE),
     #percentage
     gxp_result_recorded_pct2 = 100 * result_recorded_num2 /result_recorded_deno2,
     
   )
 
 #The out put is a row that we need to use pivot_longer to convert it to wide
 monitoring_indicators_output
 
 final_table <- monitoring_indicators_output |> 
   # 1. Stack all 54 columns into two columns: name and value
   pivot_longer(
     cols = everything(),
     names_to = "name",
     values_to = "value"
   ) |> 
   
   # 2. Label each row by its type (num, deno, pct) and group every 3 rows together
   mutate(
     type = rep(c("num", "deno", "pct"), times = 18),
     row_group = rep(1:18, each = 3),
     indicator = str_remove(name, "_(num|deno|pct).*")
   ) |> 
   
   # 3. Spread num, deno, and pct into side-by-side columns
   select(row_group, indicator, type, value) |> 
   pivot_wider(
     names_from = type,
     values_from = value
   ) |> 
   select(-row_group)
 
 final_table
 
 
# ============================================================================
# 8. IDENTIFY RECORDS BREAKING EXPECTED PROCESS FLOWS
# ============================================================================
# Functions ( select and filter)
 
 #1 Eligible but not invited
 
 # Include, community, census_block, date, RA,comment
 eligible_not_invited <- monitoring_indicators |> 
   filter(eligible == 1 & invited!=1) |>
   select(census_date, pin_community_code,
          census_block_number, census_sex) |>
   mutate(
     add_a_reason_here = " "
   )
 
 #2 consented( or show up at MFS) but were not screened
 #community, census_block, date, consent,
 
 consented_not_screened <- monitoring_indicators |> 
   filter(consented == 1 & screened!=1) |> 
   select(census_date, pin_community_code,
          census_block_number, census_sex, census_consent) |>
   mutate(
     add_a_reason_here = " "
         ) 
 
 #3 Sputum eligible but did not provide sputum
 sputum_elig_not_provided <- monitoring_indicators |> 
   filter ((sputum_eligible==1 & s1_sample_provide!=1) |> 
          (sputum_eligible==1 & s2_sample_provide!=1)) |> 
   select(reception_in_date, pin_community_code, census_sex,
          s1_sputum_container_given, s1_sputum_field_done,
          s2_sputum_container_given, s2_sputum_field_done) |>
   mutate(
     add_a_reason_here = " "
   ) 
 
 
 #4 sputum not recieved
 
 
 #5 Quality of the sputum not optimum
 

# ============================================================================
# 9. EXPORT RECORDS REQUIRING RESOLUTION
# ============================================================================
#1 Eligible but not invited
 write_xlsx (eligible_not_invited,
            "Outputs/follow_up/Eligible_but_not_invited.xlsx"
            ) 
 
# ============================================================================
# 10. PRODUCE SUMMARY INDICATORS AND REPORTS
# ============================================================================
 
 
 
 
 
 