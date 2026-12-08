

#---------------------------------------------------------------------#
# clear any R object
#---------------------------------------------------------------------#
rm(list = ls())

#---------------------------------------------------------------------#
# 1] LOAD THE REQUIRED PACKAGES FOR THIS SESSION
#---------------------------------------------------------------------#
# Install pacman if it is not already installed on the computer
if (!require("pacman")) install.packages("pacman")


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
  janitor,    
  readxl,
  haven,
  lubridate,  # Helps with formating dates
  stringr,    #helps with removing spaces in dates
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer,     # export formatted tables to Word
  dplyr,
  labelled    #adding variable labels
)

#---------------------------------------------------------------------#
# 2] CREATE WORKING FOLDERS
#---------------------------------------------------------------------#
# Create each folder only if it does not already exist
if (!dir.exists("Data")) dir.create("Data")
if (!dir.exists("scripts")) dir.create("scripts")
if (!dir.exists("outputs")) dir.create("outputs")

#---------------------------------------------------------------------#
# 3] IMPORT DATASETS
#---------------------------------------------------------------------#
census_raw <- read_csv("Data/01_census_data.csv") |>
  clean_names()
mfs_raw <- read_csv("Data/02_mfs_data.csv") |>
  clean_names()
sput_elig_raw <- read_csv("Data/03_sputum_eligible_data.csv") |>
  clean_names()
sput_results_raw <- read_csv("Data/04_sputum_results_long.csv") |>
  clean_names()

#---------------------------------------------------------------------#
# 4] CREATE ONE COMBINED DATASET
#---------------------------------------------------------------------#
#step 1 : census + mfs
census_mfs <- census_raw |>
  left_join(mfs_raw,
            by = "pin")

#Step 2: (census + mfs) + sput_elig
census_mfs_sputelig <- census_mfs |>
  left_join(sput_elig_raw,
            by = "pin")

#Step 3: (census + mfs + sput_elig) + results
# The sputum results data is in long format so we
# have to convert first to a wider format
?pivot_wider

sput_results_wide <- sput_results_raw |>
  pivot_wider(id_cols = pin,
              names_from = sputum_sample,
              values_from = -c(pin,sputum_sample))

#Step 4: (census + mfs + sput_elig) +sputum_results
combined_data <- census_mfs_sputelig |>
  left_join(sput_results_wide,
            by = "pin")

# What would be a more efficient way of doing this?
# Rememeber using the tidyverse pipeline, we could combine all
# this into one code
# Using data:
# census_raw
# mfs_raw
# sput_elig_raw and
# sput_results_wide (which is a reshaped version of the sput_results_raw),
# let us call this data sput_results_wide2

#reshape to wide
sput_results_wide2 <- sput_results_raw |>
  pivot_wider(id_cols = pin,
              names_from = sputum_sample,
              values_from = -c(pin,sputum_sample),
              names_glue = "{sputum_sample}_{.value}") |>
  clean_names()

#join
combined_data <- census_raw |>
  left_join(mfs_raw, by = "pin") |>
  left_join(sput_elig_raw, by = "pin") |>
  left_join(sput_results_wide2, by = "pin")

#---------------------------------------------------------------------#
# 5] STANDARDISE VARIABLES
#---------------------------------------------------------------------#
#1] Dealing with dates
combined_data <- combined_data |>
  mutate(
    census_date = str_trim(census_date),
    census_date_clean = parse_date_time(
      census_date,
      orders = c("dmy", "mdy", "ymd")
    ) |>
      as.Date()
  )
#check what failed
combined_data |>  
  filter(!is.na(census_date),is.na(census_date_clean)) |>  
  select(pin,census_date)

# lets standardise the variables now after dealing with the dates

standardised_data <- combined_data %>%
  mutate(
    #1] creating a variable called age group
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
    #2]census sex
    census_sex = factor(census_sex, levels = c(1, 2),
                        labels = c("Male", "Female")),
    
    #3]census eligibility
    census_eligible = factor(census_eligible, levels = c(1, 2),
                             labels = c("Yes", "No")),
    #4]census invited
    census_invited = factor(census_invited, levels = c(1, 2),
                            labels = c("Yes", "No")),
    #5]census consent
    census_consent = factor(census_consent, levels = c(1, 2, 3),
                            labels = c("Yes", "Not at home", "Refused")),
    #6]census assent
    census_assent = factor(census_assent, levels = c(1, 2, 3),
                           labels = c("Yes", "Not at home", "Refused")),
    #7]reception in consent
    reception_in_consent = factor(reception_in_consent, levels = c(1, 2),
                                  labels = c("Yes", "No")),
    
    #8] TB symptoms
    across(
      c(symp_cough, symp_fever, symp_chestpain,
        symp_nightsweats, symp_weightlost),
      ~ factor(.x, levels = c(1, 2), labels = c("Yes", "No"))
    ),
    
    #9] Chest x-ray
    cxr_field_taken = factor(cxr_field_taken.y, levels = c(1, 2),
                             labels = c("Yes", "No")),
    
    #10] Sputum eligiblity status
    sputum_eligible_status = factor(
      sputum_eligible_status,
      levels = c(1, 2, 8),
      labels = c("Sputum eligible", "Not sputum eligible", "Pending")
    ),
    
    #11] Container issued
    across(
      c(s1_sputum_container_given, s2_sputum_container_given),
      ~ factor(.x, levels = c(1, 2), labels = c("Yes", "No"))
    ),
    
    #12] Sputum collected
    across(
      c(s1_sputum_field_done, s2_sputum_field_done),
      ~ factor(.x, levels = c(1, 2, 4),
               labels = c("Sample provided",
                          "Not provided",
                          "Still to be collected"))
    ),
    # 13] Quality of the sample
    across(
      c(s1_gxp_sample_appearance, s2_gxp_sample_appearance),
      ~ factor(.x, levels = c(1, 2, 3, 4, 5, 8),
               labels = c("Mucoid", "Salivary", "Watery",
                          "Bloody", "Visible food particles", "Other"))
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
    reception_in_date         = "Date participant attended reception",
    reception_in_consent      = "Consent recorded at reception",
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


standardised_data<-combined_data |> 
  mutate(
    #0]enumerated
    enumerated="Yes"
  )


#---------------------------------------------------------------------#
# 6] DEFINE DERIVED MONITORING INDICATORS
#---------------------------------------------------------------------#
# Before we define these, lets define participant pathway indicators,
# This is the discussion we did during the other day
# enumerated enumerated

# invited invited enumerated
# attended reception attended reception invited
# consented consented attended reception
# screened for TB symptoms screened consented
# cxr done cxr done consented
# sputum eligible among those who had cxr done and or screened for TB symptoms sputum eligible CXR done | TB symtoms
# sputum eligible among those who consented sputum eligible consented
# container given container given sputum eligible
# sample provided sample provided container given
# volume and appearance recorded volume and appearance recorded sample provided
# gxp processed gxp processed sample provided
# result recorded result recorded gxp processed

monitoring_indicators <- standardised_data |> 
  mutate(
    #1]enumerated
    enumerated= enumerated=="Yes",
    
    #2invited
    invited=census_invited=="Yes",
    
    #3attended
    attended= reception_in_av_pin==1,
    
    #4consented
    consented= reception_in_consent=="Yes",
    
    #5screened to TB symptoms
    ##!not missing then R should give you 1 or ture 
    ###na is misssing but if you add ! the is not missing
    screened= if_any(c(symp_cough, symp_fever, symp_chestpain, 
                       symp_nightsweats, symp_weightlost),
                     ~ !is.na(.x)
  )
   
  
  
  
  ######CODE FROM THOMAS
  
  #---------------------------------------------------------------------#
  # 6] DEFINE DERIVED MONITORING INDICATORS
  #---------------------------------------------------------------------#
  # Before we define these, lets define participant pathway indicators,
  # This is the discussion we did during the other day
  
  monitoring_indicators <- standardised_data |>
    mutate(
      #1] enumerated
      enumerated = enumerated=="Yes",
      
      #Eligible
      eligible=census_eligible=="Yes",
      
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

###na.rm means remove all missing data while i make the sum 
#becasue R does not recognise the missing variables

##1] Enumerated
#numerator
enumerated_num=sum(enumerated, na.rm=TRUE),
#Denminator 
enumerated_deno=sum(eligible, na.rm=TRUE),
#Percentage
pct_enumerated=100* enumerated_num / eligible_deno,

#2]Inivted
#Numerator
invited_num=sum(invited, na.rm=TRUE),
#Denomenator
enumerated_deno=sum(enumerated, na.rm=TRUE),
#Percentage
pct_invited=100* invited_num / enumerated_deno,

#3] Attended reception
#NUMERATOR
attended_num=sum(attended, na.rm=TRUE),
#Denomenator
invited_deno=sum(invited, na.rm=TRUE),
#Percentaages
pct_attended=100*attended_num / invited_deno,

#4] consented
#Numerator
consented_num=sum(consented, na.rm=TRUE),
#Denomenator
attended_deno=sum(attended, na.rm=TRUE),
#Percentages
pct_consented=100*consented_num / attended_deno

#5]Screened for TB symptoms
#Numerator
screened_num=sum(screened, na.rm=TRUE),
#Denomenator
consented_deno=sum(consented, na.rm=TRUE),
#Percentages
pct_screened=100*screened_num / consented_deno

#6]








#---------------------------------------------------------------------#
# 8] INDETIFY RECORDS BREAKING THE EXPECTED PROCESS
#---------------------------------------------------------------------#


#---------------------------------------------------------------------#
# 9] EXPORT RECORDS TO RESOLVE
#---------------------------------------------------------------------#


#---------------------------------------------------------------------#
# 10] PRODUCE SUMMARY INDICATORS
#---------------------------------------------------------------------#