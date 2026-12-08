
##
###Load packages_clear an R onjective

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
  lubridate,  #helps with formating dates
  stringr,     #helps with removing spaces in dates
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer     # export formatted tables to Word
)



##import data set

census_data <- read_csv(file ="Data/01_census_data.csv")
mfs_data <- read_csv(file ="Data/02_data.csv")
sput_elig_data <- read_csv(file ="Data/03_sputum_eligible_data.csv")
sput_results_data <- read_csv(file ="Data/04_sputum_results_long.csv")


####clean names_ make the all small letters
clean_name |> 
census_raw <- read_csv(file ="Data/01_census_data.csv")

clean_names |> 
mfs_raw <- read_csv(file ="Data/02_data.csv")

clean_names |> 
sput_elig_raw <- read_csv(file ="Data/03_sputum_eligible_data.csv")

clean_names |> 
sput_results_raw <- read_csv(file ="Data/04_sputum_results_long.csv")



###JOINTS POINTS
##points good way way of working accross data sets. before joints think about how data is structured. censuus data, every data is an encounter with the particiant in the field.Use penand paper to help you undersand the structure of the dat

##1census joined to MFS
##left joint

census_mfs <- census_raw |> 
  left_join(mfs_raw,
            by= "pin")


##2An additional left joint built from census_mfs

###2combinding census and mfs data with sputum  ELIGIBLE data
census_mfs_spurelig<- census_mfs |> left-join(sput_elig_raw)


###3combine census AND mfs AND sput_elig WITH  the results


##SPUTUTM RESULTS DATA IS LONG FROMAT, SO WE HAVE TO CONERT IT TO WIDE FORMAT

##PIVOTIng is how to convert to wide format after combining all the data sets

sput_results_wide<- sput_results_raw |> pivot_wider(id_cols=pin,
                                                names_from=sputum_sample,
                                                values_from=-c(pin, spututm_sample))



##what if you want the sputum sample and pin to be in from ad not at the back 
sput_results_wide2<- sput_results_raw |> pivot_wider(id_cols=pin,
                                                    names_from=sputum_sample,
                                                    values_from=-c(pin, spututm_sample), 
                                                    names_glue="{sputum_sample}_{.value}")



###clean names

sput_results_wide<- sput_results_raw |> pivot_wider(id_cols=pin,
                                                    names_from=sputum_sample,
                                                    values_from=-c(pin, spututm_sample), 
                                                    names_glue="{sputum_sample}_{.value}") |> 
  clean_names()




#Now we are combining with results after conversions
combined_data<- census_mfs_sputelig |> 
  left-join(sput_results_wide2,
            by= "pin")



###Explore the whole data set
glimpse(combine_data)
slicehead(combined_data)
dim(combined_data)
names(combined_data)


###short way of combining the data
combined_data <-census_raw |> 
  left_join(mfs_raw, by="pin")


#####check what failed
#check what failed
combined_data |>  
  filter(!is.na(census_date),is.na(census_date_clean)) |>  
  select(pin,census_date)



##STANDARDISE THE DATA

standardised_data1<-combined_data |> 
  mutate







###different way of recreating the variables
across(
  c(symp_cough, symp_fever,symp_chestpain,symp_nightsweat,
    symp_weightlost),
  ~factor(.x,levels=c(1, 2), labels = c("Yes", "No"))
)

##Sample appearance
across(
  c(s1_gxp_sample_appearance, s2_gxp_sample_appearance ),
  ~factor(.x,levels=c(1, 2, 3, 4, 5, 8), labels = c("mucoid", "salivary", "watery",
                                                    "bloody", "contains visible particles", 
                                                    "other"))
)




#Changing the formant of the date




##Coding using STANDARDISED DATA SET

monitoring_indicators<-standardised_data |> 
mutate(
  #0]enumerated
  enumerated="Yes"
)









as_date_20774

glimpse(c)

##4) COMBINED DATA SETS

##-


##steps to consider in process of data manamenet 


####1)Laod the require packages for this session


###2) Create working files


###3) import data sets

###4) Create one combined dataset



##5) Standardise variables

###6) Define Derived Monitoring indicators

##7) Calculate process and epi indicators

##8) identify records breaking the expected process

##9) Export records to resolve

##10) Produce summary indicators





