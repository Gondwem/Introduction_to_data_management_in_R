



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
  officer,     # export formatted tables to Word
  dplyr
)


#Create main folders
if(!dir.exists("Data")) dir.create("Data")
if(!dir.exists("scripts")) dir.create("scripts")
if(!dir.exists("outputs")) dir.create("outputs")

###Load data using csv from readr package
census_data <- read_csv("Data/01_census_data.csv")


##Exploring data
dim(census_data)
str(census_data)
class(census_data)
names(census_data)
head(census_head)
tail(census_data)

##tudyverse
glimpse(census_data)
slice(census_data, n = 10)##want to see maybe the first 10 rows
slice_head(census_data, n = 10)
slice_tail(census_data, n = 10)
slice_min(census_data, census_data$census_Age) ##those with lowest age 
slice_min(census_data, census_data$census_Age) ##can change variable depnding how you would want it to be renamed 


##Renaming variables 
census_data |> rename(date= census_date, community= PIN_Comunity_code, zone= census_zone_number, block= census_block_number,age= census_Age, sex= census_sex,consent= census_consent, assent= census_assent)

##Renaming data set?
census_data<- census_data |> rename(date=census_date, community=PIN_Comunity_code, zone=census_zone_number, block=census_block_number,age=census_Age, sex=census_sex,consent=census_consent, assent=census_assent)


##use janitor package instead
census_data3<-census_data |> clean_names()
names(census_data3)



###Using mutate + CASE_WHEN FUNCTION- WORKS .......
census_data3 <-census_data3 |> mutate(census_age_grp = case_when
                                      (census_age<15~ "<15",census_age>=15 & census_age<=17~"15-17", census_age>=18 & census_age<=24~"18-24",census_age>=25 & census_age<=29~"25-29", census_age>=30 & census_age<=39~"30-39", census_age>=40 & census_age<=49~"40-49", census_age>=50 & census_age<=59~"50-59", census_age<=60~ "60+"
                                        
                                        ))

##Extract variables

census_data3 |> select (pin, census_age, census_sex)

##Select everything apart from pin
census_data3 |> selct(-pin)

census_data3 |> select(-c(pin,PIN-community_code))
census_data3 |> select(c(-pin,-pin-community_code))

##Summersising the data

census_data3 |> summarise(mean(census_age))

##finding the max and minimum age

census_data3 |> summarise(mean_age=mean(census_age), min_age=min(census_age), max_age=max(census_age))


##finding the quintiles-didnot work during practoise
quantile(census_data3$cesnsus_age)
census_data3 |> summarise(mean_age=mean(census_age), min_age=min(census_age), max_age=max(census_age), age_quintile=quantile(census_age))


####Summarise by sex
census_data3 |> summarise(mean_sex=mean(census_sex), min_sex=min(census_sex), max_asex=max(census_sex))

###summarise by sex and community
census_data3 |> 
  grouped_by(census_sex, pin_community_code |> 
              summarise(mean_age=mean(census_age), 
                        min_age=min(census_age), 
                        max_age=max(census_age)
                        )
  )

                          
####how to count
census_data3 |> count(census_sex)
census_data3 |> count(pin_community_code)
census_data3 |> count(census_sex, pin_community_code)
census_data3 |> count(census_age)



##hOW TO FILTER (SUSBETING THE DAATSET)
census_data3 |> filter(census_age>=15 |> count(census_sex, pin_community_code))


###putting all the functions together
                       