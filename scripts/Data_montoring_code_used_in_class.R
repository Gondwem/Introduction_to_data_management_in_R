# =============================================================================
# R FOR DATA MANAGEMENT TRAINING (Class-session)
# DAY 2: INTRODUCTION TO DATA MANIPULATION WITH dplyr
# =============================================================================

# =============================================================================
# 1. INSTALL AND LOAD PACKAGES
# =============================================================================

# R comes with many useful functions, but additional packages give us
# specialised tools for importing, cleaning, manipulating and exporting data.
#
# We will use p_load() from the pacman package.
# p_load() does two things:
#   1. Installs a package if it is not already installed
#   2. Loads the package so that its functions are available for use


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
  lubridate,
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer,     # export formatted tables to Word
  dplyr
)

# =============================================================================
# 2. CREATE A SIMPLE PROJECT FOLDER STRUCTURE
# =============================================================================

# Keeping files organised makes an analysis easier to reproduce.
#
# We will use:
#   Data/     = raw and working datasets
#   scripts/  = R scripts
#   outputs/  = tables, figures and exported results


# Create each folder only if it does not already exist
if (!dir.exists("Data")) dir.create("Data")
if (!dir.exists("scripts")) dir.create("scripts")
if (!dir.exists("outputs")) dir.create("outputs")


# =============================================================================
# 3. IMPORT THE CENSUS DATA
# =============================================================================

# read_csv() comes from the readr package, which is part of the tidyverse.
#
# Notice that we are NOT using clean_names() yet.
# We first want to see the variable names exactly as they occur in the
# original dataset.

census_data <- read_csv(
  "Data/01_census_data.csv"
)


# =============================================================================
# 4. EXPLORE THE DATA
# =============================================================================

# Before manipulating a dataset, we should first understand its structure.


# glimpse() gives a compact overview of:
#   - number of rows and columns
#   - variable names
#   - variable types
#   - some example values
glimpse(census_data)


# View the first 5 observations
census_data |>
  slice_head(n = 5)


# View the last 5 observations
census_data |>
  slice_tail(n = 5)


# View the 5 observations with the lowest recorded census age
census_data |>
  slice_min(
    order_by = Census_Age,
    n = 5
  )


# =============================================================================
# INTRODUCING SOME KEY dplyr VERBS
# =============================================================================
#
# We will now explore some of the dplyr functions that are commonly used
# for data management.
#
# The main functions covered here are:
#
#   rename()      = rename variables
#   mutate()      = create or modify variables
#   case_when()   = create variables using several conditions
#   select()      = select columns
#   filter()      = select rows
#   summarise()   = calculate summary statistics
#   group_by()    = calculate summaries separately by groups
#   count()       = count observations within categories
#
# =============================================================================


# =============================================================================
# 5. rename()
# =============================================================================

# rename() changes the names of selected variables.
#
# The syntax is:
#
#   new_name = old_name
#
# Here we create a COPY of the data so that the original census_data
# remains unchanged.

census_data1 <- census_data |>
  rename(
    date = Census_date,
    community = PIN_Community_code,
    zone = Census_zone_number,
    block = Census_block_number,
    age = Census_Age,
    sex = Census_Sex,
    consent = Census_Consent,
    assent = Census_Assent
  )


# Examine the new variable names
names(census_data1)


# -----------------------------------------------------------------------------
# DISCUSSION QUESTION
# -----------------------------------------------------------------------------
#
# Is changing Census_date to simply "date" always a good idea?
#
# Imagine that later we join this dataset to another dataset containing:
#
#   mfs_date
#   sputum_date
#   laboratory_date
#
# A variable called "date" would no longer tell us which stage of the study
# the date refers to.
#
# Good variable names should therefore be:
#
#   clear
#   informative
#   consistent
#
# For example:
#
#   census_date
#   census_age
#   census_sex
#
# preserve information about where the variables came from.


# A more informative renaming approach would therefore be:

census_data2 <- census_data |>
  rename(
    census_date = Census_date,
    pin_community_code = PIN_Community_code,
    census_zone_number = Census_zone_number,
    census_block_number = Census_block_number,
    census_age = Census_Age,
    census_sex = Census_Sex,
    census_consent = Census_Consent,
    census_assent = Census_Assent
  )


# But imagine doing this manually for 100 or 500 variables!
#
# We need a more efficient approach.


# =============================================================================
# 6. clean_names()
# =============================================================================

# clean_names() comes from the janitor package.
#
# It automatically converts variable names into a consistent format.
# For example:
#
#   Census_Age            -> census_age
#   PIN_Community_code    -> pin_community_code
#   Census_Consent        -> census_consent
#
# This is particularly useful when working with datasets containing
# many variables.

census_data3 <- census_data |>
  clean_names()


# Check the cleaned variable names
names(census_data3)


# From this point onwards we will work with census_data3.


# =============================================================================
# 7. mutate()
# =============================================================================

# mutate() creates new variables or modifies existing variables.
#
# Here we create two logical variables from census_sex.
#
# A logical variable contains:
#
#   TRUE
#   FALSE
#
# If census_sex == 1, male will be TRUE.
# Otherwise it will be FALSE.

census_data3 <- census_data3 |>
  mutate(
    male = census_sex == 1,
    female = census_sex == 2
  )


# Use glimpse() again to see the new variables added to the dataset
glimpse(census_data3)


# =============================================================================
# 8. mutate() + case_when()
# =============================================================================

# case_when() is useful when we want to create a categorical variable
# using several conditions.
#
# Here we convert the continuous census_age variable into age groups.

census_data3 <- census_data3 |>
  mutate(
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
    )
  )


# Check the newly created age-group variable
census_data3 |>
  count(census_age_grp)


# =============================================================================
# 9. select()
# =============================================================================

# select() chooses COLUMNS from a dataset.
#
# This is particularly useful when a dataset contains many variables
# but we only want to inspect or work with a small subset.


# Here we simply VIEW three variables.
#
# Because we are not using the assignment operator <-,
# census_data3 itself is not changed.

census_data3 |>
  select(
    pin,
    census_age,
    census_sex
  )


# If we wanted to save this smaller dataset, we could assign it to
# a new object:

census_small <- census_data3 |>
  select(
    pin,
    census_age,
    census_sex
  )


# =============================================================================
# 10. filter()
# =============================================================================

# select() selects COLUMNS.
# filter() selects ROWS.
#
# Here we retain participants who:
#
#   census_sex == 1
#
# AND
#
#   census_age >= 15
#
# When multiple conditions are separated by commas inside filter(),
# dplyr treats them as AND conditions.

census_data3 |>
  filter(
    census_sex == 1,
    census_age >= 15
  )


# =============================================================================
# 11. summarise()
# =============================================================================

# summarise() reduces many observations into one or more summary statistics.
#
# For example, here we calculate the mean census age.

census_data3 |>
  summarise(
    mean_age = mean(
      census_age,
      na.rm = TRUE
    )
  )


# na.rm = TRUE tells R to ignore missing values (NA) when calculating
# the mean.


# =============================================================================
# 12. group_by() + summarise()
# =============================================================================

# group_by() tells R to calculate subsequent operations separately
# for each level of one or more variables.
#
# Here we calculate age summaries separately for census_sex == 1
# and census_sex == 2.

census_data3 |>
  group_by(census_sex) |>
  summarise(
    mean_age = mean(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE),
    .groups = "drop"
  )


# Without group_by(), we would obtain ONE mean age for the whole dataset.
#
# With:
#
#   group_by(census_sex)
#
# we obtain a separate summary for each value of census_sex.


# =============================================================================
# 13. WHAT HAPPENS IF A SUMMARY RETURNS MORE THAN ONE VALUE?
# =============================================================================

# quantile() is different from mean(), min() and max().
#
# mean() returns ONE value.
# min() returns ONE value.
# max() returns ONE value.
#
# But quantile() returns several values by default:
#
#   0%
#   25%
#   50%
#   75%
#   100%
#
# Therefore, the following code does not naturally produce one row
# per group.

census_data3 |>
  group_by(census_sex) |>
  summarise(
    mean_age = mean(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE),
   # quantile_age = quantile(census_age, na.rm = TRUE)
  )


# QUESTION:
#
# Why is quantile() different from mean()?
#
# How many values does each function return?


# =============================================================================
# 14. reframe()
# =============================================================================

# reframe() is useful when each group is expected to return MORE THAN ONE row.
#
# Here each sex group will return multiple rows because quantile()
# returns several values.

census_data3 |>
  group_by(census_sex) |>
  reframe(
    mean_age = mean(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE),
    quantile_age = quantile(census_age, na.rm = TRUE)
  )


# IMPORTANT:
#
# Be careful when interpreting this output.
#
# mean_age, min_age and max_age are repeated because quantile_age
# returns five values for each group.
#
# A better approach would usually be to explicitly request the
# quantiles that we want.


# For example:

census_data3 |>
  group_by(census_sex) |>
  summarise(
    mean_age = mean(census_age, na.rm = TRUE),
    q25_age = quantile(census_age, 0.25, na.rm = TRUE),
    median_age = quantile(census_age, 0.50, na.rm = TRUE),
    q75_age = quantile(census_age, 0.75, na.rm = TRUE),
    .groups = "drop"
  )


# =============================================================================
# 15. count()
# =============================================================================

# count() counts the number of observations in each category or
# combination of categories.
#
# Conceptually:
#
#   count(variable)
#
# is a convenient shortcut for:
#
#   group_by(variable) |>
#   summarise(n = n())
#
# count() is NOT the same as sum().


# Number of observations for each census_sex category
census_data3 |>
  count(census_sex)


# Number of observations in each age group
census_data3 |>
  count(census_age_grp)


# Number of observations in each age group, separately by sex
census_data3 |>
  count(
    census_age_grp,
    census_sex
  )


# =============================================================================
# 16. PUTTING EVERYTHING TOGETHER IN A PIPELINE
# =============================================================================

# One of the strengths of dplyr is that we can combine several data
# management steps into a single readable sequence.
#
# Read the pipeline from top to bottom:
#
#   Start with census_data3
#          ↓
#   Keep participants who consented
#          ↓
#   Keep the variables needed for this analysis
#          ↓
#   Create an adult indicator
#          ↓
#   Group participants by sex
#          ↓
#   Calculate summary statistics


census_summary <- census_data3 |>
  filter(census_consent == 1) |>
  select(
    pin,
    pin_community_code,
    census_age,
    census_sex
  ) |>
  mutate(
    adult = census_age >= 18
  ) |>
  group_by(census_sex) |>
  summarise(
    n = n(),
    mean_age = mean(census_age, na.rm = TRUE),
    sd_age = sd(census_age, na.rm = TRUE),
    median_age = median(census_age, na.rm = TRUE),
    min_age = min(census_age, na.rm = TRUE),
    max_age = max(census_age, na.rm = TRUE),
    .groups = "drop"
  )


# View the final summary table
census_summary

#Dealing with dates
library(lubridate)
library(stringr)

census_data3 <- census_data3 |>
  mutate(
    census_date = str_trim(census_date),
    census_date_clean = parse_date_time(
      census_date,
      orders = c("dmy", "mdy", "ymd")
    ) |>
      as.Date()
  )
#check what failed
census_data3 |>  
  filter(!is.na(census_date),is.na(census_date_clean)) |>  
  select(pin,census_date)

#Good, nothing failed, meaning we are all good











