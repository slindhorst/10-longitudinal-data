# install new packages
install.packages("lubridate")

# load libraries
library(tidyverse)
library(dataedu)
library(lubridate)
library(here)


#testing read_csv, seems to work with skip = 4
read_csv(here::here("data",
                    'bchildcountandedenvironments2017-18.csv'
                    ),
         skip = 4)

# Get filenames fromt eh data folder
filenames <-
  list.files(path = here::here("data"),
             full.names = TRUE)


# a list of filenames and paths
filenames

# Pass filenames to map and read_csv
all_files <-
  filenames %>% 
  #Apply the function read_csv to each element of filenames
  map(., ~ read_csv(., skip = 4))

# Variables of first and second dataset don't match
identical(names(all_files[[1]]), names(all_files[[2]]))

#Variables of third and second files match
identical(names(all_files[[3]]), names(all_files[[5]]))

all_files %>% 
  # apply the function ncol to each element of all_files
  map(ncol)

# combining the datasets at this stage results in the incorrect 
# number of columns
bind_rows(all_files) %>% 
  # check the number of columns
  ncol()

# Look at the first 10 column names of 2016
names(all_files[[5]])[1:10]
filenames[[1]]
filenames[[5]]

all_files[[5]] <-
  #skip the first 3 lines instead of the first 4 with 2016 dataset
  read_csv(filenames[[5]], skip = 3)

#testing the vars I want
all_files[[1]] %>% 
  select(
    Year,
    contains("State", ignore.case = FALSE),
    contains("SEA", ignore.case = FALSE),
    contains("male")
  )

#build the function to select variables for each sheet
pick_vars <-
  function(df) {
    df %>% 
      select_at(vars(
        Year,
        contains("State", ignore.case = FALSE),
        contains("SEA", ignore.case = FALSE),
        contains("male")
      ))
    
  }
# use the function with 'all_files'
all_files <-
  all_files %>% 
  map(pick_vars)

# Check variable names
all_files %>% 
  map(names)

child_counts <-
  all_files %>% 
  # comibine all datasets in 'all_files'
  bind_rows()

str(child_counts)

child_counts %>% 
  # count number of times the category appears in the dataset
  count(`SEA Disability Category`)

child_counts <-
  child_counts %>% 
  # filter all but the All Disabilities category
  filter(
    `SEA Disability Category` == "All Disabilities",
    # filter all but the age totals
    `SEA Education Environment` %in% c("Total, Age 3-5", "Total, Age 6-21")
)

child_counts <-
  child_counts %>% 
  rename(
    #change these columns to more convenient names
    year = Year,
    state = "State Name",
    age = "SEA Education Environment",
    disability = "SEA Disability Category",
    f_3_5 = "Female Age 3 to 5",
    m_3_5 = "Male Age 3 to 5",
    f_6_21 = "Female Age 6 to 21",
    m_6_21 = "Male Age 6 to 21"
  )

child_counts %>% 
  count(state) %>% 
  head()

#change state column values to lower case
child_counts <-
  child_counts %>%
  mutate(state = tolower(state)) 

# make one column, gender for all columns and put values in total column
child_counts <-
  child_counts %>% 
  pivot_longer(cols = f_3_5:m_6_21,
               names_to = "gender",
               values_to = "total")

# take only first part of the string to find the gender f or m
child_counts<-
  child_counts %>% 
  mutate(
    gender = str_sub(gender,1,1))

# convert from chr to numeric datatype
child_counts <-
  child_counts %>%
  mutate(total = as.numeric(total))

child_counts

child_counts <-
  child_counts %>% 
  mutate(year = ymd(year, truncated = 2))

child_counts %>% 
  arrange(year, state, gender)

# remove rows with NA
child_counts <-
  child_counts %>% 
  filter(!is.na(total))

child_counts %>%
  arrange(year, state, gender)
  

