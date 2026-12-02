#Prepare the data, check codes and label variables
  
library(tidyverse)

#import Data
dig_raw <- read_csv("data/DIG.csv", show_col_types =FALSE)

#import Data code with help of ilovepdf that converted the pdf into a CSV file

dig_code <- read_csv("data/DIG_code_book.csv", show_col_types =FALSE)

#variables groups
id_vars <- "ID"

#binary variables stated in codebook
coded_binary <- c("TRTMT", "RACE", "SEX", "DEATH")

#other binary variables, assumption that 0=NO, 1=Yes
non_coded_binary <- c(
  "PREVMI","ANGINA","DIABETES","HYPERTEN","DIGUSE","DIURETK","DIURET",
  "KSUPP","ACEINHIB","NITRATES","HYDRAL","VASOD","CVD","WHF","DIG","MI",
  "UANG","STRK","SVA","VENA","CREV","OCVD","RINF","OTH","HOSP","DWHF"
)

#Variables with more than two levels and numeric codes
categorical_vars <- c(
  "EJFMETH","FUNCTCLS","CHFETIOL","REASON","RALES","ELEVJVP","PEDEMA",
  "RESTDYS","EXERTDYS","ACTLIMIT","S3","PULCONG"
)

count_vars <- c("NSYM", "NHOSP")

#variables that are continuous
continuous_vars <- c(
  "AGE","EJF_PER","CHESTX","BMI","KLEVEL","CREAT","DIGDOSER","CHFDUR","HEARTRTE",
  "DIABP","SYSBP","DIGDOSE"
)

#time variables
time_vars <- c(
  "CVDDAYS","WHFDAYS","DIGDAYS","MIDAYS","UANGDAYS","STRKDAYS","SVADAYS","VENADAYS",
  "CREVDAYS","OCVDDAYS","RINFDAYS","OTHDAYS","HOSPDAYS","DEATHDAY","DWHFDAYS"
)

#check every column belongs to one group
all_vars <- c(id_vars,coded_binary, non_coded_binary, categorical_vars, count_vars, continuous_vars, time_vars)

repeated <- unique(all_vars[duplicated(all_vars)])
if (length(all_vars) != length(unique(all_vars))){
  stop("A variable appears in more than one group",
  paste(unique(all_vars[duplicated(all_vars)]), collapse = ", "))
}

missing_in_groups <- setdiff(names(dig_raw), all_vars)

not_in_data <- setdiff(all_vars, names(dig_raw))

if(length(missing_in_groups) > 0 || length(not_in_data) > 0){
  stop("Not in any group: ", paste(missing_in_groups, collapse = ", "),
       "Not in Dig.csv", paste(not_in_data, collapse = ", "))
}


# checks codes before labelling, stops if something is unexpected
for(v in c("TRTMT", "DEATH", non_coded_binary)){
  check_codes(dig_raw, v, c(0,1))
}
check_codes(dig_raw, "SEX", c(1,2))
check_codes(dig_raw, "RACE", c(1,2))

#Label variables
#binary variables from codebook
dig.df <- dig_raw %>%
  mutate(
    TRTMT= label_binary(TRTMT,0,"Placebo","Treatment"),
    DEATH= label_binary(DEATH,0,"Alive","Dead"),
    SEX= label_binary(SEX,1,"Male","Female"),
    RACE= label_binary(RACE,1,"White","Nonwhite"),
  )


#remaining binary variables assuming 0=no, 1=yes
for (v in non_coded_binary){
  dig.df[[v]] <- label_binary(dig_raw[[v]],0, "No", "Yes")
}

#I am converting the categorical variables into factors 
dig.df[categorical_vars] <- lapply(dig.df[categorical_vars], as.factor)


#list used by tabs:

#list used in tab 1
categorical_variables <- c(coded_binary, non_coded_binary, categorical_vars)

continuous_variables <- dig.df %>%
  select(all_of(c(continuous_vars, count_vars, time_vars)))

#tab 2 and 3
binary_vars <- c("TRTMT","SEX","RACE","DEATH", "CVD", "WHF", "HOSP", "HYPERTEN","DIABETES", "PREVMI", "ANGINA")

#Does this let me commit?