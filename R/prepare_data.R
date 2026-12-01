#Prepare the data, check codes and label variables
  
library(tidyverse)

#import Data
dig_raw <- read_csv("data/DIG.csv", show_col_types =FALSE)

#binary variables stated in codebook
coded_binary <- c("TRTMT", "RACE", "SEX", "DEATH")

#other binary variables, assumption that 0=NO, 1=Yes
non_coded_binary <- c(
  "PREVMI","ANGINA","DIABETES","HYPERTEN","DIGUSE","DIURETK","DIURET",
  "KSUPP","ACEINHIB","NITRATES","HYDRAL","VASOD","CVD","WHF","DIG","MI",
  "UANG","STRK","SVA","VENA","CREV","OCVD","RINF","OTH","HOSP","DWHF"
)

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
dig.df[categorical_variables] <- lapply(dig.df[categorical_variables], as.factor)

#Categorical variables used on tab 2 and 3
binary_vars <- c("TRTMT","SEX", "RACE","DEATH", "CVD", "WHF", "HOPS", "HYPERTEN",
                 "DIABETES", "PREVMI", "ANGINA")

#List used in tab 1
categorical_variables <- c(coded_binary, non_coded_binary, categorical_vars)

continuous_variables <- dig.df %>%
  select(all_of(c(continuous_vars, count_vars, time_vars)))