library(tidyverse)

#import Data
dig_raw <- read.csv("data/DIG.csv", show_col_types =FALSE)

#variable groups
id_vars <- "ID"

#binary variables stated in codebook
coded_binary <- list(
  TRTMT = c("0"="Placebo", "1"="Treatment"),
  RACE = c("1"="White", "2"="NonWhite"),
  SEX = c("1"="Male", "2"="Female"),
  DEATH = c("0"="Alive", "1"="Dead")
)

#other binary variables, assumption that 0=NO, 1=Yes
non_coded_binary <- c(
  "PREVMI","ANGINA","DIABETES","HYPERTEN","DIGUSE","DIURETK","DIURET",
  "KSUPP","ACEINHIB","NITRATES","HYDRAL","VASOD","CVD","WHF","DIG","MI",
  "UANG","STRK","SVA","VENA","CREV","OCVD","RINF","OTH","HOSP","DWHF"
)

binary_vars <- c(names(coded_binary),non_coded_binary)

#variables with more than two levels and numeric codes
categorical_vars <- c(
  "EJFMETH","FUNCTCLS","CHFETIOL","REASON","RALES","ELEVJVP","PEDEMA",
  "RESTDYS","EXERTDYS","ACTLIMIT","S3","PULCONG"
)

count_vars <- c("NSYM","NHOSP")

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
all_vars <- c(id_vars,binary_vars,categorical_vars,count_vars,continuous_vars,time_vars)

if (lenght(all.vars) != lenght(unique(all_vars))){
  stop("A variable appears in more than one group")
}

if(length(all_vars) != length(names(dig_raw)) ||
   lenght(intersect(all_vars, names(dig_raw)) != lenght(all_vars))){
  stop("the variable groups do not match the columns of DIG.csv")
}

#check codes are expected
check_codes(dig_raw, "TRTMT", c(0,1))
check_codes(dig_raw, "DEATH", c(0,1))
check_codes(dig_raw, "RACE", c(1,2))
check_codes(dig_raw, "SEX", c(1,2))

for (v in non_coded_binary){
  check_codes(dig_raw,v,c(0,1))
}

#binary variables from codebook
dig.df <- dig_raw %>%
  mutate(
    TRTMT= label_binary(TRTMT,0,"Placebo","Treatment"),
    RACE= label_binary(RACE,1,"White","Nonwhite"),
    SEX= label_binary(SEX,1,"Male","Female"),
    DEATH= label_binary(DEATH,0,"Alive","Dead"),
    ID= as.character(ID)
  )

#remaining binary variables assuming 0=no, 1=yes
for (v in non_coded_binary){
  dig.df[[v]] <- label_binary(dig_raw[[v]],0, "No", "Yes")
}