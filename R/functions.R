# Helper functions for the app
#each function takes information so it can be reused if need it

library(tidyverse)
library(survival)

#data preparation - used on prepare_data.R
#Check that a binary function only contains expected codes, if not it will stop, missing values are ignored
check_codes <- function(data, variable_name, allowed_codes){
  
  values <- data[[variable_name]]
  
  unexpected <- sum(!is.na(values) & values != allowed_codes[1] & values != allowed_codes[2])
  
  if(unexpected > 0){
    stop(paste("Unexpected code in", variable_name))
  }
}



#Convert a binary code into a labelled factor, works with 0-1 and 1-2
# first_code receives first_laber, any other code second_label

label_binary <- function(values, first_code, first_label, second_label){
  
  factor(ifelse(values== first_code,first_label,second_label),
         levels=c(first_label,second_label))
}




#Tab 1 functions




#Tab 2 functions, tab_compare.R

#Percentages variable 2 with in each category of variable 1
#var 3 is optinal and creates one panel per category
comparison_table <- function(data, var1, var2, var3="None"){
  
  comparison_data <- data.frame(
    v1 = as.character(data[[var1]]),
    v2 = as.character(data[[var2]]),
    v3 = "All patients"
  )
  
  if (var3 != "None"){
    comparison_data$v3 <- as.character(data[[var3]])
  }
  
  comparison_data %>%
    mutate(
      v1 = ifelse(is.na(v1), "Missing", v1),
      v2 = ifelse(is.na(v2), "Missing", v2),
      v3 = ifelse(is.na(v3), "Missing", v3)
    ) %>%
    group_by(v3,v1,v2) %>%
    summarise(n= n(), .groups = "drop") %>%
    group_by(v3, v1) %>%
    mutate(percent = round(n / sum(n) * 100, 2))
}


#Tab 3 survival analysis, tab_survival.R

#group labels for survival analysis, "None" gives a single group
group_labels <- function(data, variable_name){
  if(variable_name == "None"){
    return(rep("All patients", nrow(data)))
  }
  
  labels <- as.character(data[[variable_name]])
  return(ifelse(is.na(labels), "Missing", labels))
}

#Monthly cumulative mortality risk, risk=1-survival probability up to each month (30 days per month)

survival_risk_table <- function(data, group_variable, second_variable="None"){
  survival_data <- data.frame(
    DEATHDAY = data$DEATHDAY,
    DEATH = data$DEATH,
    group = group_labels(data, group_variable)
  )
  
  if (second_variable != "None"){
    survival_data$group <- paste(
      survival_data$group, group_labels(data,second_variable),sep = "/"
    )
  }
  
  survival_fit <- survfit(
    Surv(DEATHDAY / 30, DEATH == "Dead") ~group,
    data = survival_data
  )
  
  survival_summary <- summary(survival_fit, times = 0:59, extend = FALSE)
  
  #with a single group, summary() returns no strata
  strata_labels <- survival_summary$strata
  if (is.null(strata_labels)){
    strata_labels <- rep(unique(survival_data$group), length(survival_summary$time))
  }
  
 data.frame(
    Group = gsub("group=","", strata_labels),
    Month = survival_summary$time,
    n_risk = survival_summary$n.risk,
    n_events = survival_summary$n.event,
    survival_probability = round(survival_summary$surv, 4),
    mortality_risk_percentage = round((1-survival_summary$surv)*100, 2)
  ) 
 
  
} 
