# Helper functions for the app
#each function takes information so it can be reused if need it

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
  
  factor(ifelse(values == first_code, first_label, second_label),
         levels= c(first_label,second_label))
}

#return codebook description
variable_description <- function(var_name){
  if(var_name == "None"){
    return("")
  }
  v <- which(dig_code$Variable == var_name)
  if(length(v) == 0){
    return("")
  }
  as.character(dig_code$Label[v[1]])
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


#tab Compare any variable
#summary for categorical- continuous
cat_num_summary_table <- function(d, var_x, var_y, var_colour = "None"){
  x_num <- is.numeric(d$x)
  
  if(x_num){
    d$cat <- d$y
    d$num <- d$x
    cat_name <- var_y
  }else{
   d$cat <- d$x
   d$num <- d$y
   cat_name <- var_x
  }
  
  if(var_colour == "None"){
    res <- d %>%
      group_by(cat) %>%
      summarise(
        n = n(),
        Mean = round(mean(num, na.rm = TRUE), 2),
        SD = round(sd(num, na.rm = TRUE), 2),
        Median = round(median(num, na.rm = TRUE), 2),
        Min = round(min(num, na.rm = TRUE), 2),
        Max = round(max(num, na.rm = TRUE), 2),
        .groups = "drop"
      )
    names(res)[1:2] <- c(cat_name, "Number of Patients")
  } else {
    res <- d %>%
      group_by(group, cat) %>%
      summarise(
        n = n(),
        Mean = round(mean(num, na.rm = TRUE), 2),
        SD = round(sd(num, na.rm = TRUE), 2),
        Median = round(median(num, na.rm = TRUE), 2),
        Min = round(min(num, na.rm = TRUE), 2),
        Max = round(max(num, na.rm = TRUE), 2),
        .groups = "drop"        
      )
    names(res)[1:3] <- c(var_colour, cat_name, "Number of Patients")
  }
  as.data.frame(res)
}

#Plot depending on the types of the two variables
plot_two_variables <- function(d, var_x, var_y, var_colour = "None", var_panel = "None", show_lines = FALSE){
  x_num <- is.numeric(d$x)
  y_num <- is.numeric(d$y)
  
  if (var_panel != "None"){
    d$panel <- paste0(var_panel, ": ", d$panel)
  }
  
  if(x_num && y_num){
    if(var_colour == "None"){
      p <-ggplot(d,aes(x = x, y =y))+
        geom_point(alpha = 0.4, size = 1, colour = "darkred")
    } else{
      p <- ggplot(d, aes(x = x, y = y, colour = group))+
        geom_point(alpha = 0.4, size =1)+
        scale_color_brewer(palette = "Set2")
    }
    
    p <- p+ facet_wrap(~panel) +
      labs(
        title = paste(var_y, "vs", var_x),
        x = var_x,
        y = var_y,
        colour = var_colour,
        caption = "Patients with missing values are omitted"
      ) +
      theme_light()
    
    if(show_lines){
      p <- p+ geom_smooth(methos = "lm", formula = y~x, se= FALSE)
    }
  } else if (x_num != y_num){
   
     #categorical - continuos boxplot
    if (x_num){
      d$cat <- d$y
      d$num <- d$x
      cat_name <-var_y
      num_name <- var_x
    } else{
      d$cat <- d$x
      d$num <- d$y
      cat_name <- var_x
      num_name <-var_y
    }
    
    if(var_colour == "None"){
      p <- ggplot(d, aes(x = cat, y = num))+
        geom_boxplot(fill = "darkred", alpha = 0.4)
    } else{
      d$panel_label <- paste0(var_colour, ": ", d$group)
      p <- ggplot(d, aes(x = cat, y = num, fill = cat))+
        geom_boxplot(alpha = 0.5)+
        facet_wrap(~panel_label)+
        scale_color_brewer(palette = "Set2")
    }
    
    p <- p + labs(
      title = paste(num_name, "by", cat_name),
      x = cat_name,
      y = num_name,
      fill = var_colour,
      caption = "Patients with missing values are omitted"
    ) + theme_light()
  } else{
    #categorical - categorical
    tab <- d%>%
      group_by(panel,x, y) %>%
      summarise(n = n(), .groups = "drop") %>%
      group_by(panel, x) %>%
      mutate(percent = round(n/sum(n) *100, 2))
    
    p <- ggplot(tab, aes(x = x, y = percent, fill = y  )) +
      geom_bar(stat = "identity", position = "dodge", alpha = 0.6, colour = "grey")+
      facet_wrap(~panel)+
      scale_fill_brewer(palette = "Set2")+
      labs(x = var_x, y= "patients %", fill = var_y)+
      theme_light()
  } 
  p
}

#Data frame with x and y and group
prepare_pair <- function(data, var_x, var_y, var_colour = "None", var_panel = "None"){
  da <- data.frame( x = data[[var_x]], y = data[[var_y]], group = "All Patients", panel = "All Patients")
  
  if (var_colour != "None"){
    da$group <- as.character(data[[var_colour]])
  }
  
  if (var_panel != "None"){
    da$panel <- as.character(data[[var_panel]])
  }
  
  da$group <- ifelse(is.na(da$group), "Missing", da$group)
  da$panel <- ifelse(is.na(da$panel), "Missing", da$panel)
  
  for(col in c("x", "y")){
    if(!is.numeric(da[[col]])){
      da[[col]] <- as.character(da[[col]])
      da[[col]] <- ifelse(is.na(da[[col]]), "Missing", da[[col]])
    }
  }
  da[!is.na(da$x)& !is.na(da$y), ]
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
