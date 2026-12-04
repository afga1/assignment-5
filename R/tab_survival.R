#Tab 3 cumulative mortality risk by month - survival analysis
#when filters added, replace the dig.df

#variables offered for grouping
survival_choices <- c("None", "TRTMT", "CVD", "SEX", "RACE", "HYPERTEN",
                      "DIABETES", "PREVMI", "ANGINA")


#Interface
tab_survival_ui <- function(){
  
  tabPanel(
    "Survival",
    h3("Cumulative Mortality Risk (By Month)"),
    
    fluidRow(
      column(width = 3,
             wellPanel(
               selectInput( "surv_group1", "Group by:", choices = survival_choices, selected = "TRTMT"),
               textOutput("surv_group1_info"),
               br(),
               #optional 2 variable, groups are combined
               selectInput( "surv_group2", "Then by *Optional*:", choices = survival_choices, selected = "None"),
               textOutput("surv_group2_info"),
               br(),
               # Rang of month shown in the plot and table
               sliderInput( "surv_months", "Months shown:", min = 0, max = 60, value =c(0,60), step = 1),
               
               helpText(
                 "Risk = 1 - survival probability up to each month,",
                 "each month equals 30 days, estimates towards the end rely on",
                 "very few patients, therefore, interpret with caution:",
                 "check 'Patient at Risk' column for further details", 
                 "NOTE: the CVD variable represents hopitalization that occurs during follow-up,",
                 "therefore please interpret dsecriptively rather than as evidence of causal relationship."
               ))),
             column(width = 9, plotlyOutput("survival_plot"))
      ),
      
      fluidRow(
        column( width = 12,
                h4("Monthly Estimates"),
                dataTableOutput("survival_table"))
      )
    )
}


# server
tab_survival_server <- function(input,output){
  
  #table for selected groups, stops if choices are invalid
  survival_df <- reactive({
    validate(
      need(!(input$surv_group1 == "None" && input$surv_group2 != "None"),
           "Choose the first grouping variable before the second."),
      need(input$surv_group2 == "None" || input$surv_group1 != input$surv_group2, "Choose two different grouping variables")
    )
    survival_risk_table(dig.df, input$surv_group1, input$surv_group2)
  })
  
  output$surv_group1_info <- renderText({variable_description(input$surv_group1)})
  output$surv_group2_info <- renderText({variable_description(input$surv_group2)})
  
  #month slider selector
  survival_shown <- reactive ({
    survival_df() %>% 
      filter(Month >= input$surv_months[1] & Month <= input$surv_months[2])
  })
  
  #line plot cumulative mortality risk % by month and group
  output$survival_plot <- renderPlotly({
    p <- ggplot(survival_shown(),
                aes( x = Month, y = mortality_risk_percentage, colour = Group))+
      geom_line(linewidth = 1)+
      scale_colour_viridis_d()+
      labs(
        title= "Cumulative Mortality Risk (By Month)",
        x = "Month",
        y = "Cumulative Mortality Risk (%)",
        colour = "Group",
        caption = paste("Source: DIG.csv. Risk = 1 - Survival Probability","A Month Equates To 30 days")
      )
    
    ggplotly(p)
  })
  
  #Table with monthly numbers shown in the plot
  output$survival_table <- renderDataTable({
    survival_shown() %>%
      rename(
        "Patients at Risk" = n_risk,
        "Number of Deaths" = n_events,
        "Survival Probability" = survival_probability,
        "Mortaility Risk (%)" = mortality_risk_percentage
      )
  })
}