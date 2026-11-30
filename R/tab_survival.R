tab survival:
  
  #Tab 3 cumulative mortality risk by month - survival analysis
  #when filters added, replace the dig.df
  
  #variables offered for grouping
  survival_choices <- c("None", "TRTMT", "CVD", "SEX", "RACE", "HYPERTEN",
                        "DIABETES", "PREVMI", "ANGINA")
  
  
  #Interface
  tab_survival_ui <- function(){
    
    tabPanel(
      "3. Survival",
      fluidRow(
        box(width = 4, title = "Cumulative mortality risk", status = "primary", solidHeader = TRUE, 
            selectInput( "surv_group1", "Group by:", choices = survival_choices, selected = "TRTMT"),
            selectInput( "surv_group2", "Then by *Optional*:", choices = survival_choices, selected = "None"),
            sliderInput( "surv_months", "Months shown:", min = 0, max = 59, value =c(0,48), step = 1),
            paste(
              "Risk = 1- survival probability up to each month",
              "30 days per meotn, Estimates near the end rely on",
              "very few patients: check n-risk, CVD is a hopitalization",
              "that occurs during follow-up, so interpret it descriptively"
            )),
        box( width = 8, title = "Cumulative moratality risk by month", status = "warning", solidHeader = TRUE,
             plotlyOutput("survival_plot"))
      ),
      
      fluidRow(
        box( width = 12, title = "Monthly estimates", status = "warning", solidHeader = TRUE,
             dataTableOutput("survival_table"))
      )
    )
  }
  
  # server
  tab_survival_server <- function(input,output){
    
    #table for selected groups
    survival_df <- reactive({
      validate(
        need(!(input$surv_group1 == "None" && input$surv_group2 != "None"),
             "Choose the first grouping variable before the second."),
        need(input$surv_group2 == "None" || input$surv_group1 != input$surv_group2, "Choose two different grouping variables")
      )
      survival_risk_table(dig.df, input$surv_group1, input$surv_group2)
    })
    
    
    #month slider selector
    survival_shown <- reactive ({
      survival_df() %>% 
        filter(Month >= input$surv_months[1] & Month <= input$surv_months[2])
    })
    
    output$survival_plot <- renderPlotly({
      p <- ggplot(survival_shown(),
                  aes( x = Month, y = mortality_risk_percentage, colour = Group))+
        geom_line(linewidth = 1)+
        scale_colour_viridis_d()+
        labs(
          title= "Cumulative mortality risk by month",
          x = "Month",
          y = "Cumulative mortality risk (%)",
          colour = "Group",
          caption = paste("Source: DIG.csv. Risk = 1 - survival probability","each month is 30 days")
        )
      
      ggplotly(p)
    })
    
    output$survival_table <- renderDataTable({
      survival_shown()
    })
  }