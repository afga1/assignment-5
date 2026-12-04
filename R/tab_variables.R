# tab variables

tab_home_ui <- function(){
  
  #Adding a new "About page"
    tabPanel(
    "About Page",

    h2("Details Regarding the DIG Trial "),
    p("The DIG (Digitalis Investigation Group) Trial was a randomized, double-blind, 
        multicenter trial with more than 300 centers in the United States and Canada 
        participating. The purpose of the trial was to examine the safety and efficacy of 
        Digoxin in treating patients with congestive heart failure in sinus rhythm.
        Digitalis was introduced clinically more than 200 years ago and has since become a 
        commonly prescribed medication for the treatment of heart failure; however, there was 
        considerable uncertainty surrounding its safety and efficacy."),
    
    h2("Details Regarding the Dataset"),
    p("The DIG Dataset consists of baseline and outcome data from the main DIG trial, heart failure patients (which consists of 6800 patients in the dataset in total) meeting 
      the eligibility criterion and whose ejection fraction was 45% or less were randomized to receive either a placebo or digoxin.
      Outcomes assessed in the trial included: cardiovascular mortality, hospitalization or death from worsening heart failure,
      hospitalization due to other cardiovascular causes and hospitalization due to non-cardiovascular disease"),
    
    h2("Details of Each Tab"),
    p("In this ShinyApp, there are three tabs:" ),
    
    h5("Home"),
    p("This tab allows the user to understand the distribution, description, and summary statistics 
    of each variable, while also giving the user the ability view the DIG dataset in its entirety if they wish to do so."),
    
    h5("Analyse The Relationship Between Variables "),
    p("This tab allows the user to interactively explore the relationships and associations between variables within the DIG dataset. 
    This tab provides both two dimensional and three dimensional interactive plots to allow the user to identify patterns, trends, and outliers in the dataset."),
    
    h5("Survival"),
    p("This tab allows the ShinyApp user to explore survival probabilities and morality risk among patients
      patients in the DIG dataset. Through interactive visualisations and summary tables, users can examine
      how mortality risk change over time and compare survival outcomes across different patients groups,
      treatment allocations, and clinical characteristics. This allows a deeper understanding of patient outcomes and 
      other potential associations between selected variables and survival outcomes within the DIG dataset."),
   
    h5("The Description of each Variable in the Dataset"),
    dataTableOutput("codebook")
    )
}

tab_summary_ui <- function(){
  
  tabPanel("Summary Statistics (Of Chosen Variable)",

    fluidRow(
      # Displaying the Distribution between the chosen variables
      column(
        width = 8,

        h3("The Distribution and Description of the Chosen Variable"),
        
        plotlyOutput("plot1")
      ),
      
      #Creating a dropdown menu
      #I put the "AGE" variable as default.
      column(width = 4, #Column size has to be adjusted to fit 
             
             selectInput(
               "variable",
               "Select a Variable:",
               choices = names(dig.df)[names(dig.df) != "ID"],
               selected = "AGE"),
             textOutput("variable_info"),
             br(),
             
             # This is letting the user choose which type of plot, I have Histogram and Boxplot here
             selectInput(
               "plotType",
               "Select Type of plot:",
               choices = c("Histogram", "Boxplot", "Barplot") # Added Barplot to this 
             ),
             
             #I don't know what width I the histograms to be, so I am letting the user decide.
             #After review, I have changed the bins to only appear with the histogram, this is possible with the conditionalPanel() function
             conditionalPanel(
               condition = "input.plotType == 'Histogram'",
               
               
               sliderInput(
                 "slider",
                 "Number of bins:",
                 min = 5,
                 max = 50,
                 value = 20)
               )
             )
      ),
    # Creating a box for generic descriptive statistics.
    fluidRow(
      column(
        width = 10,
        h3("Summary Statistics"),
        
        #Display the summary statistics
        verbatimTextOutput("summary")
        #I got this from here https://rstudio.github.io/shinydashboard/structure.html.
        )
      )
    )
}
    
    
  
#Creating the second tab for the Dataset preview
tab_preview_ui <- function(){
  tabPanel(
    "Preview of Dataset",
    
    h2("DIG Trial Dataset"),
    
    #Found this from the mastering ShinyApp book. In Chapter 2.Using the DT, however, when investigating the DT
    #Package, I found the scrollX argument which makes the Dataset preview more aesthetically pleasing.
  dataTableOutput("dataTable1")
    )
}

#This is for the server - I below are multiple if and else functions, based on whether or not conditions were met for certain variables
tab_variables_server <- function(input,output){
  
  output$codebook <- renderDataTable(
    dig_code, options = list(pageLength = 10)
  )
  
  output$variable_info <- renderText({variable_description(input$variable)})
  
  #Found this in Hadley Wickhams book in Chapter 10 to have a Dynamic UI, depending on the type of variable chosen
  observeEvent(input$variable, {
    
    if(
      input$variable %in% continuous_vars && is.numeric(dig.df[[input$variable]])) {
      updateSelectInput(
        inputId = "plotType",
        choices = c("Histogram", "Boxplot"),
        selected = "Histogram"
      )
      
    } else {
        updateSelectInput(
          inputId = "plotType",
          choices = "Barplot",
          selected = "Barplot"
        )
      }
  })

    #To create a plot based on the variable selected
  output$plot1 <- renderPlotly({
    # This is to check whether or not the variable is numerical
    if(input$variable %in% continuous_vars && is.numeric(dig.df[[input$variable]])) {
      
      # this it produce a histogram for this variable if selected
      
      if (input$plotType == "Histogram") {
        #using ggplot2 for this design
        ggplot(dig.df, aes(x = .data[[input$variable]])) + geom_histogram(
          bins = input$slider,
          fill = "orange",
          colour = "white",
          na.rm = T
        ) +
          labs(
            title = paste("Distribution of", input$variable),
            x = input$variable,
            y = "Frequency"
          ) +
          theme_light()
      } else if (input$plotType == "Boxplot") {
        #If boxplot is selected, then I want to create a boxplot
        #Again, I am using ggplot for this.
        ggplot(dig.df, aes(x = "", y = .data[[input$variable]])) +
          geom_boxplot(
            fill = "orange",
            alpha = 0.4,
            width = 0.4,
            na.rm = T
          ) +
          labs(
            title = paste("Boxplot of", input$variable),
            x = NULL,
            y = input$variable
          ) +
          theme_light()
      }
      #NOTE: This is a new statement categorical variables, the are still due to be labelled.
    } else {
      # This is just for a bar chart, converting these categories as distinct categories in the  ggplot.
      
      ggplot(
        dig.df, aes(x = factor(.data[[input$variable]]))) +
        geom_bar(
          fill = "orange",
          colour = "white"
        ) +
        labs(
          title = paste("Frequency of", input$variable),
          x = input$variable,
          y = "Count"
        ) + theme_light()
      
    }
  })
  #Now I want t calculate the descriptive statistics for the summary table
  
  output$summary <- renderPrint({
    
    #I want to extract the selected variable from the dataset
    variable <- dig.df[[input$variable]]
    
    #This is to display the summary statistic
    print(summary(variable))
    
    #This is to calculate the standard deviation of the  numerical variables only
    #using cat() function instead of print for a cleaner finish, and \n is used to skip line for aesthetic reasons too.
    if(is.numeric(variable)) {
      cat("\nStandard Deviation:", sd(variable, na.rm = T))
    }
    
    #Displaying the number of Observations, the ones which NA hasn't removed
    cat("\nObservations Counted:", sum(!is.na(variable)))
    
    #Displaying the NA values.
    cat("\nNA Values:", sum(is.na(variable)))
  }) #I am closing this render plot now.
  
  output$dataTable1 <- renderDataTable({
    datatable(dig.df, options = list(pageLength = 10, scrollX = T), rownames = FALSE)
  })
  
} #Server function is now closed.
