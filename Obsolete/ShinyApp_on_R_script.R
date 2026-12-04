library(readr)
library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)
library(bslib)
library(thematic)
library(cowplot)
library(ggridges)
library(sjPlot)
library(tidyverse)
library(haven) 

dig.df <- read_csv("DIG.csv")

#These continuous variables are saved like this for safe keeping.
continuous_variables <- dig.df %>%
  select(EJF_PER, CHESTX, BMI, KLEVEL, CREAT, DIGDOSER, CHFDUR, EXERTDYS, ACTLIMIT, S3, 
         PULCONG, NSYM, HEARTRTE, DIABP, SYSBP, FUNCTCLS, CHFETIOL, DIGDOSE, CVDDAYS, WHFDAYS, 
         DIGDAYS, MIDAYS, UANGDAYS, STRKDAYS, VENADAYS, CREVDAYS, OCVDDAYS, RINFDAYS, OTHDAYS, 
         HOSPDAYS, NHOSP, DEATHDAY, DWHFDAYS)

categorical_variables <- c("TRTMT", "RACE", "SEX", "EJFMETH", "RALES", "ELEVJVP", "PEDEMA", 
                           "RESTDYS", "EXERTDYS", "ACTLIMIT", "S3", "PULCONG", "FUNCTCLS", 
                           "CHFETIOL", "PREVMI", "ANGINA", "DIABETES", "HYPERTEN", "DIGUSE", 
                           "DIURETK", "DIURET", "KSUPP", "ACEINHIB", "NITRATES", "HYDRAL", 
                           "VASOD", "CVD", "WHF", "DIG", "MI", "UANG", "STRK", "SVA", "VENA", 
                           "CREV", "OCVD", "RINF", "OTH", "HOSP", "DEATH", "REASON", "DWHF")

#I am converting the categorical variables into factors 
dig.df[categorical_variables] <- lapply(dig.df[categorical_variables], as.factor)


# Now I am changing the appearance of the shinyapp, using Hadley Wickhams book mastering ShinyApp.
#Found the unique colour and font using bs_theme_preview() in Hadleys Wickhams book

theme <- bs_theme(
  bg = "white", fg = "black", primary = "#E7AB2A", base_font = "Lato")

# Now this is the start of User Interface

ui <- fluidPage(
  
  #using the theme I initialized above 
  theme = theme,
  
  titlePanel("The Dig Trial"),
  
  #Here, I am creating a sidebar to navigate between the two panels
  navlistPanel(
    
    widths = c(2, 10),#It was way too big so I am making it smaller
    
    #Adding a new "About page"
    
    tabPanel(
      "Home",
      
      h2("Details Regarding the DIG Trial"),
      
      p("The DIG (Digitalis Investigation Group) Trial was a randomized, double-blind, 
        multicenter trial with more than 300 centers in the United States and Canada 
        participating. The purpose of the trial was to examine the safety and efficacy of 
        Digoxin in treating patients with congestive heart failure in sinus rhythm.
        Digitalis was introduced clinically more than 200 years ago and has since become a 
        commonly prescribed medication for the treatment of heart failure; however, there was 
        considerable uncertainty surrounding its safety and efficacy."),
    
    h3("The Purpose of this ShinyApp"),
    
<<<<<<< HEAD
    p("Is to the user to explore the data in relation to the DIG Trial")),
=======
    p("Is to the user to explore the data in relation to the DIG Trial")
    ),
>>>>>>> 297fe77bb1d9b85785526f6ee698c19ca63de013
    
    tabPanel("Summary Page",
             
             fluidRow(
               
               # Displaying the Distribution between the chosen variables
               column(
                 width = 8,
                 
                 h3("The Distribution of the Chosen Variable"),
                 
                 plotOutput("plot1", height = 250)
               ),
               
               #Creating a dropdown menu
               #I put the "AGE" variable as default.
               column(width = 4, #Column size has to be adjusted to fit 
                      
                      selectInput(
                        "variable",
                        "Select a variable:",
                        choices = names(dig.df),
                        selected = "AGE"),
                      
                      # This is letting the user choose which type of plot, I have Histogram and Boxplot here
                      selectInput(
                        "plotType",
                        "Select Type of plot:",
                        choices = c("Histogram", "Boxplot") # I am only choosing two at the moment.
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
    ),
    
    #Creating the second tab for the Dataset preview
    tabPanel(
      "Preview of Dataset",
      
      h2("DIG Trial Dataset"),
      
      #Found this from the mastering ShinyApp book. In Chapter 2.
      sliderInput(
        "observations",
        "Select the Range of Observations:",
        min = 1,
        max = nrow(dig.df),
        value = c(1,10),
        step = 1,
        width = "100px"
      ),
      
      #Output t display the variables
      tableOutput("dataTable1")
    )
  )
)

#This is for the server - I below are multiple if and else functions, based on whether or not conditions were met for certain variables

server <- function(input, output) {
  
  #To create a plot based on the variable selected
  output$plot1 <- renderPlot({
    # This is to check whether or not the variable is numerical
    if(is.numeric(dig.df[[input$variable]])) {
      
      # this it produce a histogram for this variable if selected
      
      if (input$plotType == "Histogram") {
        #using ggplot2 for this design
        ggplot(dig.df, aes(x = .data[[input$variable]])) + geom_histogram(
          bins = input$slider,
          fill = "darkred",
          colour = "white",
          na.rm = T
        ) +
          labs(
            title = paste("Distribution of", input$variable),
            x = input$variable,
            y = "Frequency"
          ) +
          theme_light()
      } else {
        #If boxplot is selected, then I want to create a boxplot
        #Again, I am using ggplot for this.
        ggplot(dig.df, aes(x = "", y = .data[[input$variable]])) +
          geom_boxplot(
            fill = "darkred",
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
      } #NOTE: This is a new statement categorical variables, the are still due to be labelled.
    } else {
      # This is just for a bar chart, I think it is best for categorical variables, ggplot is used again.
      
      ggplot(
        dig.df, aes(x = .data[[input$variable]])) +
        geom_bar(
          fill = "darkred",
          colur = "white"
        ) +
        labs(
          title = paste("Frequency of", input$variable),
          x = input$variable,
          y = "Count"
        ) + theme_light()
      
    }
    
  }) 
  #Now I want t calulcate the descriptive statistics for the summary table
  
  output$summary <- renderPrint({
    
    #I want to extract the selected variable from the dataset
    variable <- dig.df[[input$variable]]
    
    #This is to display the summary statistic
    print(summary(variable))
    
    #This is to calcualte the standard deviation of the  numerical variables only
    #using cat() function instead of print for a cleaner finish, and \n is used to skip line for aesthetic reasons too.
    if(is.numeric(variable)) {
      cat("\nStandard Deviation:", sd(variable, na.rm = T))
    }
    
    #Displaying the number of Observations, the ones which NA hasn't removed
    cat("\nObservations Counted:", sum(!is.na(variable)))
    
    #Displaying the NA values.
    cat("\nNA Values:", sum(is.na(variable)))
  }) #I am closing this render plot now.
  
  output$dataTable1 <- renderTable({
    dig.df[input$observations[1]:input$observations[2], ]
  })
  
} #Server function is now closed.

shinyApp(ui, server)
#This isa  glitch with github



