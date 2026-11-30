
# Tab2 compare variables, calculations are in function.R

#numeric variables offered in panel 2 and 3 (KLevel is not included)
numeric_choices <- c("AGE", "BMI", "CREAT", "HEARTRTE", "DIABP", "SYSBP", 
                     "EJF_PER", "CHFDUR", "CHESTX")

#Interface
#create the compare ui to call on the app.r
tab_compare_ui <- function(){
  
  #create the tab 2 to compare variables
  tabPanel( "2. Compare variables",
            tabBox( width = 12, id = "compare_tabs",
                    
                    #Compare variables, up to 3, the 3rd one is only panels
                    tabPanel(
                      "Categorical Variables",
                      fluidRow(
                        box(width = 4, title = "choose variables", status = "primary", solidHeader = TRUE,
                            selectInput("cmp_var1", "Variable 1 (x axis):", choices = binary_vars, selected = "SEX"),
                            selectInput ("cmp_var2", "Variable 2 (colour):", choices = binary_vars, selected = "DEATH"),
                            selectInput ("cmp_var3", "Variable 3 (panels, optional):", choices = c("None", binary_vars), selected = "TRTMT"),
                            "Percentages are calculated within each category of Variable 1."),
                        box( width = 8, title = "Comparison", status = "warning", solidHeader = TRUE, plotlyOutput("compare_plot"))
                      ),
                      fluidRow(
                        box(width = 12, title = "Table", status = "warning", solidHeader = TRUE, dataTableOutput("compare_table"))
                      )
                    ),
                    
                    
                    #two numeric variables with 2d scatter plot
                    tabPanel(
                      "Numeric variables",
                      fluidRow(
                        box(width = 4, title = "Choose variables", status = "primary", solidHeader = TRUE,
                            selectInput("sc_x", "x axis:", choices = numeric_choices, selected = "SYSBP"),
                            selectInput("sc_y", "y axis:", choices = numeric_choices, selected = "DIABP"),
                            selectInput("sc_color", "Colour by:", choices = binary_vars, selected = "TRTMT"),
                            selectInput("sc_panel", "Panels (optional):", choices = c("None", binary_vars), selected = "HYPERTEN"),
                            checkboxInput("sc_lines", "Show Fitted Lines", value = TRUE)),
                        box( width = 8, title = "Scatter plot", status = "warning", solidHeader = TRUE, plotlyOutput("scatter_plot"))
                      )
                    ),
                    
                    
                    #three numeric variables 3D scatter plot
                    tabPanel(
                      "Three numeric variables",
                      fluidRow(
                        box(width = 4, title = "choose variables", status = "primary", solidHeader = TRUE,
                            selectInput( "x3d", "x axis:", choices = numeric_choices, selected = "AGE"),
                            selectInput("y3d", "Y axis:", choices = numeric_choices, selected = "BMI"),
                            selectInput("z3d", "z axis:", choices = numeric_choices, selected = "SYSBP"),
                            selectInput("color3d", "Colour by:", choices = binary_vars, selected = "TRTMT"),
                            "Drag to rotate, use 3d tool only for numeric variables"),
                        box(width = 8, title = "3D scatter plot", status = "warning", solidHeader = TRUE,
                            plotlyOutput("scatter3d_plot", height = "500px"))
                      )
                    )
            )
  )
}

#Server
tab_compare_server <- function(input,output){
  
  # categorical comparison
  comparison_df <- reactive({
    validate(
      need(input$cmp_var1 != input$cmp_var2,
           "Choose two different variables"),
      need( input$cmp_var3 == "None" || (input$cmp_var3 != input$cmp_var1 && input$cmp_var3 != input$cmp_var2),
            "Variable 3 must be different from variable 1 and 2"
      )
    )
    comparison_table(dig.df, input$cmp_var1, input$cmp_var2, input$cmp_var3)
  })
  
  output$compare_plot <- renderPlotly({
    p <- ggplot(comparison_df(), aes(x = v1, y = percent, fill = v2))+
      geom_bar(stat = "identity", position = "dodge", alpha = 0.6, colour = "grey")+
      facet_wrap(~ v3) +
      scale_fill_viridis_d()+
      labs(
        title = paste (input$cmp_var2, "by", input$cmp_var1),
        x = input$cmp_var1,
        y = "patients (%)",
        fill = input$cmp_var2,
        caption = paste("Soruce: Dig.csv. Perecentages are calculates within",
                        "each category of", input$cmp_var1)
      )
    ggplotly(p)
  })
  
  
  output$compare_table <- renderDataTable({
    table_df <- as.data.frame(comparison_df())
    names(table_df) <- c(
      ifelse(input$cmp_var3 == "None", "Panel", input$cmp_var3),
      input$cmp_var1, input$cmp_var2,"n", "percent_within_variable_1"
    )
    table_df
  })
  
  #Two numeric variables
  scatter_df <- reactive ({
    validate(need(input$sc_x != input$sc_y, "Choose two different numeric variables"))
    
    d <- data.frame(
      x = dig.df[[input$sc_x]],
      y = dig.df[[input$sc_y]],
      group = as.character(dig.df[[input$sc_color]]),
      panel = "All Patients"
    )
    
    if (input$sc_panel != "None"){
      d$panel <- as.character(dig.df[[input$sc_panel]])
    }
    
    d$group <- ifelse(is.na(d$group), "Missing", d$group)
    d$panel <- ifelse(is.na(d$panel), "Missing", d$panel)
    
    d %>% filter(!is.na(x) & !is.na(y))
  })
  
  output$scatter_plot <- renderPlotly({
    p <- ggplot( scatter_df(), aes(x = x, y = y, colour= group))+
      geom_point(alpha = 0.4, size = 1)+
      facet_wrap(~ panel)+
      scale_colour_viridis_d()+
      labs(
        title = paste(input$sc_y, "vs", input$sc_x),
        x = input$sc_x,
        y = input$sc_y,
        colour = input$sc_color,
        caption = "Source: DIG.csv. Patients with missing values are omitted"
      )
    
    if (input$sc_lines){
      p <- p + geom_smooth(method = "lm", formula = y~x, se=FALSE)
    }
    
    ggplotly(p)
  })
  
  output$scatter3d_plott <- renderPlotly({
    validate(need(input$x3d != input$y3d &&
                    input$x3d != input$z3d &&
                    input$y3d != input$z3d,
                  "Choose three different numeric variables."))
    
    d <- data_frame(
      x = dig.df[[input$x3d]],
      y = dig.df[[input$y3d]],
      z = dig.df[[input$z3d]],
      group = as.character(dig.df[[input$color3d]])
    )
    d$group <- ifelse(is.na(d$group), "Missing", d$group)
    d <- d %>% filter(!is.na(x) & !is.na(y) & !is.na(z))
    
    plot_ly(
      d, x= ~x, y= ~y, z= ~z, color = ~group, colors = "Set2", type = "scatter3d", mode = "markers",
      marker = list(size = 3, opacity = 0.6)) %>%
      layout (scene = list(
        xaxis= list(title = input$x3d),
        yaxis= list(title = input$y3d),
        zaxis= list(title = input$z3d)
      )
      )
  })
  
}