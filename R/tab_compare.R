# Tab2 compare variables, calculations are in function.R

#numeric variables offered in panel 2 and 3 (KLevel is not included)
numeric_choices <- c("AGE", "BMI", "CREAT", "HEARTRTE", "DIABP", "SYSBP", 
                     "EJF_PER", "CHFDUR", "CHESTX")

#Interface
#2A, categorical variables, create the compare ui to call on the app.r
tab_compare_categorical_ui <- function(){
  
  #Compare variables, up to 3, the 3rd one is only panels
  tabPanel(
    "Categorical",
    h3("Compare categorical variables"),

    fluidRow(
      column(width = 4,
             wellPanel(
               selectInput("cmp_var1", "Variable 1 (x axis):", choices = binary_vars, selected = "SEX"),
               selectInput ("cmp_var2", "Variable 2 (colour):", choices = binary_vars, selected = "DEATH"),
               # "None" gives a single panel with all patients
               selectInput ("cmp_var3", "Variable 3 (panels, optional):", choices = c("None", binary_vars), selected = "None"),
               helpText("Percentages are calculated within each category of Variable 1.")
             )
             ),
      
      column(width = 8, plotlyOutput("compare_plot"))
    ),
      
      fluidRow(
        column(width = 12, h4("Summary Table"), dataTableOutput("compare_table"))
      )
  )
}

#2b, two numeric variables - 2d scatter plot
tab_compare_numeric2d_ui <- function(){
  
  tabPanel(
    "Numeric (2D)",
    h3("Compare two numeric variables"),
    
    fluidRow(
      column(width = 4,
             wellPanel(
               selectInput("sc_x", "x axis:", choices = numeric_choices, selected = "SYSBP"),
               selectInput("sc_y", "y axis:", choices = numeric_choices, selected = "DIABP"),
               #None is creating points of one colour
               selectInput("sc_color", "Colour by:", choices =c("None", binary_vars), selected = "None"),
               selectInput("sc_panel", "Panels (optional):", choices = c("None", binary_vars), selected = "None"),
               checkboxInput("sc_lines", "Show Fitted Lines", value = FALSE)
             )
      ),
      column(width = 8, plotlyOutput("scatter_plot"))
    )
  )
}

#2c, three numeric variables - 3d scatter plot
tab_compare_numeric3d_ui <- function(){
  
  tabPanel(
    "Numeric (3D)",
    h3("Compare three numeric variables"),
    
    fluidRow(
      column(width = 4,
             wellPanel(
               selectInput( "x3d", "x axis:", choices = numeric_choices, selected = "AGE"),
               selectInput("y3d", "Y axis:", choices = numeric_choices, selected = "BMI"),
               selectInput("z3d", "z axis:", choices = numeric_choices, selected = "SYSBP"),
               #None give points the same colour
               selectInput("color3d", "Colour by:", choices = c("None", binary_vars), selected = "None"),
               helpText("Drag to rotate, use 3d tool only for numeric variables")
             )
      ),
      column(width = 8, plotlyOutput("scatter3d_plot", height = "700px"))
    )
  )
}

#2d, any two variable
# any variable on the axes but not ID
pair_choices <- names(dig.df)[names(dig.df) != "ID"]

tab_compare_pair_ui <- function(){
  
  tabPanel(
    "Any two variables",
    h3("Compare any two variables"),
    
    fluidRow(
      column(width = 4,
             wellPanel(
               selectInput( "pair_x", "Variable 1 (x axis)", choices = pair_choices, selected = "AGE"),
               textOutput("pair_x_info"),
               br(),
               selectInput("pair_y", "Variable 2 (y axis):", choices = pair_choices, selected = "TRTMT"),
               textOutput("pair_y_info"),
               br(),
               #None give points the same colour
               selectInput("pair_colour", "Colour by:", choices = c("None",categorical_variables), selected = "None"),
               textOutput("pair_colour_info"),
               br(),
               checkboxInput("pair_lines","Show trend lines (numeric vs numeric)", value =FALSE)
             )
      ),
      column(width = 8, plotlyOutput("pair_plot"))
  )
  )
  
}


#Server
tab_compare_server <- function(input,output){
  
  # 2A: categorical comparison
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
  
  #bar chart variable 2 within each category of variable 1, one panel per variable 3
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
      ) +
      theme_light()
    
    ggplotly(p)
  })
  
  #Same data as chart, readable column names
  output$compare_table <- renderDataTable({
    table_df <- as.data.frame(comparison_df())
    names(table_df) <- c(
      ifelse(input$cmp_var3 == "None", "Panel", input$cmp_var3),
      input$cmp_var1, input$cmp_var2,"Number of Patients", "Percentage (%)"
    )
    table_df
  })
  
  #2B: Two numeric variables
  scatter_df <- reactive ({
    validate(need(input$sc_x != input$sc_y, "Choose two different numeric variables"))
    
    d <- data.frame(
      x = dig.df[[input$sc_x]],
      y = dig.df[[input$sc_y]],
      group = "All Patients",
      panel = "All Patients"
    )
    
    #Color points
    if (input$sc_color != "None"){
      d$group <- as.character(dig.df[[input$sc_color]])
    }
    
    #optional panel
    if (input$sc_panel != "None"){
      d$panel <- as.character(dig.df[[input$sc_panel]])
    }
    
    d$group <- ifelse(is.na(d$group), "Missing", d$group)
    d$panel <- ifelse(is.na(d$panel), "Missing", d$panel)
   
    #panel with missing x or y can't be plotted 
    d %>% filter(!is.na(x) & !is.na(y))
  })
  
  #scatter plot with optional fitted lines
  output$scatter_plot <- renderPlotly({
    
    if(input$sc_color == "None"){
      p <- ggplot( scatter_df(), aes(x = x, y = y))+
        geom_point(alpha = 0.4, size = 1, colour = "darkred")
    } else {
      p <- ggplot( scatter_df(), aes(x = x, y = y, colour = group))+
        geom_point(alpha = 0.4, size = 1) +
          scale_colour_brewer()
    }
    
    p <- p +
      facet_wrap(~ panel)+
      labs(
        title = paste(input$sc_y, "vs", input$sc_x),
        x = input$sc_x,
        y = input$sc_y,
        colour = input$sc_color,
        caption = "Source: DIG.csv. Patients with missing values are omitted"
      ) +
      theme_light()
    
    if (input$sc_lines){
      p <- p + geom_smooth(method = "lm", formula = y~x, se=FALSE)
    }
    
    ggplotly(p)
  })
  
  #2c three numeric variables 3D,  source of the function 3d https://plotly-r.com/d-charts
  output$scatter3d_plot <- renderPlotly({
    validate(need(input$x3d != input$y3d &&
                    input$x3d != input$z3d &&
                    input$y3d != input$z3d,
                  "Choose three different numeric variables."))
    
    d <- data.frame(
      x = dig.df[[input$x3d]],
      y = dig.df[[input$y3d]],
      z = dig.df[[input$z3d]],
      group = "All patients"
    )
    #optional color for points
    if( input$color3d != "None"){
      d$group <- as.character(dig.df[[input$color3d]])
    }
    
    d$group <- ifelse(is.na(d$group), "Missing", d$group)
    d <- d %>% filter(!is.na(x) & !is.na(y) & !is.na(z))
    
    #rotable 3D scatter plot
    if( input$color3d == "None"){
      p <- plot_ly(d, x= ~x, y= ~y, z= ~z,
                   type = "scatter3d", mode = "markers",
                   marker = list(size = 3, opacity = 0.6, color = "darkred"))
    } else {
      p <- plot_ly(d, x= ~x, y= ~y, z= ~z, color = ~group, colors = "Set2",
                   type = "scatter3d", mode = "markers",
                   marker = list(size = 3, opacity = 0.6))
    }
    
    p %>% layout(scene = list(
    xaxis= list(title = input$x3d),
    yaxis= list(title = input$y3d),
    zaxis= list(title = input$z3d)
    ))
  })
  
  #data for two variables
  pair_data <- reactive({
    validate(
      need(input$pair_x != input$pair_y, "Choose two different variables"),
      need(input$pair_colour == "None" || (input$pair_colour != input$pair_x && input$pair_colour != input$pair_y),
           "The colour variable must be different from variables 1 and 2")
    )
    prepare_pair(dig.df, input$pair_x, input$pair_y, input$pair_colour)
  })
  
  output$pair_plot <- renderPlotly({
    p <-plot_two_variables(pair_data(), input$pair_x, input$pair_y, input$pair_colour, input$pair_lines)
    ggplotly(p)
  })
  
  #description of selected variables
  output$pair_x_info <- renderText({variable_description(input$pair_x)})
  output$pair_y_info <- renderText ({variable_description(input$pair_y)})
  output$pair_colour_info <- renderText ({variable_description(input$pair_colour)})
}

