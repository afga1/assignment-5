# Tab2 compare variables, calculations are in function.R

#numeric variables offered in panel 2 and 3 (KLevel is not included)
numeric_choices <- c("AGE", "BMI", "CREAT", "HEARTRTE", "DIABP", "SYSBP", 
                     "EJF_PER", "CHFDUR", "CHESTX")

#Interface
#2a any two variable
# any variable on the axes but not ID
pair_choices <- names(dig.df)[names(dig.df) != "ID"]
  
#compare any variable interface
tab_compare_pair_ui <- function(){
  
  tabPanel(
    "Relationship Between Two Variables",
    h3("Compare Any Two Variables"),
    
    fluidRow(
      column(width = 4,
             wellPanel(
               selectInput( "pair_x", "Variable 1 (x axis)", choices = pair_choices, selected = "AGE"),
               textOutput("pair_x_info"),
               br(),
               selectInput("pair_y", "Variable 2 (y axis):", choices = pair_choices, selected = "TRTMT"),
               textOutput("pair_y_info"),
               br(),
               uiOutput("pair_extra_controls")
             )
      ),
      column(width = 8, plotlyOutput("pair_plot"))
    ),
    #summary table selection
    uiOutput("pair_table_ui")
  )
}

#2b, three numeric variables - 3d scatter plot
tab_compare_numeric3d_ui <- function(){
  
  tabPanel(
    "Numeric (3D) Plot",
    h3("Compare Three Numeric Variables"),
    
    fluidRow(
      column(width = 4,
             wellPanel(
               selectInput( "x3d", "x axis:", choices = numeric_choices, selected = "AGE"),
               textOutput("x3d_info"),
               br(),
               selectInput("y3d", "Y axis:", choices = numeric_choices, selected = "BMI"),
               textOutput("y3d_info"),
               br(),
               selectInput("z3d", "z axis:", choices = numeric_choices, selected = "SYSBP"),
               textOutput("z3d_info"),
               br(),
               #None give points the same colour
               selectInput("color3d", "Colour by:", choices = c("None", binary_vars), selected = "None"),
               textOutput("color3d_info"),
               br(),
               helpText("Drag to rotate, this 3D tool can only be used for numeric variables.")
             )
      ),
      column(width = 8, plotlyOutput("scatter3d_plot", height = "700px"))
    )
  )
}


#Server
tab_compare_server <- function(input,output){
  
  #reactive to type of feature
  pair_type <- reactive({
    x_num <- is.numeric(dig.df[[input$pair_x]])
    y_num <- is.numeric(dig.df[[input$pair_y]])
    
    if(x_num && y_num){
      "num_num"
    } else if(x_num != y_num){
      "cat_num"
    }else{
      "cat_cat"
    }
  })
  
  #controls on comparison type
  
  output$pair_extra_controls <- renderUI({
    ptype <- pair_type()
    
    if(ptype == "num_num"){
      tagList(
        selectInput("pair_colour", "Colour_by", choices = c("None", categorical_variables), selected = "None"),
        textOutput("pair_colour_info"),
        br(),
        selectInput("pair_panel", "Panels - optional", choices = c("None", binary_vars), selected = "None"),
        textOutput("pair_panel_info"),
        br(),
        checkboxInput( "pair_lines", "Show Fitted Lines", value = FALSE)
      )
    } else if (ptype == "cat_num"){
      tagList(
        selectInput("pair_colour", "split by/ colour by - optional", choices = c("None", binary_vars), selected = "None"),
        textOutput("pair_colour_info"),
        br(),
        helpText("Grouping variable creates separate panel and summary rows for each category")
      )
    } else{
      tagList(
        selectInput("pair_panel", "split by/ colour by - optional", choices = c("None", binary_vars), selected = "None"),
        textOutput("pair_panel_info"),
        br(),
        helpText("Percentage calculated for each category of the first variable")
      )
    }
  })
  
  #Reactive data
  pair_data <- reactive({
    ptype <- pair_type()
    
    colour_var <- if(ptype %in% c("num_num", "cat_num") && !is.null(input$pair_colour)){
      input$pair_colour
    } else{
      "None"
    }
    panel_var <- if(ptype %in% c("num_num", "cat_cat") && !is.null(input$pair_panel)){
      input$pair_panel
    } else{
      "None"
    }
    
    prepare_pair(dig.df, input$pair_x, input$pair_y, colour_var, panel_var)
  })
  
output$pair_plot <-renderPlotly({
  ptype <-pair_type()
  
  colour_var <- if(ptype %in% c("num_num", "cat_num") && !is.null(input$pair_colour)){
    input$pair_colour
  } else{
    "None"
  }
  panel_var <- if(ptype %in% c("num_num", "cat_cat") && !is.null(input$pair_panel)){
    input$pair_panel
  } else{
    "None"
  }
  show_lines <- if(ptype == "num_num"){
    isTRUE(input$pair_lines)
  } else{
    FALSE
  }
  
  p <- plot_two_variables(
    pair_data(),
    input$pair_x,
    input$pair_y,
    colour_var,
    panel_var,
    show_lines
  )
  ggplotly(p)
  })

#summary table for cat -cat and cat-cont
output$pair_table_ui <- renderUI({
  if(pair_type() != "num_num"){
    fluidRow(
      box(
        width = 12,
        h4("summary Table"),
        dataTableOutput("pair_table")
      )
    )
  }
})
  
#render summary table
output$pair_table <- renderDataTable({
 ptype <- pair_type()
 
 if (ptype == "cat_cat"){
   panel_var <- if(!is.null(input$pair_panel)){
     input$pair_panel
   } else{
     "None"
   }
   table_df <- as.data.frame(comparison_table(dig.df, input$pair_x, input$pair_y, panel_var))
   names(table_df) <- c( 
     ifelse(panel_var == "None", "Panel", panel_var),
     input$pair_x,
     input$pair_y,
     "Number of Patients",
     "Percentage (%)"
     )
   table_df
 } else if (ptype == "cat_num"){
   colour_var <-  if(!is.null(input$pair_colour)){
     input$pair_colour
   } else{
     "None" 
 }
 cat_num_summary_table (pair_data(), input$pair_x, input$pair_y, colour_var)
 }
})

#codebook description 
output$pair_x_info <- renderText({variable_description(input$pair_x)})
output$pair_y_info <- renderText ({variable_description(input$pair_y)})
output$pair_colour_info <- renderText ({variable_description(input$pair_colour)})
output$pair_panel_info <- renderText ({variable_description(input$pair_panel)})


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
  
  #codebook description 
  output$x3d_info <- renderText({variable_description(input$x3d)})
  output$y3d_info <- renderText ({variable_description(input$y3d)})
  output$z3d_info <- renderText ({variable_description(input$z3d)})
  output$color3d_info <- renderText ({variable_description(input$color3d)})
}



