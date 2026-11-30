app: library(shiny)
library(shinydashboard)
library (tidyverse)
library (plotly)

#User interface--------------

ui<- dashboardPage(

  #create dashboard
  dashboardHeader(title = "Dig Trial Explorer"),
  
  #create tabs items
  dashboardSidebar(),
  
  dashboardBody(
    tabBox(
      width =12, id ="main_tabs",
      tab_variables_ui(),
      tab_compare_ui(),
      tab_survival_ui()
    )
  )
)

#create server
server <- function(input, output){
  tab_variables_server(input, output)
  tab_compare_server(input, output)
  tab_survival_server(input, output)
}

shinyApp(ui, server)