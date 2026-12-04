library(tidyverse)
library(readr)
library(shiny)
library(shinydashboard)
library(plotly)
library(ggplot2)
library(DT)
library(bslib)
library(survival)


# Now I am changing the appearance of the shinyapp, using Hadley Wickhams book mastering ShinyApp.
#Found the unique colour and font using bs_theme_preview() in Hadleys Wickhams book

theme <- bs_theme(
  bg = "white", fg = "black", primary = "#E7AB2A", base_font = font_google("Lato"))


#User interface--------------

ui<- navbarPage(
  
  #specifying instructions for my nabar for dark mode to work.
  navbar_options = navbar_options(theme = "auto"),
   
  title = "The DIG (Digitalis Investigation Group) Trial",
  
  theme = theme,
  
  #Changing it to have a navigation bar on the top, with a dropdown menu, from Hadley Wickhams book chapter 6.3
  
  navbarMenu(
    "Home",
    tab_home_ui(),
    tab_summary_ui(),
    tab_preview_ui()
  ),
    
    #tab 2: compare variables, tab_variables
   navbarMenu(
  "Compare Variables",
    tab_compare_categorical_ui(),
    tab_compare_numeric2d_ui(),
    tab_compare_numeric3d_ui(),
    tab_compare_pair_ui()
  ),
    
    #tab 3: survival, tab_survival

    tab_survival_ui(),
  
  #Making Dark mode work for the navigation bar, using bslib package and ShinyApp link
  nav_spacer(),
  nav_item(input_dark_mode(id = "mode"))
)


#create server
server <- function(input, output){
  tab_variables_server(input, output)
  tab_compare_server(input, output)
  tab_survival_server(input, output)
}

shinyApp(ui, server)

