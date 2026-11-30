# tab variables

tab_variables_ui <- function(){
  
  tabPanel(
    "title",
    fluidRow(
      box(
        width = 12, title = "var tab", status = "primary", solidHeader = TRUE, 
        "tab develompment"
      )
    )
  )
}

tab_variables_server <- function(input,output){
  
}