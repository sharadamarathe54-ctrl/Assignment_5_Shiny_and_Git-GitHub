library(shiny)
library(shinydashboard)

dig <- read.csv("C:/Users/Sharada/Downloads/DIG-1.csv")

ui <- dashboardPage(
  dashboardHeader(title = "DIG Trial"),
  dashboardSidebar(disable = TRUE),
  
  dashboardBody(
    h2("DIG Trial Dashboard"),
    
    fluidRow(
      valueBoxOutput("total", width = 4),
      valueBoxOutput("digoxin", width = 4),
      valueBoxOutput("placebo", width = 4)
    )
  )
)

server <- function(input, output) {
  
  trt <- tolower(trimws(as.character(dig$TRTMT)))
  
  output$total <- renderValueBox({
    valueBox(
      nrow(dig),
      "Total Patients",
      icon = icon("users"),
      color = "aqua"
    )
  })
  
  output$digoxin <- renderValueBox({
    valueBox(
      sum(trt %in% c("1", "digoxin", "treatment")),
      "Digoxin",
      icon = icon("medkit"),
      color = "blue"
    )
  })
  
  output$placebo <- renderValueBox({
    valueBox(
      sum(trt %in% c("0", "placebo")),
      "Placebo",
      icon = icon("user"),
      color = "green"
    )
  })
}

shinyApp(ui, server)