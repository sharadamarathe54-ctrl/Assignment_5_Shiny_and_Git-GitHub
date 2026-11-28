
ui <- dashboardPage(
  
  dashboardHeader(title = "DIG Trial"),
  
  dashboardSidebar(
    
    sidebarMenu(
      menuItem("Overview", tabName = "overview",
               icon = icon("dashboard")),
      menuItem("Baseline", tabName = "baseline",
               icon = icon("users")),
      menuItem("Clinical Outcomes", tabName = "outcomes",
               icon = icon("heartbeat")),
      menuItem("Mortality Over Time", tabName = "mortality",
               icon = icon("line-chart"))
    ),
    
    hr(),
    
    radioButtons("SEX", "Filter by Sex:",
                 choices = c("All", "Male", "Female")),
    
    sliderInput("age_range", "Age Range:",
                min = 20, max = 90,
                value = c(20, 90))
  ),
  
  dashboardBody(
    
    tabItems(
      
      # TAB 1: OVERVIEW
      tabItem(tabName = "overview",
              
              h2("DIG Trial Overview"),
              
              fluidRow(
                valueBoxOutput("total", width = 4),
                valueBoxOutput("digoxin", width = 4),
                valueBoxOutput("placebo", width = 4)
              ),
              
              fluidRow(
                box(title = "Treatment Distribution",
                    width = 12,
                    plotOutput("plot1", height = "350px"))
              )
      ),
      
      # TAB 2: BASELINE
      tabItem(tabName = "baseline",
              
              h2("Baseline Characteristics"),
              
              fluidRow(
                box(title = "Q2: Baseline Comparison",
                    width = 12,
                    plotOutput("baseline_plot",
                               height = "600px"))
              )
      ),
      
      # TAB 3: CLINICAL OUTCOMES
      tabItem(tabName = "outcomes",
              
              h2("Clinical Outcomes"),
              
              fluidRow(
                box(title = "Q4: CVD and Mortality",
                    width = 6,
                    
                    selectInput("q4_group", "Treatment:",
                                choices = c("Both", "Placebo",
                                            "Treatment")),
                    
                    radioButtons("q4_display", "Display:",
                                 choices = c("Percent", "Count"),
                                 inline = TRUE),
                    
                    plotOutput("q4_plot", height = "350px")
                ),
                
                box(title = "Q5: Hospitalization",
                    width = 6,
                    
                    plotOutput("hospitalization_plot",
                               height = "450px")
                )
              )
      ),
      
      # TAB 4: MONTHLY MORTALITY
      tabItem(tabName = "mortality",
              
              h2("Monthly Mortality Risk"),
              
              fluidRow(
                box(width = 12,
                    
                    sliderInput("months", "Follow-up Months:",
                                min = 1, max = 59,
                                value = c(1, 59))
                )
              ),
              
              fluidRow(
                box(title = "Q9: Monthly Mortality Risk",
                    width = 6,
                    plotOutput("q9_plot", height = "350px")
                ),
                
                box(title = "Q10: Mortality by Treatment",
                    width = 6,
                    
                    checkboxGroupInput(
                      "q10_groups", "Show Treatment:",
                      choices = c("Placebo", "Treatment"),
                      selected = c("Placebo", "Treatment"),
                      inline = TRUE
                    ),
                    
                    plotOutput("q10_plot", height = "300px")
                )
              )
      )
    )
  )
)
