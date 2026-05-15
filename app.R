# Loading all required libraries for UI, interactivity, and data wrangling 
library(shiny) 
library(shinydashboard) 
library(readxl) 
library(dplyr) 
library(ggplot2) 
library(plotly) 
library(glue) 
# Loading the Dataset 
offender_data <- 
  read_excel("Data_Tables_Alleged_Offender_Incidents_Visualisation_Year_Ending_December_2024_0.xl
sx", 
             sheet = "Table 01", skip = 5) 
victim_data <- 
  read_excel("Data_Tables_Victim_Reports_Visualisation_Year_Ending_December_2024.xlsx", 
             sheet = "Table 01", skip = 5) 
family_data <- 
  read_excel("Data_Tables_Family_Incidents_Visualisation_Year_Ending_December_2024.xlsx", 
             sheet = "Table 01", skip = 5) 
colnames(offender_data) <- c("Year", "Month", "Category", "Subcategory", "Offence", "Offender_Count", 
                             "Rate_per_100k") 
colnames(victim_data)   <- c("Year", "Month", "Category", "Subcategory", "Offence", "Victim_Count", 
                             "Rate_per_100k") 
colnames(family_data)   <- c("Year", "Month", "Category", "Subcategory", "Incident_Count", 
                             "Rate_per_100k") 
# Here I defined the UI layout 
ui <- dashboardPage( 
  dashboardHeader(title = "Crime Data Dashboard"), 
  dashboardSidebar( 
    sidebarMenu( 
      menuItem("Offender Trends", tabName = "offender", icon = icon("user-secret")), 
      menuItem("Victim Reports", tabName = "victim", icon = icon("user")), 
      menuItem("Family Summary", tabName = "family", icon = icon("house")) 
    ) 
  ), 
  dashboardBody( 
    tags$head(tags$style(HTML(" 
.content-wrapper { overflow: hidden; } 
.caption { font-size: 14px; color: #444; margin-top: 10px; } 
.cite { font-size: 12px; color: #666; font-style: italic; margin-top: 5px; } 
"))), 
    tabItems( 
      tabItem(tabName = "offender", 
              box(width = 12, title = "Filter Options", solidHeader = TRUE, status = "primary", 
                  fluidRow( 
                    column(6, selectInput("off_year", "Select Year:", choices = unique(offender_data$Year))), 
                    column(6, selectInput("off_cat", "Select Category:", choices = 
                                            unique(offender_data$Category))) 
                  ) 
              ), 
              box(width = 12, title = "Offender Count by Offence Type", solidHeader = TRUE, status = 
                    "primary", 
                  plotlyOutput("offenderPlot", height = "400px"), 
                  htmlOutput("offenderCaption"), 
                  HTML("<div class='cite'>Crime Statistics Agency. (2024). <i>Latest Victorian crime data: 
Year ending December 2024</i>. <a href='https://www.crimestatistics.vic.gov.au/crime-statistics/latest
victorian-crime-data/download-data' target='_blank'>https://www.crimestatistics.vic.gov.au/crime
statistics/latest-victorian-crime-data/download-data</a></div>") 
              ) 
      ), 
      tabItem(tabName = "victim", 
              box(width = 12, title = "Filter Options", solidHeader = TRUE, status = "warning", 
                  selectInput("vic_year", "Select Year:", choices = unique(victim_data$Year)) 
              ), 
              box(width = 12, title = "Victim Count by Offence Type", solidHeader = TRUE, status = 
                    "warning", 
                  plotlyOutput("victimPlot", height = "400px"), 
                  htmlOutput("victimCaption"), 
                  HTML("<div class='cite'>Crime Statistics Agency. (2024). <i>Latest Victorian crime data: 
Year ending December 2024</i>. <a href='https://www.crimestatistics.vic.gov.au/crime-statistics/latest
victorian-crime-data/download-data' target='_blank'>https://www.crimestatistics.vic.gov.au/crime
statistics/latest-victorian-crime-data/download-data</a></div>") 
              ) 
      ), 
      tabItem(tabName = "family", 
              box(width = 12, title = "Family Incident Rates", solidHeader = TRUE, status = "info", 
                  plotlyOutput("familyPlot", height = "450px"), 
                  HTML("<div class='caption'>This chart displays the rate of family-related criminal incidents 
by subcategory across Victoria.</div>"), 
                  HTML("<div class='cite'>Crime Statistics Agency. (2024). <i>Latest Victorian crime data: 
Year ending December 2024</i>. <a href='https://www.crimestatistics.vic.gov.au/crime-statistics/latest
victorian-crime-data/download-data' target='_blank'>https://www.crimestatistics.vic.gov.au/crime
statistics/latest-victorian-crime-data/download-data</a></div>") 
              ) 
      ) 
    ) 
  ) 
) 
# Defining server logic 
server <- function(input, output, session) { 
  output$offenderPlot <- renderPlotly({ 
    df <- offender_data %>% 
      filter(Year == input$off_year, Category == input$off_cat) %>% 
      group_by(Offence) %>% 
      summarise(Total = sum(Offender_Count, na.rm = TRUE)) %>% 
      arrange(desc(Total)) 
    gg <- ggplot(df, aes(x = reorder(Offence, Total), y = Total, fill = Offence)) + 
      geom_col(show.legend = FALSE) + 
      coord_flip() + 
      labs(x = "Offence", y = "Total Offenders", title = paste("Offenders in", input$off_year, "-", 
                                                               input$off_cat)) 
    ggplotly(gg) 
  }) 
  output$offenderCaption <- renderUI({ 
    df <- offender_data %>% 
      filter(Year == input$off_year, Category == input$off_cat) %>% 
      group_by(Offence) %>% 
      summarise(Total = sum(Offender_Count, na.rm = TRUE)) %>% 
      arrange(desc(Total)) 
    top <- df$Offence[1] 
    topVal <- df$Total[1] 
    HTML(glue("<div class='caption'>In {input$off_year}, the highest number of alleged offenders under 
'{input$off_cat}' was for <b>{top}</b> with <b>{topVal}</b> incidents.</div>")) 
  }) 
  output$victimPlot <- renderPlotly({ 
    df <- victim_data %>% 
      filter(Year == input$vic_year) %>% 
      group_by(Offence) %>% 
      summarise(Total = sum(Victim_Count, na.rm = TRUE)) %>% 
      arrange(desc(Total)) 
    gg <- ggplot(df, aes(x = reorder(Offence, Total), y = Total, fill = Offence)) + 
      geom_col(show.legend = FALSE) + 
      coord_flip() + 
      labs(x = "Offence", y = "Total Victims", title = paste("Victims in", input$vic_year)) 
    ggplotly(gg) 
  }) 
  output$victimCaption <- renderUI({ 
    df <- victim_data %>% 
      filter(Year == input$vic_year) %>% 
      group_by(Offence) %>% 
      summarise(Total = sum(Victim_Count, na.rm = TRUE)) %>% 
      arrange(desc(Total)) 
    top <- df$Offence[1] 
    topVal <- df$Total[1] 
    HTML(glue("<div class='caption'>In {input$vic_year}, <b>{top}</b> was the leading offence reported 
by victims, accounting for <b>{topVal}</b> incidents.</div>")) 
  }) 
  output$familyPlot <- renderPlotly({ 
    gg <- ggplot(family_data, aes(x = Subcategory, y = Rate_per_100k, fill = Subcategory)) + 
      geom_col(show.legend = FALSE) + 
      coord_flip() + 
      labs(x = "Subcategory", y = "Rate per 100k", title = "Family Incident Rates") 
    ggplotly(gg) 
  }) 
} 
# In this final step, I launched the Shiny app using the defined UI and server logic 
shinyApp(ui, server) 