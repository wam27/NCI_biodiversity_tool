library(shiny)
library(shinydashboard)

source("global.R")
source("modules/mod_summary.R")
source("modules/mod_richness_map.R")
source("modules/mod_iucn.R")

ui <- dashboardPage(
  
  dashboardHeader(title = "NCI Bird Conservation Dashboard"),
  
  dashboardSidebar(
    
    radioButtons(
      "richness_source",
      "Richness estimation method",
      choices = c(
        "Species ranges (modelled)" = "range",
        "Occurrences (observations)" = "occ"
      ),
      selected = "range"
    ),
    
    hr(),
    
    selectInput(
      "country_filter",
      "Country:",
      choices = "All"
    ),
    
    selectInput(
      "iucn_filter",
      "IUCN Category:",
      choices = "All"
    ),
    
    hr(),
    
    sidebarMenu(
      menuItem("Overview", tabName = "summary", icon = icon("chart-bar")),
      menuItem("Richness Maps", tabName = "maps", icon = icon("globe")),
      menuItem("IUCN Analysis", tabName = "iucn", icon = icon("paw"))
    )
  ),
  
  dashboardBody(
    tabItems(
      
      tabItem(
        tabName = "summary",
        mod_summary_ui("summary")
      ),
      
      tabItem(
        tabName = "maps",
        mod_richness_map_ui("map")
      ),
      
      tabItem(
        tabName = "iucn",
        mod_iucn_ui("iucn")
      )
      
    )
  )
)

server <- function(input, output, session) {
  
  #-------------------------------------------------
  # DATA SOURCE SWITCH
  #-------------------------------------------------
  
  bird_data <- reactive({
    bird_data_sources[[input$richness_source]]
  })
  
  #-------------------------------------------------
  # UPDATE FILTER OPTIONS DYNAMICALLY
  #-------------------------------------------------
  
  observe({
    
    df <- bird_data()
    
    updateSelectInput(
      session,
      "country_filter",
      choices = c("All", sort(unique(df$pais)))
    )
    
    updateSelectInput(
      session,
      "iucn_filter",
      choices = c("All", sort(unique(df$iucn)))
    )
    
  })
  
  #-------------------------------------------------
  # FILTERED DATA
  #-------------------------------------------------
  
  filtered_data <- reactive({
    
    df <- bird_data()
    
    if (input$country_filter != "All") {
      df <- df |> filter(pais == input$country_filter)
    }
    
    if (input$iucn_filter != "All") {
      df <- df |> filter(iucn == input$iucn_filter)
    }
    
    df
    
  })
  
  #-------------------------------------------------
  # MODULE SERVERS
  #-------------------------------------------------
  
  mod_summary_server("summary", filtered_data)
  mod_richness_map_server("map", filtered_data)
  mod_iucn_server("iucn", filtered_data)
  
}

shinyApp(ui, server)