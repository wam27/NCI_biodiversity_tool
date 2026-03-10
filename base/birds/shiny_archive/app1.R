library(shiny)
library(tidyverse)
library(sf)
library(rnaturalearth)
library(viridis)
library(plotly)
library(stringr)

#==============================
# LOAD DATA (runs once)
#==============================

BIRD_in_CA_ranges_ENM <- read.csv(
  "Data/Lists/List of Birds/Birds_ENM_CA_2466.csv",
  fileEncoding = "latin1"
)

BIRD_in_MCEPB_list <- read.csv(
  "Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv",
  fileEncoding = "latin1"
)

BIRD_join <- BIRD_in_CA_ranges_ENM %>%
  left_join(BIRD_in_MCEPB_list, by = "sci_name") %>%
  mutate(
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend)
  )

#==============================
# SPATIAL DATA
#==============================

pa_sf <- st_read("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp", quiet = TRUE)
pa_sf$CA_ID <- seq_len(nrow(pa_sf))

countries <- ne_countries(scale = "medium", returnclass = "sf")

#==============================
# UI
#==============================

ui <- fluidPage(
  titlePanel("Bird Diversity Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("country_map",
                  "Select region for richness map:",
                  choices = c("Mexico", "Northern Andes"))
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel("Family Diversity",
                 plotOutput("family_plot", height = 600)),
        
        tabPanel("Country Diversity",
                 plotOutput("country_plot", height = 600)),
        
        tabPanel("Population Trends",
                 plotlyOutput("pop_plot", height = 600)),
        
        tabPanel("Richness Map",
                 plotOutput("map_plot", height = 600)),
        
        tabPanel("Top 20 Protected Areas",
                 plotOutput("pa_bar_plot", height = 600)),
        
        tabPanel("IUCN Map",
                 plotOutput("iucn_map", height = 600)),
        
        tabPanel("IUCN Top 10 PAs",
                 plotOutput("iucn_bar", height = 600)),
        
        tabPanel("IUCN Overview",
                 plotlyOutput("iucn_donut", height = 600))
      )
    )
  )
)

#==============================
# SERVER
#==============================

server <- function(input, output) {
  
  #-----------------------------
  # FAMILY DIVERSITY
  #-----------------------------
  output$family_plot <- renderPlot({
    
    BIRD_join %>%
      distinct(sci_name, family) %>%
      count(family, sort = TRUE) %>%
      slice_max(n, n = 10) %>%
      ggplot(aes(x = reorder(family, n), y = n)) +
      geom_col(fill = "grey70") +
      coord_flip() +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Species Count")
  })
  
  
  #-----------------------------
  # COUNTRY DIVERSITY
  #-----------------------------
  output$country_plot <- renderPlot({
    
    BIRD_join %>%
      distinct(sci_name, País) %>%
      count(País, sort = TRUE) %>%
      ggplot(aes(x = reorder(País, n), y = n)) +
      geom_col(fill = "grey80") +
      coord_flip() +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Species Count")
  })
  
  
  #-----------------------------
  # POPULATION TRENDS (Treemap)
  #-----------------------------
  output$pop_plot <- renderPlotly({
    
    Pop_trends <- BIRD_join %>%
      distinct(sci_name, population_trend) %>%
      count(population_trend)
    
    plot_ly(
      data = Pop_trends,
      type = "treemap",
      labels = ~population_trend,
      values = ~n,
      parents = ""
    )
  })
  
  
  #-----------------------------
  # RICHNESS MAP
  #-----------------------------
  output$map_plot <- renderPlot({
    
    sp_per_pa <- BIRD_join %>%
      distinct(País, CA_ID, sci_name) %>%
      count(País, CA_ID)
    
    pa_sf2 <- merge(pa_sf, sp_per_pa, by = "CA_ID", all.x = TRUE)
    pa_sf2$n[is.na(pa_sf2$n)] <- 0
    
    if (input$country_map == "Mexico") {
      
      pa_sel <- pa_sf2 %>% filter(País.x == "México")
      countries_sel <- countries %>% filter(admin == "Mexico")
      
    } else {
      
      pa_sel <- pa_sf2 %>%
        filter(País.x %in% c("Colombia", "Ecuador", "Perú", "Bolivia"))
      
      countries_sel <- countries %>%
        filter(admin %in% c("Colombia", "Ecuador", "Peru", "Bolivia"))
    }
    
    ggplot() +
      geom_sf(data = countries_sel, fill = "grey90") +
      geom_sf(data = pa_sel, aes(fill = n), color = NA) +
      scale_fill_viridis_c(option = "turbo") +
      theme_minimal() +
      theme(axis.text = element_blank(),
            axis.title = element_blank())
  })
  
  
  #-----------------------------
  # TOP 20 PAs
  #-----------------------------
  output$pa_bar_plot <- renderPlot({
    
    BIRD_join %>%
      distinct(CA_ID, Nombre_1, sci_name) %>%
      count(Nombre_1, sort = TRUE) %>%
      slice_max(n, n = 20) %>%
      ggplot(aes(x = reorder(Nombre_1, n), y = n)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Species Count")
  })
  
  
  #-----------------------------
  # IUCN MAP
  #-----------------------------
  output$iucn_map <- renderPlot({
    
    iucn_per_pa <- BIRD_join %>%
      filter(!category %in% c("LC", "DD", "NT", "NE")) %>%
      distinct(CA_ID, sci_name) %>%
      count(CA_ID)
    
    pa_sf3 <- merge(pa_sf, iucn_per_pa, by = "CA_ID", all.x = TRUE)
    pa_sf3$n[is.na(pa_sf3$n)] <- 0
    
    countries_sel <- countries %>%
      filter(admin %in% c("Colombia", "Ecuador", "Peru", "Bolivia"))
    
    ggplot() +
      geom_sf(data = countries_sel, fill = "grey90") +
      geom_sf(data = pa_sf3, aes(fill = n), color = NA) +
      scale_fill_viridis_c(option = "rocket", direction = -1) +
      theme_minimal() +
      theme(axis.text = element_blank(),
            axis.title = element_blank())
  })
  
  
  #-----------------------------
  # IUCN TOP 10 PAs
  #-----------------------------
  output$iucn_bar <- renderPlot({
    
    BIRD_join %>%
      filter(!category %in% c("LC", "DD", "NT", "NE")) %>%
      distinct(CA_ID, Nombre_1, sci_name) %>%
      count(Nombre_1, sort = TRUE) %>%
      slice_max(n, n = 10) %>%
      ggplot(aes(x = reorder(Nombre_1, n), y = n)) +
      geom_col(fill = "firebrick") +
      coord_flip() +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Threatened Species Count")
  })
  
  
  #-----------------------------
  # IUCN DONUT
  #-----------------------------
  output$iucn_donut <- renderPlotly({
    
    iucn_summary <- BIRD_join %>%
      distinct(sci_name, category) %>%
      count(category)
    
    plot_ly(
      iucn_summary,
      labels = ~category,
      values = ~n,
      type = "pie",
      hole = 0.5
    )
  })
}

#==============================
# RUN APP
#==============================

shinyApp(ui, server)