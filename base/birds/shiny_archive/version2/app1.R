library(shiny)
library(shinydashboard)
source("global.R")
source("modules/mod_summary.R")
source("modules/mod_richness_map.R")
source("modules/mod_iucn.R")
source("modules/mod_endemic.R")

# ─────────────────────────────────────────────────────────────────────────────
ui <- dashboardPage(

  skin = "blue",

  dashboardHeader(title = "NCI Bird Conservation Dashboard"),

  dashboardSidebar(
    
    # ── Data source ────────────────────────────────────────────────────────────
    radioButtons(
      "richness_source",
      "Data source:",
      choices  = c("Species ranges" = "range",
                   "Occurrences"    = "occ"),
      selected = "range"
    ),
    
    hr(),
    
    # ── Spatial layer ──────────────────────────────────────────────────────────
    selectInput(
      "layer_sel",
      "Spatial layer:",
      choices  = setNames(LAYER_IDS, LAYER_LABELS),
      selected = "pa"
    ),
    
    hr(),
    
    # ── Species filters ────────────────────────────────────────────────────────
    tags$small(tags$b("Species filters")),
    tags$br(),
    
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
    
    selectInput(
      "range_filter",
      "Range size:",
      choices  = setNames(names(RANGE_LABELS), RANGE_LABELS),
      selected = "all"
    ),
    
    checkboxInput("endemic_only", "Endemics only",       value = FALSE),
    checkboxInput("native_only",  "Native only (1/1/≤3)", value = FALSE),
    
    hr(),
    
    sidebarMenu(
      menuItem("Overview",         tabName = "summary", icon = icon("chart-bar")),
      menuItem("Richness Maps",    tabName = "maps",    icon = icon("globe")),
      menuItem("Endemics & Range", tabName = "endemic", icon = icon("map-pin")),
      menuItem("IUCN Analysis",    tabName = "iucn",    icon = icon("paw"))
    )
  ),

  dashboardBody(
    tabItems(

      tabItem(tabName = "summary",
        mod_summary_ui("summary")
      ),

      tabItem(tabName = "maps",
        mod_richness_map_ui("map")
      ),

      tabItem(tabName = "endemic",
        mod_endemic_ui("endemic")
      ),

      tabItem(tabName = "iucn",
        mod_iucn_ui("iucn")
      )
    )
  )
)

# ─────────────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Active dataset ──────────────────────────────────────────────────────────
  bird_data <- reactive({
    bird_data_sources[[input$richness_source]]
  })

  # ── Update filter dropdowns dynamically ────────────────────────────────────
  observe({
    df <- bird_data()

    updateSelectInput(session, "country_filter",
                      choices = c("All", sort(unique(df$pais))))
    updateSelectInput(session, "iucn_filter",
                      choices = c("All", sort(unique(df$iucn))))
  })

  # ── Global filtered data (country + IUCN) ──────────────────────────────────
  filtered_data <- reactive({
    df <- bird_data()
    
    if (input$country_filter != "All") df <- df |> filter(pais == input$country_filter)
    if (input$iucn_filter    != "All") df <- df |> filter(iucn == input$iucn_filter)
    
    df
  })
  
  # Single shared filter call used by all modules
  layer_filtered <- reactive({
    filter_ranges(
      df              = filtered_data(),
      layer_id        = input$layer_sel,
      range_filter    = input$range_filter,
      endemic_only    = isTRUE(input$endemic_only),
      seasonal_filter = if_else(isTRUE(input$native_only), "native", "all")
    )
  })

  # ── Module servers ──────────────────────────────────────────────────────────
  mod_summary_server("summary", layer_filtered)
  mod_richness_map_server("map",     layer_filtered)
  mod_endemic_server("endemic",  layer_filtered)
  mod_iucn_server("iucn",       layer_filtered)
}

shinyApp(ui, server)
