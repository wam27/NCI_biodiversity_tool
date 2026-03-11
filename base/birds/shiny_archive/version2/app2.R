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
      "richness_source", "Data source",
      choices  = c("Species ranges" = "range", "Occurrences" = "occ"),
      selected = "range"
    ),
    
    hr(),
    
    # ── Spatial layer ──────────────────────────────────────────────────────────
    selectInput("layer_sel", "Area of Interest",
                choices  = setNames(LAYER_IDS, LAYER_LABELS),
                selected = "pa"),
    
    checkboxInput("native_only",  "Native", value = FALSE),
    
    hr(),
    
    # ── Species filters ────────────────────────────────────────────────────────
    tags$br('Concern Targets'),
    
    selectInput("iucn_filter",    "IUCN Category", choices = "All"),
    
    
    selectInput("range_filter",   "Range size",
                choices  = setNames(names(RANGE_LABELS), RANGE_LABELS),
                selected = "all"),
    
    checkboxInput("endemic_only", "Endemics",        value = FALSE)
   
  ),
  
  dashboardBody(
    
    # ── Horizontal navigation bar ─────────────────────────────────────────────
    tags$head(tags$style(HTML("
      .nav-tabs-custom { margin-bottom: 0; }
      .nav-tabs-custom > .nav-tabs { border-bottom: 2px solid #3c8dbc; }
      .nav-tabs-custom > .nav-tabs > li.active > a {
        background-color: #3c8dbc;
        color: white;
        font-weight: bold;
      }
      .nav-tabs-custom > .nav-tabs > li > a {
        color: #3c8dbc;
        font-weight: 600;
      }
    "))),
    
    tabsetPanel(
      id = "main_tabs",
      type = "tabs",
      
      tabPanel(
        title = tagList(icon("chart-bar"), " Overview"),
        value = "summary",
        br(),
        mod_summary_ui("summary")
      ),
      
      tabPanel(
        title = tagList(icon("globe"), " Richness Maps"),
        value = "maps",
        br(),
        mod_richness_map_ui("map")
      ),
      
      tabPanel(
        title = tagList(icon("map-pin"), "Restricted Range"),
        value = "endemic",
        br(),
        mod_endemic_ui("endemic")
      ),
      
      tabPanel(
        title = tagList(icon("paw"), " IUCN Analysis"),
        value = "iucn",
        br(),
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
    updateSelectInput(session, "iucn_filter",
                      choices = c("All", sort(unique(df$iucn))))
  })


  
  # Single shared filter call used by all modules
  # Remove filtered_data reactive entirely, pass filters directly to filter_ranges
  layer_filtered <- reactive({
    filter_ranges(
      df              = bird_data(),
      layer_id        = input$layer_sel,
      range_filter    = input$range_filter,
      endemic_only    = isTRUE(input$endemic_only),
      seasonal_filter = if_else(isTRUE(input$native_only), "native", "all"),
      iucn_sel        = input$iucn_filter
    )
  })

  # ── Module servers ──────────────────────────────────────────────────────────
  mod_summary_server("summary", layer_filtered)
  mod_richness_map_server("map",     layer_filtered, reactive(input$layer_sel))
  mod_endemic_server("endemic",  layer_filtered, reactive(input$layer_sel))
  mod_iucn_server("iucn",       layer_filtered, reactive(input$layer_sel))
}

shinyApp(ui, server)
