library(shiny)
library(shinydashboard)
source("global.R")
source("modules/mod_summary.R")
source("modules/mod_richness_map.R")
source("modules/mod_iucn.R")
source("modules/mod_endemic.R")

# ─────────────────────────────────────────────────────────────────────────────
# CSS
# ─────────────────────────────────────────────────────────────────────────────
mol_css <- "

  /* ── Reset body & layout ── */
  body, html { height: 100%; margin: 0; font-family: 'Segoe UI', Arial, sans-serif; }
  .wrapper { height: 100vh; overflow: hidden; }

  /* ── Header ── */
  .main-header .logo {
    background-color: #1a1a2e !important;
    font-weight: 700;
    font-size: 15px;
    letter-spacing: 0.5px;
    color: #e0e0e0 !important;
  }
  .main-header .navbar { background-color: #1a1a2e !important; }
  .main-header .navbar .sidebar-toggle { color: #e0e0e0 !important; }

  /* ── Sidebar ── */
  .main-sidebar {
    background-color: #16213e !important;
    width: 260px !important;
  }
  .sidebar { padding: 10px 12px; }
  .sidebar label {
    color: #a0b4c8 !important;
    font-size: 11px;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.6px;
    margin-bottom: 3px;
  }
  .sidebar .form-control, .sidebar .selectize-input {
    background-color: #0f3460 !important;
    border: 1px solid #1a4a7a !important;
    color: #e0e0e0 !important;
    border-radius: 4px;
    font-size: 12px;
  }
  .sidebar .selectize-dropdown {
    background-color: #0f3460 !important;
    color: #e0e0e0 !important;
    border: 1px solid #1a4a7a !important;
  }
  .sidebar .selectize-dropdown .option:hover { background-color: #1a4a7a !important; }
  .sidebar hr {
    border-color: #1a4a7a;
    margin: 10px 0;
  }
  .sidebar .section-title {
    color: #4fc3f7;
    font-size: 10px;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 1px;
    margin: 12px 0 6px 0;
  }
  
  /* ── Sidebar value boxes ── */
  .sidebar .small-box {
  margin-bottom: 6px !important;
  border-radius: 4px !important;
  }
  
  .sidebar .small-box h3 { font-size: 22px !important; }
  .sidebar .small-box .inner { padding: 8px 10px !important; }
  .sidebar .small-box .icon i { font-size: 40px !important; top: 8px !important; }

  /* ── Checkboxes ── */
  .sidebar .checkbox label { color: #a0b4c8 !important; font-size: 12px; }
  .sidebar .checkbox input[type='checkbox'] { accent-color: #4fc3f7; }

  /* ── Radio buttons ── */
  .sidebar .radio label { color: #a0b4c8 !important; font-size: 12px; }

  /* ── Content area — no padding, full height ── */
  .content-wrapper {
    background-color: #0d1b2a !important;
    margin-left: 260px !important;
    padding: 0 !important;
    height: calc(100vh - 50px);
    overflow: hidden;
  }

  /* ── Tab bar ── */
  .nav-tabs-custom {
    background-color: #1a1a2e !important;
    border-bottom: 2px solid #0f3460 !important;
    margin-bottom: 0 !important;
  }
  .nav-tabs-custom > .nav-tabs { border-bottom: none !important; }
  .nav-tabs-custom > .nav-tabs > li > a {
    color: #a0b4c8 !important;
    font-size: 12px;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.5px;
    padding: 10px 18px;
    border: none !important;
    background: transparent !important;
  }
  .nav-tabs-custom > .nav-tabs > li.active > a {
    color: #4fc3f7 !important;
    border-bottom: 3px solid #4fc3f7 !important;
    background: transparent !important;
  }
  .nav-tabs-custom > .nav-tabs > li > a:hover {
    color: #e0e0e0 !important;
    background-color: #0f3460 !important;
  }
  .tab-content { padding: 0 !important; }

  /* ── Map tab — full height ── */
  #map-map {
    height: calc(100vh - 92px) !important;
    width: 100% !important;
  }

  /* ── Other tabs — scrollable ── */
  .tab-pane { overflow-y: auto; max-height: calc(100vh - 92px); padding: 15px; }
  .tab-pane:first-child { padding: 0; overflow: hidden; }

  /* ── Boxes ── */
  .box {
    background-color: #16213e !important;
    border: 1px solid #1a4a7a !important;
    border-radius: 6px;
    box-shadow: none !important;
  }
  .box-header {
    background-color: #1a2a4a !important;
    color: #4fc3f7 !important;
    border-bottom: 1px solid #1a4a7a !important;
    padding: 8px 12px;
    font-size: 12px;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.5px;
  }
  .box-body { padding: 10px; color: #e0e0e0; }

  /* ── Value boxes ── */
  .small-box {
    border-radius: 6px !important;
    background-color: #0f3460 !important;
  }
  .small-box h3 { color: #4fc3f7 !important; font-size: 28px !important; }
  .small-box p  { color: #a0b4c8 !important; font-size: 11px !important; }
  .small-box .icon { color: #1a4a7a !important; }

  /* ── Plotly backgrounds ── */
  .js-plotly-plot .plotly { background: transparent !important; }

  /* ── Scrollbar styling ── */
  ::-webkit-scrollbar { width: 5px; }
  ::-webkit-scrollbar-track { background: #0d1b2a; }
  ::-webkit-scrollbar-thumb { background: #1a4a7a; border-radius: 3px; }

  /* ── Leaflet attribution ── */
  .leaflet-control-attribution { font-size: 9px; }
"

# ─────────────────────────────────────────────────────────────────────────────
# UI
# ─────────────────────────────────────────────────────────────────────────────
ui <- dashboardPage(

  skin = "black",

  dashboardHeader(title = tags$span(
    tags$img(src = "", height = "0px"),
    "NCI Bird Conservation"
  )),

  # ── Sidebar — controls only ─────────────────────────────────────────────────
  dashboardSidebar(
    width = 260,

    tags$div(class = "sidebar",

      # Data source
      tags$div(class = "section-title", "Data source"),
      radioButtons("richness_source", label = NULL,
                   choices  = c("Species ranges" = "range",
                                "Occurrences"    = "occ"),
                   selected = "range"),

      hr(),

      # Spatial layer
      tags$div(class = "section-title", "Area of Interest"),
      selectInput("layer_sel", label = NULL,
                  choices  = setNames(LAYER_IDS, LAYER_LABELS),
                  selected = "pa"),
      
      tags$div(
        style = "margin-top: 8px;",
        checkboxInput("native_only",  "Native", value = FALSE)
      ),

      hr(),

      # Species filters
      tags$div(class = "section-title", "Species filters"),

      tags$label("IUCN Category"),
      selectInput("iucn_filter", label = NULL, choices = "All"),

      tags$label("Range size"),
      selectInput("range_filter", label = NULL,
                  choices  = setNames(names(RANGE_LABELS), RANGE_LABELS),
                  selected = "all"),

      tags$div(
        style = "margin-top: 8px;",
        checkboxInput("endemic_only", "Endemics",        value = FALSE)
      ),
      
      hr(),
      tags$div(class = "section-title", "Layer statistics"),
      conditionalPanel(
        condition = "input.main_tabs == 'maps'",
        tags$div(
          style = "margin-top: 4px;",
          valueBoxOutput("vbox_total",   width = 12),
          valueBoxOutput("vbox_endemic", width = 12),
          valueBoxOutput("vbox_rr",      width = 12),
          valueBoxOutput("vbox_threat",  width = 12)
        )
      )
    )
  ),

  # ── Body ────────────────────────────────────────────────────────────────────
  dashboardBody(

    tags$head(tags$style(HTML(mol_css))),

    tabsetPanel(
      id   = "main_tabs",
      type = "tabs",

      # ── Richness Map — full bleed ──────────────────────────────────────────
      tabPanel(
        title = tagList(icon("globe"), " Richness Map"),
        value = "maps",
        mod_richness_map_ui("map")
      ),
      
      # ── IUCN Analysis ─────────────────────────────────────────────────────
      tabPanel(
        title = tagList(icon("paw"), " IUCN Analysis"),
        value = "iucn",
        tags$div(style = "padding: 15px;", mod_iucn_ui("iucn"))
      ),


      # ── Endemics & Range ──────────────────────────────────────────────────
      tabPanel(
        title = tagList(icon("map-pin"), " Restricted Range"),
        value = "endemic",
        tags$div(style = "padding: 15px;", mod_endemic_ui("endemic"))
      )
    )
  )
)

# ─────────────────────────────────────────────────────────────────────────────
# SERVER
# ─────────────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Active dataset ──────────────────────────────────────────────────────────
  bird_data <- reactive({
    bird_data_sources[[input$richness_source]]
  })

  # ── Update IUCN dropdown ───────────────────────────────────────────────────
  observe({
    df <- bird_data()
    updateSelectInput(session, "iucn_filter",
                      choices = c("All", sort(unique(na.omit(df$iucn_group)))))
  })

  # ── Single filtered reactive ───────────────────────────────────────────────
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
  
  # Pull them out of the map module and render globally
  output$vbox_total <- renderValueBox({
    n <- n_distinct(layer_filtered()$sci_name)
    valueBox(n, "Total species", icon = icon("dove"), color = "blue")
  })
  output$vbox_endemic <- renderValueBox({
    n <- n_distinct(layer_filtered()$sci_name[layer_filtered()$endemic == TRUE])  # fix
    valueBox(n, "Endemic species", icon = icon("map-pin"), color = "green")
  })
  output$vbox_rr <- renderValueBox({
    n <- n_distinct(layer_filtered()$sci_name[layer_filtered()$range_area_km2 < 50000])
    valueBox(n, "Range-restricted", icon = icon("compress-arrows-alt"), color = "orange")
  })
  output$vbox_threat <- renderValueBox({
    n <- n_distinct(layer_filtered()$sci_name[
      layer_filtered()$iucn_group == "Threatened"])
    valueBox(n, "Threatened", icon = icon("exclamation-triangle"), color = "red")
  })

  # ── Module servers ─────────────────────────────────────────────────────────
  mod_richness_map_server("map", layer_filtered, reactive(input$layer_sel))
  mod_iucn_server("iucn",       data = layer_filtered, layer_sel = reactive(input$layer_sel))
  mod_endemic_server("endemic", data = layer_filtered, layer_sel = reactive(input$layer_sel))
}

shinyApp(ui, server)
