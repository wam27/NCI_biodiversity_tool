library(shiny)
library(shinydashboard)
library(openxlsx)
library(writexl)
source("global.R")
#source("build_comprehensive_excel_v2.R")
#source("extract_report_stats.R")
source("modules/mod_richness_map.R")
source("modules/mod_iucn.R")
source("modules/mod_endemic.R")

#setwd("//NASWIL/home/NCI_2026")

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

  /* ── Content area ── */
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

  /* ── Map tab ── */
  #map-map {
    height: calc(100vh - 92px) !important;
    width: 100% !important;
  }

  /* ── Other tabs ── */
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

  /* ── Scrollbar ── */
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

  # ── Sidebar ─────────────────────────────────────────────────────────────────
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

      hr(),

      tags$div(class = "section-title", "Country"),
      selectInput(
        "country_sel",
        label    = NULL,
        choices  = c("All countries" = "all",
                     "Mexico"        = "Mexico",
                     "Colombia"      = "Colombia",
                     "Ecuador"       = "Ecuador",
                     "Peru"          = "Peru",
                     "Bolivia"       = "Bolivia"),
        selected = "all"
      ),

      hr(),

      # ── Tab-specific stats ────────────────────────────────────────────────
      tags$div(class = "section-title", "Statistics"),

      conditionalPanel(
        condition = "input.main_tabs == 'maps'",
        tags$div(
          style = "margin-top: 4px;",
          valueBoxOutput("vbox_total", width = 12)
        )
      ),

      conditionalPanel(
        condition = "input.main_tabs == 'iucn'",
        tags$div(
          style = "margin-top: 4px;",
          valueBoxOutput("vbox_threat", width = 12)
        )
      ),

      conditionalPanel(
        condition = "input.main_tabs == 'endemic'",
        tags$div(
          style = "margin-top: 4px;",
          valueBoxOutput("vbox_endemic_stat",  width = 12),
          valueBoxOutput("vbox_endemic_units", width = 12)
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

      tabPanel(
        title = tagList(icon("globe"), " Richness Map"),
        value = "maps",
        mod_richness_map_ui("map")
      ),

      tabPanel(
        title = tagList(icon("paw"), " IUCN Analysis"),
        value = "iucn",
        tags$div(style = "padding: 15px;", mod_iucn_ui("iucn"))
      ),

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

  # ── Lightweight label for cache keying (avoids hashing full data frames) ───
  source_label <- reactive(input$richness_source)

  # ── Single filtered reactive ───────────────────────────────────────────────
  layer_filtered <- reactive({
    t1 <- proc.time()
    df <- filter_ranges(
      df           = bird_data(),
      layer_id     = input$layer_sel,
      range_filter = "all",
      endemic_only = FALSE,
      iucn_sel     = "All"
    )
    sel <- input$country_sel
    if (!is.null(sel) && sel != "all") {
      df <- df |> filter(pais == sel)
    }
    message(sprintf("layer_filtered [%s/%s]: %.2fs",
                    input$layer_sel, input$richness_source,
                    (proc.time()-t1)["elapsed"]))
    df
  })

  country_bbox <- reactive({
    if (input$country_sel == "all") {
      countries_sf |> sf::st_bbox()
    } else {
      countries_sf |>
        filter(country == input$country_sel) |>
        sf::st_bbox()
    }
  })
  
  # Add this in server() AFTER layer_filtered:
  layer_counts <- reactive({
    src <- input$richness_source
    lid <- input$layer_sel
    sel <- input$country_sel
    
    # Use pre-computed stats — already grouped by polygon
    stats <- if (src == "occ") MAP_STATS_OCC else MAP_STATS_RANGE
    df    <- stats[[lid]]
    
    # Apply country filter if needed
    if (!is.null(sel) && sel != "all") {
      # Get polygon names for this country from sf object
      cfg      <- get_layer_cfg(lid)
      lyr_sf   <- get_layer_sf(lid)
      name_col <- cfg$name_col
      polys_in_country <- lyr_sf |>
        dplyr::filter(pais == sel) |>
        sf::st_drop_geometry() |>
        dplyr::pull(!!name_col)
      df <- df |> dplyr::filter(poly_id %in% polys_in_country)
    }
    df
  })

  # ── Richness tab — total species ───────────────────────────────────────────
  output$vbox_total <- renderValueBox({
    src    <- input$richness_source
    lid    <- input$layer_sel
    sel    <- input$country_sel
    totals <- if (src == "occ") LAYER_TOTALS_OCC else LAYER_TOTALS_RANGE
    
    n <- totals[[lid]] |>
      dplyr::filter(pais == (if (is.null(sel)) "all" else sel)) |>
      dplyr::pull(total_species)
    
    n <- if (length(n) == 0) 0 else n
    valueBox(n, "Total species", icon = icon("dove"), color = "blue")
  })

  # ── IUCN tab — total threatened ───────────────────────────────────────────
  output$vbox_threat <- renderValueBox({
    src    <- input$richness_source
    lid    <- input$layer_sel
    sel    <- input$country_sel
    totals <- if (src == "occ") LAYER_TOTALS_OCC else LAYER_TOTALS_RANGE
    
    n <- totals[[lid]] |>
      dplyr::filter(pais == (if (is.null(sel)) "all" else sel)) |>
      dplyr::pull(total_threatened)
    
    n <- if (length(n) == 0) 0 else n
    valueBox(n, "Threatened species",
             icon = icon("exclamation-triangle"), color = "red")
  })

  # ── Endemic tab — species count ───────────────────────────────────────────
  output$vbox_endemic_stat <- renderValueBox({
    metric    <- input[["endemic-metric"]]
    threshold <- input[["endemic-range_threshold"]]
    mig_types <- input[["endemic-migration_types"]]
    df        <- layer_filtered()

    if (is.null(metric) || metric == "endemic") {
      n     <- n_distinct(df$sci_name[!is.na(df$endemic) & df$endemic])
      label <- "Endemic species"
      icon_ <- icon("map-pin")
      color <- "green"
    } else if (metric == "weighted_endemism") {
      n     <- layer_filtered() |>
        dplyr::filter(range_area_km2 > 0) |>
        dplyr::summarise(v = sum(1 / range_area_km2, na.rm = TRUE)) |>
        dplyr::pull(v) |> round(2)
      label <- "Range rarity"
      icon_ <- icon("bullseye")
      color <- "yellow"
    } else if (metric == "range_size") {
      thr   <- if (is.null(threshold)) 50000 else threshold
      n     <- n_distinct(df$sci_name[!is.na(df$range_area_km2) & df$range_area_km2 < thr])
      label <- paste0("Range < ", format(thr, big.mark = ","), " km\u00B2")
      icon_ <- icon("compress-arrows-alt")
      color <- "orange"
    } else {
      types <- if (is.null(mig_types)) c("Full Migrant", "Altitudinal Migrant", "Nomadic") else mig_types
      n     <- n_distinct(df$sci_name[df$migration %in% types])
      label <- "Migratory species"
      icon_ <- icon("dove")
      color <- "blue"
    }
    valueBox(n, label, icon = icon_, color = color)
  })

  # ── Endemic tab — areas with active metric > 0 ────────────────────────────
  output$vbox_endemic_units <- renderValueBox({
    metric    <- input[["endemic-metric"]]
    threshold <- input[["endemic-range_threshold"]]
    mig_types <- input[["endemic-migration_types"]]
    df        <- layer_filtered()

    n <- if (is.null(metric) || metric == "endemic") {
      df |>
        dplyr::group_by(poly_id) |>
        dplyr::summarise(v = dplyr::n_distinct(sci_name[!is.na(endemic) & endemic]),
                         .groups = "drop") |>
        dplyr::filter(v > 0) |> nrow()
    } else if (metric == "weighted_endemism") {
      df |>
        dplyr::group_by(poly_id) |>
        dplyr::summarise(v = sum(1 / range_area_km2[range_area_km2 > 0], na.rm = TRUE),
                         .groups = "drop") |>
        dplyr::filter(v > 0) |> nrow()
    } else if (metric == "range_size") {
      thr <- if (is.null(threshold)) 50000 else threshold
      df |>
        dplyr::group_by(poly_id) |>
        dplyr::summarise(v = dplyr::n_distinct(sci_name[!is.na(range_area_km2) & range_area_km2 < thr]),
                         .groups = "drop") |>
        dplyr::filter(v > 0) |> nrow()
    } else {
      types <- if (is.null(mig_types)) c("Full Migrant", "Altitudinal Migrant", "Nomadic") else mig_types
      df |>
        dplyr::group_by(poly_id) |>
        dplyr::summarise(v = dplyr::n_distinct(sci_name[migration %in% types]),
                         .groups = "drop") |>
        dplyr::filter(v > 0) |> nrow()
    }

    valueBox(n, "Areas with species", icon = icon("map"), color = "purple")
  })

  # ── Module servers ─────────────────────────────────────────────────────────
  # Update mod_richness_map_server:
  mod_richness_map_server("map",
                          data         = layer_filtered,
                          layer_sel    = reactive(input$layer_sel),
                          country_sel  = reactive(input$country_sel),
                          full_data    = bird_data,
                          source_label = source_label,
                          precomp      = list(range = MAP_STATS_RANGE, occ = MAP_STATS_OCC),
                          pre_map      = list(range = PRE_MAP_RANGE,   occ = PRE_MAP_OCC),
                          pre_centroids  = list(range = PRE_CENTROIDS_RANGE, occ = PRE_CENTROIDS_OCC)
  )
  
  # Update mod_iucn_server:
  mod_iucn_server("iucn",
                  data           = layer_filtered,
                  layer_sel      = reactive(input$layer_sel),
                  country_sel    = reactive(input$country_sel),
                  full_data      = bird_data,
                  source_label   = source_label,
                  precomp        = list(range = MAP_STATS_RANGE,  occ = MAP_STATS_OCC),
                  pre_map        = list(range = PRE_MAP_RANGE,     occ = PRE_MAP_OCC),
                  spp_level_data = list(range = SPP_LEVEL_RANGE,   occ = SPP_LEVEL_OCC),
                  pre_centroids  = list(range = PRE_CENTROIDS_RANGE, occ = PRE_CENTROIDS_OCC)
  )
  

  mod_endemic_server("endemic",
    data         = layer_filtered,
    layer_sel    = reactive(input$layer_sel),
    country_sel  = reactive(input$country_sel),
    full_data    = bird_data,
    source_label = source_label
  )
}

shinyApp(ui, server)
