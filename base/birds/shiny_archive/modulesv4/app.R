library(shiny)
library(shinydashboard)
library(openxlsx)
library(writexl)
source("global.R")
source("modules/mod_richness_map.R")
source("modules/mod_iucn.R")
source("modules/mod_endemic.R")

# ─────────────────────────────────────────────────────────────────────────────
# CSS (unchanged)
# ─────────────────────────────────────────────────────────────────────────────
mol_css <- "
  body, html { height: 100%; margin: 0; font-family: 'Segoe UI', Arial, sans-serif; }
  .wrapper { height: 100vh; overflow: hidden; }
  .main-header .logo { background-color: #1a1a2e !important; font-weight: 700; font-size: 15px; letter-spacing: 0.5px; color: #e0e0e0 !important; }
  .main-header .navbar { background-color: #1a1a2e !important; }
  .main-header .navbar .sidebar-toggle { color: #e0e0e0 !important; }
  .main-sidebar { background-color: #16213e !important; width: 260px !important; }
  .sidebar { padding: 10px 12px; }
  .sidebar label { color: #a0b4c8 !important; font-size: 11px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.6px; margin-bottom: 3px; }
  .sidebar .form-control, .sidebar .selectize-input { background-color: #0f3460 !important; border: 1px solid #1a4a7a !important; color: #e0e0e0 !important; border-radius: 4px; font-size: 12px; }
  .sidebar .selectize-dropdown { background-color: #0f3460 !important; color: #e0e0e0 !important; border: 1px solid #1a4a7a !important; }
  .sidebar .selectize-dropdown .option:hover { background-color: #1a4a7a !important; }
  .sidebar hr { border-color: #1a4a7a; margin: 10px 0; }
  .sidebar .section-title { color: #4fc3f7; font-size: 10px; font-weight: 700; text-transform: uppercase; letter-spacing: 1px; margin: 12px 0 6px 0; }
  .sidebar .small-box { margin-bottom: 6px !important; border-radius: 4px !important; }
  .sidebar .small-box h3 { font-size: 22px !important; }
  .sidebar .small-box .inner { padding: 8px 10px !important; }
  .sidebar .small-box .icon i { font-size: 40px !important; top: 8px !important; }
  .sidebar .checkbox label { color: #a0b4c8 !important; font-size: 12px; }
  .sidebar .checkbox input[type='checkbox'] { accent-color: #4fc3f7; }
  .sidebar .radio label { color: #a0b4c8 !important; font-size: 12px; }
  .content-wrapper { background-color: #0d1b2a !important; margin-left: 260px !important; padding: 0 !important; height: calc(100vh - 50px); overflow: hidden; }
  .nav-tabs-custom { background-color: #1a1a2e !important; border-bottom: 2px solid #0f3460 !important; margin-bottom: 0 !important; }
  .nav-tabs-custom > .nav-tabs { border-bottom: none !important; }
  .nav-tabs-custom > .nav-tabs > li > a { color: #a0b4c8 !important; font-size: 12px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.5px; padding: 10px 18px; border: none !important; background: transparent !important; }
  .nav-tabs-custom > .nav-tabs > li.active > a { color: #4fc3f7 !important; border-bottom: 3px solid #4fc3f7 !important; background: transparent !important; }
  .nav-tabs-custom > .nav-tabs > li > a:hover { color: #e0e0e0 !important; background-color: #0f3460 !important; }
  .tab-content { padding: 0 !important; }
  #map-map { height: calc(100vh - 92px) !important; width: 100% !important; }
  .tab-pane { overflow-y: auto; max-height: calc(100vh - 92px); padding: 15px; }
  .tab-pane:first-child { padding: 0; overflow: hidden; }
  .box { background-color: #16213e !important; border: 1px solid #1a4a7a !important; border-radius: 6px; box-shadow: none !important; }
  .box-header { background-color: #1a2a4a !important; color: #4fc3f7 !important; border-bottom: 1px solid #1a4a7a !important; padding: 8px 12px; font-size: 12px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.5px; }
  .box-body { padding: 10px; color: #e0e0e0; }
  .small-box { border-radius: 6px !important; background-color: #0f3460 !important; }
  .small-box h3 { color: #4fc3f7 !important; font-size: 28px !important; }
  .small-box p  { color: #a0b4c8 !important; font-size: 11px !important; }
  .small-box .icon { color: #1a4a7a !important; }
  .js-plotly-plot .plotly { background: transparent !important; }
  ::-webkit-scrollbar { width: 5px; }
  ::-webkit-scrollbar-track { background: #0d1b2a; }
  ::-webkit-scrollbar-thumb { background: #1a4a7a; border-radius: 3px; }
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

  dashboardSidebar(
    width = 260,
    tags$div(class = "sidebar",

      tags$div(class = "section-title", "Data source"),
      radioButtons("richness_source", label = NULL,
                   choices  = c("Species ranges" = "range",
                                "Occurrences"    = "occ"),
                   selected = "range"),
      hr(),

      tags$div(class = "section-title", "Area of Interest"),
      selectInput("layer_sel", label = NULL,
                  choices  = setNames(LAYER_IDS, LAYER_LABELS),
                  selected = "pa"),
      hr(),

      tags$div(class = "section-title", "Country"),
      selectInput("country_sel", label = NULL,
                  choices  = c("All countries" = "all",
                               "Mexico"        = "Mexico",
                               "Colombia"      = "Colombia",
                               "Ecuador"       = "Ecuador",
                               "Peru"          = "Peru",
                               "Bolivia"       = "Bolivia"),
                  selected = "all"),
      hr(),

      tags$div(class = "section-title", "Statistics"),

      conditionalPanel(
        condition = "input.main_tabs == 'maps'",
        tags$div(style = "margin-top: 4px;",
          valueBoxOutput("vbox_total", width = 12)
        )
      ),
      conditionalPanel(
        condition = "input.main_tabs == 'iucn'",
        tags$div(style = "margin-top: 4px;",
          valueBoxOutput("vbox_threat", width = 12)
        )
      ),
      conditionalPanel(
        condition = "input.main_tabs == 'endemic'",
        tags$div(style = "margin-top: 4px;",
          valueBoxOutput("vbox_endemic_stat",  width = 12),
          valueBoxOutput("vbox_endemic_units", width = 12)
        )
      ),

      tags$style(HTML(mol_css))
    )
  ),

  dashboardBody(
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

  # ── Active source label ─────────────────────────────────────────────────────
  source_label <- reactive(input$richness_source)

  # ── Active metrics table (polygon-level, already aggregated) ───────────────
  # Replaces bird_data() — no longer a species-level table
  active_metrics <- reactive({
    if (input$richness_source == "occ") occ_metrics else metrics
  })

  # ── Layer-filtered metrics ──────────────────────────────────────────────────
  # Replaces layer_filtered() — filters the metrics table, not raw species data
  layer_filtered <- reactive({
    t1  <- proc.time()
    df  <- active_metrics() |>
      dplyr::filter(layer == input$layer_sel)

    sel <- input$country_sel
    if (!is.null(sel) && sel != "all")
      df <- df |> dplyr::filter(pais == sel)

    message(sprintf("layer_filtered [%s/%s]: %d rows  %.2fs",
                    input$layer_sel, input$richness_source,
                    nrow(df), (proc.time()-t1)["elapsed"]))
    df
  })

  # ── Active species-level data (for IUCN charts) ─────────────────────────────
  active_spp_level <- reactive({
    if (input$richness_source == "occ") SPP_LEVEL_OCC else SPP_LEVEL_RANGE
  })

  # ─────────────────────────────────────────────────────────────────────────────
  # VALUE BOXES
  # ─────────────────────────────────────────────────────────────────────────────

  # ── Richness tab — total species ────────────────────────────────────────────
  output$vbox_total <- renderValueBox({
    src    <- input$richness_source
    lid    <- input$layer_sel
    sel    <- input$country_sel
    totals <- if (src == "occ") LAYER_TOTALS_OCC else LAYER_TOTALS_RANGE

    n <- totals[[lid]] |>
      dplyr::filter(pais == if (is.null(sel) || sel == "all") "all" else sel) |>
      dplyr::pull(total_species)

    n <- if (length(n) == 0 || is.na(n)) 0 else n
    valueBox(format(n, big.mark = ","), "Total species",
             icon = icon("dove"), color = "blue")
  })

  # ── IUCN tab — total threatened ─────────────────────────────────────────────
  output$vbox_threat <- renderValueBox({
    src    <- input$richness_source
    lid    <- input$layer_sel
    sel    <- input$country_sel
    totals <- if (src == "occ") LAYER_TOTALS_OCC else LAYER_TOTALS_RANGE

    n <- totals[[lid]] |>
      dplyr::filter(pais == if (is.null(sel) || sel == "all") "all" else sel) |>
      dplyr::pull(total_threatened)

    n <- if (length(n) == 0 || is.na(n)) 0 else n
    valueBox(n, "Threatened species",
             icon = icon("exclamation-triangle"), color = "red")
  })

  # ── Endemic tab — stat value box ────────────────────────────────────────────
  # Now reads directly from pre-computed metrics columns
  output$vbox_endemic_stat <- renderValueBox({
    metric    <- input[["endemic-metric"]]
    threshold <- input[["endemic-range_threshold"]]
    mig_types <- input[["endemic-migration_types"]]
    df        <- layer_filtered()

    if (is.null(metric) || metric == "endemic") {
      n     <- sum(df$n_endemic, na.rm = TRUE)
      label <- "Endemic species (total)"
      icon_ <- icon("map-pin")
      color <- "green"

    } else if (metric == "weighted_endemism") {
      n     <- round(sum(df$range_rarity, na.rm = TRUE), 2)
      label <- "Range rarity"
      icon_ <- icon("bullseye")
      color <- "yellow"

    } else if (metric == "range_size") {
      thr   <- if (is.null(threshold)) 50000 else as.numeric(threshold)
      col   <- if (thr <= 20000) "n_micro_endemic"
               else if (thr <= 50000) "n_range_restricted"
               else "n_small_range"
      n     <- sum(df[[col]], na.rm = TRUE)
      label <- paste0("Species with range < ", format(thr, big.mark = ","), " km\u00B2")
      icon_ <- icon("compress-arrows-alt")
      color <- "orange"

    } else {
      # migration
      n     <- sum(df$n_migratory, na.rm = TRUE)
      label <- "Migratory species (total)"
      icon_ <- icon("dove")
      color <- "blue"
    }

    valueBox(format(n, big.mark = ","), label, icon = icon_, color = color)
  })

  # ── Endemic tab — areas with active metric > 0 ──────────────────────────────
  output$vbox_endemic_units <- renderValueBox({
    metric    <- input[["endemic-metric"]]
    threshold <- input[["endemic-range_threshold"]]
    df        <- layer_filtered()

    n <- if (is.null(metric) || metric == "endemic") {
      sum(df$n_endemic > 0, na.rm = TRUE)

    } else if (metric == "weighted_endemism") {
      sum(df$range_rarity > 0, na.rm = TRUE)

    } else if (metric == "range_size") {
      thr <- if (is.null(threshold)) 50000 else as.numeric(threshold)
      col <- if (thr <= 20000) "n_micro_endemic"
             else if (thr <= 50000) "n_range_restricted"
             else "n_small_range"
      sum(df[[col]] > 0, na.rm = TRUE)

    } else {
      sum(df$n_migratory > 0, na.rm = TRUE)
    }

    valueBox(n, "Areas with species", icon = icon("map"), color = "purple")
  })

  # ─────────────────────────────────────────────────────────────────────────────
  # MODULE SERVERS
  # ─────────────────────────────────────────────────────────────────────────────
  mod_richness_map_server(
    "map",
    data          = layer_filtered,
    layer_sel     = reactive(input$layer_sel),
    country_sel   = reactive(input$country_sel),
    source_label  = source_label,
    precomp       = list(range = MAP_STATS_RANGE,     occ = MAP_STATS_OCC),
    pre_map       = list(range = PRE_MAP_RANGE,        occ = PRE_MAP_OCC),
    pre_centroids = list(range = PRE_CENTROIDS_RANGE,  occ = PRE_CENTROIDS_OCC)
  )

  mod_iucn_server(
    "iucn",
    data           = layer_filtered,
    layer_sel      = reactive(input$layer_sel),
    country_sel    = reactive(input$country_sel),
    source_label   = source_label,
    precomp        = list(range = MAP_STATS_RANGE,     occ = MAP_STATS_OCC),
    pre_map        = list(range = PRE_MAP_RANGE,        occ = PRE_MAP_OCC),
    spp_level_data = list(range = SPP_LEVEL_RANGE,      occ = SPP_LEVEL_OCC),
    pre_centroids  = list(range = PRE_CENTROIDS_RANGE,  occ = PRE_CENTROIDS_OCC)
  )

  mod_endemic_server(
    "endemic",
    data          = layer_filtered,
    layer_sel     = reactive(input$layer_sel),
    country_sel   = reactive(input$country_sel),
    source_label  = source_label,
    metrics_data  = list(range = MAP_STATS_RANGE, occ = MAP_STATS_OCC),
    pre_map       = list(range = PRE_MAP_RANGE,    occ = PRE_MAP_OCC),
    pre_centroids = list(range = PRE_CENTROIDS_RANGE, occ = PRE_CENTROIDS_OCC)
  )
}

shinyApp(ui, server)
