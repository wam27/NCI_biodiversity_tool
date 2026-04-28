# modules/mod_richness_map.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map, runs once
#   observe #1     → main_layer (choropleth by richness_index)
#   observe #2     → wdpa_overlay (mirrors richness_index)
#   observe #3     → zoom to country
#
# Data source: pre-computed metrics tables (no raw species data)
# Join key: area_code (replaces ca_id)
# ─────────────────────────────────────────────────────────────────────────────

mod_richness_map_ui <- function(id) {
  ns <- NS(id)

  tags$div(
    style = "position: relative; width: 100%; height: calc(100vh - 92px);",

    leafletOutput(ns("map"), width = "100%", height = "100%"),

    absolutePanel(
      top = 10, right = 10, width = 220,
      style = "z-index:500; background:rgba(13,27,42,0.88);
               border-radius:8px; backdrop-filter:blur(4px);
               border:1px solid rgba(79,195,247,0.3); padding:10px;",
      tags$div(
        style = "color:#4fc3f7; font-size:10px; font-weight:700;
                 text-transform:uppercase; letter-spacing:0.8px; margin-bottom:8px;",
        icon("chart-bar"), " Richness index"
      ),
      tags$style(HTML(paste0(
        "#", ns("richness_index"),
        " .radio label { color: #e0e0e0 !important; font-size: 11px; }"
      ))),
      radioButtons(
        ns("richness_index"), label = NULL,
        choices  = RICHNESS_INDEX_CHOICES,
        selected = "richness",
        inline   = FALSE
      )
    ),

    absolutePanel(
      bottom = 30, left = 15, width = 300, height = 400,
      style = "z-index:500; background:rgba(13,27,42,0.85);
               border-radius:8px; backdrop-filter:blur(4px);
               border:1px solid rgba(79,195,247,0.2);
               padding:10px; overflow:hidden;",
      tags$div(
        style = "color:#4fc3f7; font-size:10px; font-weight:700;
                 text-transform:uppercase; letter-spacing:0.8px; margin-bottom:6px;",
        icon("map-marker-alt"), uiOutput(ns("bar_title_txt"))
      ),
      echarts4r::echarts4rOutput(ns("richness_bar"), height = "390px")
    )
  )
}


mod_richness_map_server <- function(id, data, layer_sel, country_sel = NULL,
                                    source_label = NULL,
                                    precomp = NULL, pre_map = NULL,
                                    pre_centroids = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ri_label <- reactive({
      RICHNESS_INDEX_LABELS[[req(input$richness_index)]]
    })

    output$bar_title_txt <- renderUI({
      tags$span(paste(" Top areas \u2014", ri_label()))
    })

    # ── Map data: pre-joined sf, filtered by country ──────────────────────────
    map_data <- reactive({
      req(layer_sel())
      src <- if (!is.null(source_label)) source_label() else "range"
      sel <- if (!is.null(country_sel)) country_sel() else "all"
      lid <- layer_sel()

      maps <- if (src == "occ") pre_map$occ else pre_map$range
      md   <- maps[[lid]]

      if (!is.null(sel) && sel != "all" && "pais" %in% names(md))
        md <- md |> dplyr::filter(pais == sel)

      md
    })

    # ── WDPA overlay ──────────────────────────────────────────────────────────
    wdpa_overlay <- reactive({
      ri       <- req(input$richness_index)
      src      <- if (!is.null(source_label)) source_label() else "range"
      overlays <- if (src == "occ") WDPA_OVERLAY_OCC else WDPA_OVERLAY_RANGE
      overlays[[ri]]
    })

    # ── Visible polygons (for bar chart) ─────────────────────────────────────
    visible_polys <- reactive({
      bounds <- input$map_bounds
      src    <- if (!is.null(source_label)) source_label() else "range"
      sel    <- if (!is.null(country_sel)) country_sel() else "all"
      lid    <- layer_sel()

      centroids <- if (src == "occ") pre_centroids$occ else pre_centroids$range
      df <- centroids[[lid]]

      if (!is.null(sel) && sel != "all" && "pais" %in% names(df))
        df <- df |> dplyr::filter(pais == sel)

      if (!is.null(bounds))
        df <- df |> dplyr::filter(
          lng >= bounds$west,  lng <= bounds$east,
          lat >= bounds$south, lat <= bounds$north)
      df
    })

    # ═════════════════════════════════════════════════════════════════════════
    # MAP — bare shell
    # ═════════════════════════════════════════════════════════════════════════
    output$map <- renderLeaflet({
      bbox <- sf::st_bbox(countries_sf)
      leaflet(options = leafletOptions(
        preferCanvas = FALSE,
        zoomSnap     = 0.5,
        zoomDelta    = 0.5
      )) |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]],
                  bbox[["xmax"]], bbox[["ymax"]])
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main layer
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      md  <- req(map_data())
      ri  <- req(input$richness_index)

      # log_richness_km2 is computed from richness_per_km2 which is in the sf
      if (ri == "log_richness_km2" && !"log_richness_km2" %in% names(md))
        md <- md |> dplyr::mutate(log_richness_km2 = log1p(richness_per_km2))

      vals     <- md[[ri]]
      pal_info <- make_palette(vals, ri)

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |> clearControls()

      if (length(pal_info$pos_vals) == 0) return()

      proxy |>
        addPolygons(
          data         = md,
          group        = "main_layer",
          layerId      = ~area_code,
          fillColor    = pal_info$pal_fn(vals),
          fillOpacity  = ifelse(is.na(vals) | vals == 0, 0, 0.8),
          weight       = ifelse(is.na(vals) | vals == 0, 0, 0.4),
          color        = "#444",
          highlightOptions = highlightOptions(
            weight = 3, color = "#4fc3f7", bringToFront = FALSE),
          label = paste0(md$pa_name, ": ",
                         sapply(vals, function(v) format_ri(v, ri)),
                         " ", RICHNESS_INDEX_SHORT[[ri]])
        ) |>
        addLegend(
          position  = "bottomright",
          pal       = pal_info$pal_leg_fn,
          values    = pal_info$pos_vals,
          title     = ri_label(),
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 2 — WDPA overlay
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      overlay <- req(wdpa_overlay())
      csel    <- if (!is.null(country_sel)) country_sel() else "all"
      add_wdpa_layer(leafletProxy(ns("map"), session), overlay, csel)
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 3 — zoom
    # ═════════════════════════════════════════════════════════════════════════
    observeEvent(country_sel(), {
      req(country_sel())
      zoom_bbox <- if (country_sel() == "all") sf::st_bbox(countries_sf)
      else countries_sf |> dplyr::filter(pais == country_sel()) |> sf::st_bbox()
      leafletProxy(ns("map"), session) |>
        fitBounds(zoom_bbox[["xmin"]], zoom_bbox[["ymin"]],
                  zoom_bbox[["xmax"]], zoom_bbox[["ymax"]])
    })

    # ── Bar chart ─────────────────────────────────────────────────────────────
    output$richness_bar <- echarts4r::renderEcharts4r({
      ri     <- req(input$richness_index)
      is_div <- ri %in% DIVERGING_INDICES

      vp <- visible_polys()

      # Ensure log column exists
      if (ri == "log_richness_km2" && !"log_richness_km2" %in% names(vp))
        vp <- vp |> dplyr::mutate(log_richness_km2 = log1p(richness_per_km2))

      df <- vp |> dplyr::mutate(value = .data[[ri]])

      if (is_div) {
        df <- df |> dplyr::filter(is.finite(value) & value != 0) |>
          dplyr::mutate(abs_val = abs(value)) |>
          dplyr::arrange(abs_val) |> dplyr::slice_tail(n = 15) |>
          dplyr::arrange(value)
      } else {
        df <- df |> dplyr::filter(is.finite(value) & value > 0) |>
          dplyr::arrange(value) |> dplyr::slice_tail(n = 15)
      }

      if (nrow(df) == 0) return(echarts4r::e_charts())

      df <- df |> dplyr::mutate(initials = make_initials(pa_name))

      md       <- map_data()
      if (ri == "log_richness_km2" && !"log_richness_km2" %in% names(md))
        md <- md |> dplyr::mutate(log_richness_km2 = log1p(richness_per_km2))

      all_vals <- md[[ri]]
      pal_info <- make_palette(all_vals, ri)
      df$color <- pal_info$pal_fn(df$value)

      df |>
        echarts4r::e_charts(pa_name) |>
        echarts4r::e_bar(value, legend = FALSE,
                         itemStyle = list(borderWidth = 0)) |>
        echarts4r::e_add_nested("itemStyle", color) |>
        echarts4r::e_flip_coords() |>
        echarts4r::e_labels(
          position = "left", color = "#ffffff", fontSize = 9, fontWeight = "bold",
          formatter = htmlwidgets::JS(paste0(
            "(function(){var l=", jsonlite::toJSON(df$initials),
            ";return function(p){return l[p.dataIndex]};})()"
          ))
        ) |>
        echarts4r::e_tooltip(
          trigger = "axis",
          formatter = htmlwidgets::JS(paste0("
            function(params){
              return '<b>'+params[0].name+'</b><br/>",
              ri_label(), ": '+params[0].value[0];
            }
          "))
        ) |>
        echarts4r::e_x_axis(
          name = ri_label(), nameLocation = "middle", nameGap = 25,
          nameTextStyle = list(color = "#a0b4c8", fontSize = 10),
          axisLabel = list(show = TRUE, color = "#a0b4c8", fontSize = 9),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_y_axis(
          axisLabel = list(show = FALSE),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_grid(left = "18%", right = "20%", top = "2%", bottom = "15%") |>
        echarts4r::e_on(
          query = "series", event = "mouseover",
          handler = htmlwidgets::JS(paste0(
            "(function(){var ids=", jsonlite::toJSON(df$area_code), ";",
            "return function(p){Shiny.setInputValue('map-map_hover_pa',",
            "ids[p.dataIndex]+'|||'+p.name,{priority:'event'});};",
            "})()"
          ))) |>
        echarts4r::e_on(
          query = "series", event = "mouseout",
          handler = htmlwidgets::JS(
            "function(p){Shiny.setInputValue('map-map_hover_pa',null,{priority:'event'});}")) |>
        echarts4r::e_theme("dark") |>
        htmlwidgets::onRender("function(el){el.style.background='transparent';}")
    })

    # ── Hover → highlight ─────────────────────────────────────────────────────
    observeEvent(input$map_hover_pa, {
      val <- input$map_hover_pa
      if (is.null(val) || val == "") {
        leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
        return()
      }

      parts     <- strsplit(val, "|||", fixed = TRUE)[[1]]
      hover_code <- parts[1]

      selected <- isolate(map_data()) |>
        dplyr::filter(area_code == hover_code)
      if (nrow(selected) == 0) return()

      cx <- cy <- NA
      tryCatch({
        centroid <- suppressWarnings(sf::st_point_on_surface(selected))
        cx <- sf::st_coordinates(centroid)[1, 1]
        cy <- sf::st_coordinates(centroid)[1, 2]
      }, error = function(e) {})

      if (is.na(cx) || !is.finite(cx)) {
        bbox <- sf::st_bbox(selected)
        cx   <- (bbox["xmin"] + bbox["xmax"]) / 2
        cy   <- (bbox["ymin"] + bbox["ymax"]) / 2
      }
      if (is.na(cx) || !is.finite(cx)) return()

      ri     <- isolate(input$richness_index)
      val_ri <- selected[[ri]]

      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data = selected, group = "highlight",
                    fill = FALSE, color = "#4fc3f7",
                    weight = 3, opacity = 1, layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0(
                    "<b>", selected$pa_name, "</b><br>",
                    ri_label(), ": <b>", format_ri(val_ri, ri), "</b><br>",
                    "Species: <b>",        selected$richness,     "</b><br>",
                    "Endemics: <b>",       selected$n_endemic,    "</b><br>",
                    "Range-restricted: <b>",selected$n_range_restricted,"</b><br>",
                    "Threatened: <b>",     selected$n_threatened, "</b>"
                  ))
    }, ignoreNULL = FALSE, priority = 10)

    observeEvent(input$map_hover_pa, {
      if (is.null(input$map_hover_pa))
        leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
    }, ignoreNULL = FALSE)
  })
}
