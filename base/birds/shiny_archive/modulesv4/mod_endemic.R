# modules/mod_endemic.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map, runs once
#   observe #1     → main_layer (endemic / range / rarity / migratory choropleth)
#   observe #2     → wdpa_overlay (metric-dependent)
#   observe #3     → zoom to country
#
# Data source: pre-computed metrics tables (no raw species data)
# Join key: area_code (replaces ca_id)
#
# Column mapping (old → new):
#   endemic           → n_endemic
#   weighted_endemism → range_rarity
#   range_size        → n_range_restricted / n_micro_endemic / n_small_range
#   migratory         → n_migratory
# ─────────────────────────────────────────────────────────────────────────────

mod_endemic_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      style = "position: relative; width: 100%; height: 85vh;",
      leafletOutput(ns("map"), width = "100%", height = "100%"),

      absolutePanel(
        top = 10, right = 10, width = 240,
        style = "z-index:500; background:rgba(13,27,42,0.88);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(39,174,96,0.3); padding:10px;",
        tags$div(
          style = "color:#27ae60; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:8px;",
          icon("layer-group"), " Map metric"
        ),
        tags$style(HTML(paste0(
          "#", ns("metric"),
          " .radio label { color: #e0e0e0 !important; font-size: 12px; }"
        ))),
        radioButtons(
          ns("metric"), label = NULL,
          choices = c("Endemic species"  = "n_endemic",
                      "Range rarity"     = "range_rarity",
                      "Range size"       = "range_size",
                      "Migratory"        = "n_migratory"),
          selected = "n_endemic", inline = FALSE
        ),

        # Range size tier selector (shown only when range_size selected)
        conditionalPanel(
          condition = sprintf("input['%s'] == 'range_size'", ns("metric")),
          tags$div(
            style = "margin-top: 8px;",
            tags$div(
              style = "color:#a0b4c8; font-size:10px; font-weight:600;
                       text-transform:uppercase; letter-spacing:0.6px; margin-bottom:4px;",
              "Range tier"
            ),
            selectInput(
              ns("range_tier"), label = NULL,
              choices = c(
                "Micro-endemic (< 20,000 km\u00B2)"    = "n_micro_endemic",
                "Range-restricted (< 50,000 km\u00B2)" = "n_range_restricted",
                "Small range (< 100,000 km\u00B2)"     = "n_small_range"
              ),
              selected = "n_range_restricted"
            )
          )
        )
      ),

      absolutePanel(
        bottom = 20, left = 15, width = 300, height = 450,
        style = "z-index:500; background:rgba(13,27,42,0.85);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(39,174,96,0.3);
                 padding:10px; overflow:hidden;",
        tags$div(
          style = "color:#27ae60; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:6px;",
          icon("map-pin"), uiOutput(ns("bar_title_txt"))
        ),
        echarts4r::echarts4rOutput(ns("rr_bar"), height = "390")
      )
    )
  )
}


mod_endemic_server <- function(id, data, layer_sel, country_sel = NULL,
                                source_label = NULL,
                                metrics_data = NULL,
                                pre_map      = NULL,
                                pre_centroids = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Resolve the active metric column name ─────────────────────────────────
    active_col <- reactive({
      m <- req(input$metric)
      if (m == "range_size") {
        req(input$range_tier)
        return(input$range_tier)
      }
      m
    })

    metric_label <- reactive({
      col <- active_col()
      switch(col,
             n_endemic          = "Endemic species",
             range_rarity       = "Range rarity",
             n_micro_endemic    = "Micro-endemic species (< 20,000 km\u00B2)",
             n_range_restricted = "Range-restricted species (< 50,000 km\u00B2)",
             n_small_range      = "Small-range species (< 100,000 km\u00B2)",
             n_migratory        = "Migratory species",
             col)
    })

    output$bar_title_txt <- renderUI({
      tags$span(paste(" Top areas \u2014", metric_label()))
    })

    # ── Map data: pre-joined sf ───────────────────────────────────────────────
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
      col <- active_col()
      src <- if (!is.null(source_label)) source_label() else "range"

      # Build wdpa stats from the metrics_data for the wdpa layer
      wdpa_stats <- if (src == "occ") metrics_data$occ[["wdpa"]] else
        metrics_data$range[["wdpa"]]

      label_text <- metric_label()

      prepare_wdpa_overlay(wdpa_stats, col, label_text)
    })

    # ── Visible polygons ──────────────────────────────────────────────────────
    visible_polys <- reactive({
      bounds <- input$map_bounds
      src    <- if (!is.null(source_label)) source_label() else "range"
      sel    <- if (!is.null(country_sel)) country_sel() else "all"
      lid    <- layer_sel()

      centroids <- if (src == "occ") pre_centroids$occ else pre_centroids$range
      df        <- centroids[[lid]]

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
      leaflet() |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]],
                  bbox[["xmax"]], bbox[["ymax"]])
    })
    outputOptions(output, "map", suspendWhenHidden = FALSE)

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main layer
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      md  <- req(map_data())
      col <- req(active_col())

      if (!col %in% names(md)) return()
      vals     <- md[[col]]
      pos_vals <- vals[is.finite(vals) & vals > 0]

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |> clearControls()

      if (length(pos_vals) == 0) return()

      r <- range(pos_vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)

      pal_fn  <- colorNumeric(viridisLite::viridis(100, option = "D"), domain = r)
      pal_leg <- colorNumeric(rev(viridisLite::viridis(100, option = "D")),
                              domain = r, reverse = FALSE)

      proxy |>
        addPolygons(
          data = md, group = "main_layer", layerId = ~area_code,
          fillColor   = pal_fn(vals),
          fillOpacity = ifelse(is.na(vals) | vals == 0, 0, 0.8),
          weight      = ifelse(is.na(vals) | vals == 0, 0, 0.4),
          color  = "#444",
          highlightOptions = highlightOptions(
            weight = 3, color = "#27ae60", bringToFront = FALSE),
          label = paste0(md$pa_name, ": ", round(vals, 2), " ", metric_label())
        ) |>
        addLegend(
          position = "bottomright", pal = pal_leg, values = pos_vals,
          title = metric_label(),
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
    output$rr_bar <- echarts4r::renderEcharts4r({
      col <- req(active_col())
      vp  <- visible_polys()

      if (!col %in% names(vp)) return(echarts4r::e_charts())

      df <- vp |>
        dplyr::mutate(value = .data[[col]]) |>
        dplyr::filter(is.finite(value) & value > 0) |>
        dplyr::arrange(value) |> dplyr::slice_tail(n = 15) |>
        dplyr::mutate(initials = make_initials(pa_name))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      global_vals <- map_data()[[col]]
      global_pos  <- global_vals[is.finite(global_vals) & global_vals > 0]
      r <- range(global_pos, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)

      pos      <- pmax(0, pmin(1, (df$value - r[1]) / (r[2] - r[1])))
      pal_fn   <- colorRampPalette(viridisLite::viridis(9, option = "D"))(1000)
      df$color <- pal_fn[round(pos * 999) + 1]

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
              metric_label(), ": '+params[0].value[0];
            }
          "))
        ) |>
        echarts4r::e_x_axis(
          name = metric_label(), nameLocation = "middle", nameGap = 25,
          nameTextStyle = list(color = "#a0b4c8", fontSize = 10),
          axisLabel = list(show = TRUE, color = "#a0b4c8", fontSize = 9),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_y_axis(
          axisLabel = list(show = FALSE),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_grid(
          left = "18%", right = "20%", top = "2%", bottom = "15%") |>
        echarts4r::e_on(
          query = "series", event = "mouseover",
          handler = htmlwidgets::JS(paste0(
            "(function(){var ids=", jsonlite::toJSON(df$area_code), ";",
            "return function(p){Shiny.setInputValue('endemic-map_hover_pa',",
            "ids[p.dataIndex]+'|||'+p.name,{priority:'event'});};",
            "})()"
          ))) |>
        echarts4r::e_on(
          query = "series", event = "mouseout",
          handler = htmlwidgets::JS(
            "function(p){Shiny.setInputValue('endemic-map_hover_pa',null,{priority:'event'});}")) |>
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

      selected <- map_data() |> dplyr::filter(area_code == hover_code)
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

      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data = selected, group = "highlight",
                    fill = FALSE, color = "#27ae60",
                    weight = 3, opacity = 1, layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0(
                    "<b>", selected$pa_name, "</b><br>",
                    "Endemics: <b>",          selected$n_endemic,          "</b><br>",
                    "Range rarity: <b>",      round(selected$range_rarity, 4), "</b><br>",
                    "Range-restricted: <b>",  selected$n_range_restricted, "</b><br>",
                    "Micro-endemic: <b>",     selected$n_micro_endemic,    "</b><br>",
                    "Migratory: <b>",         selected$n_migratory,        "</b>"
                  ))
    }, ignoreNULL = FALSE)

    observeEvent(input$map_hover_pa, {
      if (is.null(input$map_hover_pa))
        leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
    }, ignoreNULL = FALSE)
  })
}
