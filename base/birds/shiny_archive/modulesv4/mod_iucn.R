# modules/mod_iucn.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map, runs once
#   observe #1     → main_layer (threatened species choropleth)
#   observe #2     → wdpa_overlay
#   observe #3     → zoom to country
#
# Data source: pre-computed metrics tables (no raw species data)
# Join key: area_code (replaces ca_id / poly_id)
# Column renames: threatened → n_threatened, threat_score, pct_threatened
# ─────────────────────────────────────────────────────────────────────────────

mod_iucn_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      style = "position: relative; width: 100%; height: 50vh;",
      leafletOutput(ns("map"), width = "100%", height = "100%"),

      absolutePanel(
        top = 10, right = 10, width = 220,
        style = "z-index:500; background:rgba(13,27,42,0.88);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(204,0,0,0.3); padding:10px;",
        tags$div(
          style = "color:#e74c3c; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:8px;",
          icon("chart-bar"), " Threat index"
        ),
        tags$style(HTML(paste0(
          "#", ns("threat_metric"),
          " .radio label { color: #e0e0e0 !important; font-size: 11px; }"
        ))),
        radioButtons(
          ns("threat_metric"), label = NULL,
          choices = c("Threatened count" = "n_threatened",
                      "Threat score"     = "threat_score",
                      "% Threatened"     = "pct_threatened"),
          selected = "n_threatened",
          inline   = FALSE
        )
      ),

      absolutePanel(
        bottom = 20, left = 15, width = 300, height = 450,
        style = "z-index:500; background:rgba(13,27,42,0.85);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(204,0,0,0.3);
                 padding:10px; overflow:hidden;",
        tags$div(
          style = "color:#e74c3c; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:6px;",
          icon("paw"), uiOutput(ns("bar_title_txt"))
        ),
        echarts4r::echarts4rOutput(ns("top_pa_bar"), height = "390px")
      )
    ),

    fluidRow(
      style = "margin-top: 8px;",
      box(width = 4, title = "Species by IUCN Category",
          echarts4r::echarts4rOutput(ns("donut"), height = 320)),
      box(width = 4, title = "Threatened Species by Family",
          echarts4r::echarts4rOutput(ns("threat_family"), height = 320)),
      box(width = 4, title = "Population Trend",
          style = "background:#16213e; border:none;",
          echarts4r::echarts4rOutput(ns("trend_plot"), height = 320))
    )
  )
}


mod_iucn_server <- function(id, data, layer_sel, country_sel = NULL,
                             source_label = NULL,
                             precomp = NULL, pre_map = NULL,
                             spp_level_data = NULL,
                             pre_centroids = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    threat_label <- reactive({
      switch(req(input$threat_metric),
             n_threatened   = "Threatened species",
             threat_score   = "Threat score",
             pct_threatened = "% Threatened")
    })

    output$bar_title_txt <- renderUI({
      tags$span(paste(" Top areas \u2014", threat_label()))
    })

    # ── Species-level data for charts ─────────────────────────────────────────
    spp_level <- reactive({
      req(layer_sel())
      src <- if (!is.null(source_label)) source_label() else "range"
      sel <- if (!is.null(country_sel)) country_sel() else "all"
      lid <- layer_sel()

      df <- if (src == "occ") spp_level_data$occ[[lid]] else
        spp_level_data$range[[lid]]

      if (!is.null(sel) && sel != "all" && "pais" %in% names(df))
        df <- df |> dplyr::filter(pais == sel)
      df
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
      tm       <- req(input$threat_metric)
      src      <- if (!is.null(source_label)) source_label() else "range"
      overlays <- if (src == "occ") WDPA_OVERLAY_OCC else WDPA_OVERLAY_RANGE
      overlays[[tm]]
    })

    # ── Visible polygons ──────────────────────────────────────────────────────
    visible_polys <- reactive({
      bounds    <- input$map_bounds
      src       <- if (!is.null(source_label)) source_label() else "range"
      sel       <- if (!is.null(country_sel)) country_sel() else "all"
      lid       <- layer_sel()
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
      leaflet(options = leafletOptions(
        preferCanvas = FALSE,
        zoomSnap = 0.5, zoomDelta = 0.5
      )) |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]],
                  bbox[["xmax"]], bbox[["ymax"]])
    })
    outputOptions(output, "map", suspendWhenHidden = FALSE)

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main layer
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      md   <- req(map_data())
      tm   <- req(input$threat_metric)
      vals <- md[[tm]]

      pos_vals <- vals[is.finite(vals) & vals > 0]

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |> clearControls()

      if (length(pos_vals) == 0) return()

      r <- range(pos_vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)

      pal_fn  <- colorNumeric(RColorBrewer::brewer.pal(9, "YlOrRd"), domain = r)
      pal_leg <- colorNumeric(rev(RColorBrewer::brewer.pal(9, "YlOrRd")),
                              domain = r, reverse = FALSE)

      suffix <- switch(tm,
                       n_threatened   = " threatened spp",
                       threat_score   = " threat score",
                       pct_threatened = "% threatened")

      proxy |>
        addPolygons(
          data   = md, group = "main_layer", layerId = ~area_code,
          fillColor   = pal_fn(vals),
          fillOpacity = ifelse(is.na(vals) | vals == 0, 0, 0.8),
          weight      = ifelse(is.na(vals) | vals == 0, 0, 0.4),
          color  = "#444",
          highlightOptions = highlightOptions(
            weight = 3, color = "#e74c3c", bringToFront = FALSE),
          label = paste0(md$pa_name, ": ", round(vals, 1), suffix)
        ) |>
        addLegend(
          position = "bottomright", pal = pal_leg, values = pos_vals,
          title = threat_label(),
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
    output$top_pa_bar <- echarts4r::renderEcharts4r({
      tm <- req(input$threat_metric)
      df <- visible_polys() |>
        dplyr::mutate(value = .data[[tm]]) |>
        dplyr::filter(is.finite(value) & value > 0) |>
        dplyr::arrange(value) |> dplyr::slice_tail(n = 15) |>
        dplyr::mutate(initials = make_initials(pa_name))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      global_pos <- map_data()[[tm]]
      global_pos <- global_pos[is.finite(global_pos) & global_pos > 0]
      r <- range(global_pos, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)

      pos      <- pmax(0, pmin(1, (df$value - r[1]) / (r[2] - r[1])))
      pal_fn   <- colorRampPalette(RColorBrewer::brewer.pal(9, "YlOrRd"))(1000)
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
              threat_label(), ": '+params[0].value[0];}
          "))
        ) |>
        echarts4r::e_x_axis(
          name = threat_label(), nameLocation = "middle", nameGap = 25,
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
            "return function(p){Shiny.setInputValue('iucn-map_hover_pa',",
            "ids[p.dataIndex]+'|||'+p.name,{priority:'event'});};",
            "})()"
          ))) |>
        echarts4r::e_on(
          query = "series", event = "mouseout",
          handler = htmlwidgets::JS(
            "function(p){Shiny.setInputValue('iucn-map_hover_pa',null,{priority:'event'});}")) |>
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
                    fill = FALSE, color = "#e74c3c",
                    weight = 3, opacity = 1, layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0(
                    "<b>", selected$pa_name, "</b><br>",
                    "Threatened: <b>",   selected$n_threatened,   "</b><br>",
                    "Threat score: <b>", selected$threat_score,   "</b><br>",
                    "% Threatened: <b>", selected$pct_threatened, "%</b>"
                  ))
    }, ignoreNULL = FALSE)

    observeEvent(input$map_hover_pa, {
      if (is.null(input$map_hover_pa))
        leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
    }, ignoreNULL = FALSE)

    # ══════════════════════════════════════════════════════════════════════════
    # CHARTS — use spp_level (one row per species, from spp_slim)
    # ══════════════════════════════════════════════════════════════════════════
    output$donut <- echarts4r::renderEcharts4r({
      req(spp_level())
      iucn_colors <- c(NE="#494848", DD="#777777", LC="#4D61D6",
                        NT="#3320B5", VU="#7703F0", EN="#9B00FB", CR="#34006A")
      df <- spp_level() |>
        dplyr::mutate(iucn_lbl = dplyr::if_else(
          is.na(iucn) | iucn == "", "NE", iucn)) |>
        dplyr::count(iucn_lbl, name = "species") |>
        dplyr::mutate(color = iucn_colors[as.character(iucn_lbl)]) |>
        dplyr::arrange(desc(species))
      grand_total <- sum(df$species)

      df |>
        echarts4r::e_charts(iucn_lbl) |>
        echarts4r::e_bar(species, legend = FALSE,
                         itemStyle = list(borderRadius = c(4,4,0,0))) |>
        echarts4r::e_add_nested("itemStyle", color) |>
        echarts4r::e_flip_coords() |>
        echarts4r::e_tooltip(
          trigger = "axis",
          formatter = htmlwidgets::JS(paste0(
            "function(p){var t=", grand_total,
            ";return p[0].name+' - '+parseFloat(p[0].value[0])+' spp ('+(parseFloat(p[0].value[0])/t*100).toFixed(1)+'%)';}"
          ))) |>
        echarts4r::e_datazoom(
          type = "slider", orient = "vertical", startValue = 0, endValue = 6) |>
        echarts4r::e_toolbox_feature("dataZoom") |>
        echarts4r::e_toolbox_feature("restore") |>
        echarts4r::e_x_axis(
          name = "Species", nameTextStyle = list(color = "#a0b4c8"),
          axisLabel = list(color = "#a0b4c8"),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_y_axis(
          axisLabel = list(color = "#e0e0e0", fontSize = 11),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_grid(left = "20%", right = "10%", top = "5%", bottom = "15%") |>
        echarts4r::e_legend(show = FALSE) |>
        echarts4r::e_theme("dark") |>
        htmlwidgets::onRender("function(el){el.style.background='transparent';}")
    })

    output$threat_family <- echarts4r::renderEcharts4r({
      iucn_colors <- c(CR="#34006A", EN="#9B00FB", VU="#7703F0")
      df <- spp_level() |>
        dplyr::filter(iucn %in% c("CR","EN","VU")) |>
        dplyr::mutate(family_en = dplyr::if_else(
          is.na(family_english_name) | family_english_name == "",
          family, family_english_name)) |>
        dplyr::count(family_en, iucn, name = "species") |>
        dplyr::group_by(family_en) |>
        dplyr::mutate(total = sum(species)) |>
        dplyr::ungroup() |>
        dplyr::slice_max(total, n = 15, with_ties = FALSE) |>
        dplyr::mutate(family_en = forcats::fct_reorder(family_en, total))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      df |> dplyr::group_by(iucn) |>
        echarts4r::e_charts(family_en) |>
        echarts4r::e_bar(species, stack = "total", legend = TRUE) |>
        echarts4r::e_color(unname(iucn_colors)) |>
        echarts4r::e_flip_coords() |>
        echarts4r::e_tooltip(
          trigger = "axis",
          formatter = htmlwidgets::JS(
            "function(p){var r=p[0].name+'<br/>',t=0;p.forEach(function(x){r+=x.marker+x.seriesName+': '+x.value[0]+'<br/>';t+=x.value[0];});return r+'<b>Total: '+t+'</b>';}")) |>
        echarts4r::e_x_axis(
          axisLabel = list(color = "#a0b4c8"),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_y_axis(
          axisLabel = list(color = "#e0e0e0", fontSize = 10),
          splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        echarts4r::e_grid(left = "25%", right = "15%", top = "5%", bottom = "10%") |>
        echarts4r::e_legend(orient = "vertical", right = "2%", top = "center",
                            textStyle = list(color = "#e0e0e0", fontSize = 11)) |>
        echarts4r::e_theme("dark") |>
        htmlwidgets::onRender("function(el){el.style.background='transparent';}")
    })

    output$trend_plot <- echarts4r::renderEcharts4r({
      req(spp_level())
      trend_colors <- c(Increasing="#00f5d4", Stable="#00bbf9",
                         Decreasing="#f15bb5", Fluctuating="#fee440",
                         Unknown="#4d4d4d")
      df <- spp_level() |>
        dplyr::mutate(population_trend = dplyr::if_else(
          is.na(population_trend) | population_trend == "",
          "Unknown", population_trend)) |>
        dplyr::count(population_trend, name = "species") |>
        dplyr::mutate(
          color = trend_colors[population_trend],
          color = dplyr::if_else(is.na(color), "#bdc3c7", color)) |>
        dplyr::arrange(desc(species))
      grand_total <- sum(df$species)

      df |>
        echarts4r::e_charts(population_trend) |>
        echarts4r::e_pie(
          species, radius = c("45%","70%"),
          itemStyle = list(borderWidth = 1, borderColor = "#ffffff",
                           shadowBlur = 10, shadowColor = "rgba(0,245,212,0.4)"),
          label = list(show = TRUE, formatter = "{b}", color = "#e0e0e0", fontSize = 11),
          emphasis = list(
            itemStyle = list(shadowBlur = 30, shadowColor = "rgba(255,255,255,0.3)"),
            label     = list(show = TRUE, fontSize = 13, color = "#ffffff",
                             fontWeight = "bold"))) |>
        echarts4r::e_add_nested("itemStyle", color) |>
        echarts4r::e_tooltip(
          trigger = "item",
          formatter = htmlwidgets::JS(paste0(
            "function(p){return p.name+' - '+p.value+' spp ('+(p.value/",
            grand_total, "*100).toFixed(1)+'%)';}"))) |>
        echarts4r::e_legend(show = FALSE) |>
        echarts4r::e_theme("dark") |>
        htmlwidgets::onRender("function(el){el.style.background='transparent';}")
    })
  })
}
