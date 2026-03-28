# modules/mod_endemic.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map (tiles only), runs once
#   observe #1     → main_layer group (metric-dependent choropleth)
#   observe #2     → wdpa_overlay group (metric-dependent stats)
#   observe #3     → zoom to country
# ─────────────────────────────────────────────────────────────────────────────

mod_endemic_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      style = "position: relative; width: 100%; height: 85vh;",
      leafletOutput(ns("map"), width = "100%", height = "100%"),

      # Radio button switcher — top right
      absolutePanel(
        top = 10, right = 10, width = 240,
        style = "z-index:500; background:rgba(13,27,42,0.88);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(39,174,96,0.3);
                 padding:10px;",
        tags$div(
          style = "color:#27ae60; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:8px;",
          icon("layer-group"), " Map metric"
        ),
        tags$style(HTML(paste0(
          "#", ns("metric"), " .radio label { color: #e0e0e0 !important; font-size: 12px; }"
        ))),
        radioButtons(
          ns("metric"), label = NULL,
          choices = c(
            "Endemic species"  = "endemic",
            "Range size"       = "range_size",
            "Migratory"        = "migratory"
          ),
          selected = "endemic",
          inline   = FALSE
        ),

        # Range size slider
        conditionalPanel(
          condition = sprintf("input['%s'] == 'range_size'", ns("metric")),
          tags$div(
            style = "margin-top: 8px;",
            tags$div(
              style = "color:#a0b4c8; font-size:10px; font-weight:600;
                       text-transform:uppercase; letter-spacing:0.6px; margin-bottom:4px;",
              "Max range size (km\u00B2)"
            ),
            sliderInput(
              ns("range_threshold"), label = NULL,
              min = 10000, max = 100000, value = 50000, step = 10000, ticks = FALSE
            )
          )
        ),

        # Migration type checkboxes
        conditionalPanel(
          condition = sprintf("input['%s'] == 'migratory'", ns("metric")),
          tags$style(HTML(paste0(
            "#", ns("migration_types"), " .checkbox label { color: #e0e0e0 !important; font-size: 12px; }"
          ))),
          tags$div(
            style = "margin-top: 8px;",
            tags$div(
              style = "color:#a0b4c8; font-size:10px; font-weight:600;
                       text-transform:uppercase; letter-spacing:0.6px; margin-bottom:4px;",
              "Migration type"
            ),
            checkboxGroupInput(
              ns("migration_types"), label = NULL,
              choices = c(
                "Full Migrant"        = "Full Migrant",
                "Altitudinal Migrant" = "Altitudinal Migrant",
                "Nomadic"             = "Nomadic"
              ),
              selected = c("Full Migrant", "Altitudinal Migrant", "Nomadic")
            )
          )
        )
      ),

      # Bar overlay — bottom left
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
                               full_data = NULL, source_label = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Active metric label ───────────────────────────────────────────────────
    metric_label <- reactive({
      switch(input$metric,
             endemic    = "Endemic species",
             range_size = paste0("Range < ", format(input$range_threshold, big.mark = ","), " km\u00B2"),
             migratory  = paste(input$migration_types, collapse = " / ")
      )
    })

    output$bar_title_txt <- renderUI({
      tags$span(paste("Top areas \u2014", metric_label()))
    })

    # ── Per-polygon richness for all three metrics ────────────────────────────
    poly_df <- reactive({
      req(data(), layer_sel(), input$metric)
      rng_thr <- if (!is.null(input$range_threshold)) input$range_threshold else 50000
      mig_types <- if (!is.null(input$migration_types)) input$migration_types else
        c("Full Migrant", "Altitudinal Migrant", "Nomadic")

      data() |>
        group_by(poly_id) |>
        summarise(
          endemic    = n_distinct(sci_name[!is.na(endemic) & endemic]),
          range_size = n_distinct(sci_name[!is.na(range_area_km2) &
                                            range_area_km2 < rng_thr]),
          migratory  = n_distinct(sci_name[migration %in% mig_types]),
          .groups    = "drop"
        ) |>
        filter(!is.na(poly_id), poly_id != "")
    })

    # ── Spatial join ──────────────────────────────────────────────────────────
    map_data <- reactive({
      req(poly_df(), layer_sel())
      cfg      <- get_layer_cfg(layer_sel())
      lyr_sf   <- get_layer_sf(layer_sel())
      name_col <- cfg$name_col
      sel <- if (!is.null(country_sel)) country_sel() else "all"
      if (!is.null(sel) && sel != "all" && "pais" %in% names(lyr_sf))
        lyr_sf <- lyr_sf |> dplyr::filter(pais == sel)

      lyr_sf |>
        dplyr::left_join(poly_df(),
                         by = setNames("poly_id", name_col),
                         relationship = "many-to-one") |>
        dplyr::mutate(
          pa_name    = .data[[name_col]],
          endemic    = replace_na(endemic,    0),
          range_size = replace_na(range_size, 0),
          migratory  = replace_na(migratory,  0)
        )
    })

    # ── WDPA overlay data (metric-dependent) ──────────────────────────────────
    wdpa_overlay <- reactive({
      req(full_data(), input$metric)
      src <- if (!is.null(source_label)) source_label() else "range"

      metric <- input$metric
      if (metric == "endemic") {
        # Use pre-computed stats
        stats <- if (src == "occ") wdpa_stats_occ else wdpa_stats_range
        return(prepare_wdpa_overlay(stats, "endemic", "endemic spp"))
      }

      # For range_size and migratory we need to compute on the fly
      # but this is a lightweight operation (only wdpa rows)
      wdpa_rows <- full_data() |> dplyr::filter(layer == "wdpa")

      if (metric == "range_size") {
        thr <- if (!is.null(input$range_threshold)) input$range_threshold else 50000
        wdpa_stat <- wdpa_rows |>
          dplyr::group_by(poly_id) |>
          dplyr::summarise(
            stat_value = dplyr::n_distinct(
              sci_name[!is.na(range_area_km2) & range_area_km2 < thr], na.rm = TRUE),
            .groups = "drop"
          )
        label_text <- paste0("spp < ", format(thr, big.mark = ","), " km\u00B2")
      } else {
        mig_types <- if (!is.null(input$migration_types)) input$migration_types else
          c("Full Migrant", "Altitudinal Migrant", "Nomadic")
        wdpa_stat <- wdpa_rows |>
          dplyr::group_by(poly_id) |>
          dplyr::summarise(
            stat_value = dplyr::n_distinct(
              sci_name[migration %in% mig_types], na.rm = TRUE),
            .groups = "drop"
          )
        label_text <- "migratory spp"
      }

      wdpa_sf |>
        dplyr::left_join(wdpa_stat, by = c("name" = "poly_id")) |>
        dplyr::mutate(
          stat_value = tidyr::replace_na(stat_value, 0L),
          stat_label = label_text
        )
    })

    # ═════════════════════════════════════════════════════════════════════════
    # MAP — bare shell, runs once
    # ═════════════════════════════════════════════════════════════════════════
    output$map <- renderLeaflet({
      bbox <- sf::st_bbox(countries_sf)
      leaflet() |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]])
    })
    
    outputOptions(output, "map", suspendWhenHidden = FALSE)

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main layer (metric-dependent choropleth)
    # Reacts to: map_data(), input$metric
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      md     <- req(map_data())
      metric <- req(input$metric)
      vals   <- md[[metric]]
      pos_vals <- vals[vals > 0]

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |>
        clearControls()

      if (length(pos_vals) == 0) return()

      r <- range(pos_vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)

      pal_fn  <- colorNumeric(viridisLite::viridis(100, option = "D"), domain = r)
      pal_leg <- colorNumeric(rev(viridisLite::viridis(100, option = "D")),
                              domain = r, reverse = FALSE)

      proxy |>
        addPolygons(
          data             = md,
          group            = "main_layer",
          layerId          = ~ca_id,
          fillColor        = pal_fn(vals),
          fillOpacity      = ifelse(vals == 0, 0, 0.8),
          weight           = ifelse(vals == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#27ae60",
                                              bringToFront = FALSE),
          label            = paste0(md$pa_name, ": ", vals, " ", metric_label())
        ) |>
        addLegend(
          position  = "bottomright", pal = pal_leg, values = pos_vals,
          title     = metric_label(),
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 2 — WDPA overlay (reacts to metric/threshold/migration changes)
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      overlay <- req(wdpa_overlay())
      csel    <- if (!is.null(country_sel)) country_sel() else "all"
      add_wdpa_layer(leafletProxy(ns("map"), session), overlay, csel)
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 3 — zoom on country change
    # ═════════════════════════════════════════════════════════════════════════
    observeEvent(country_sel(), {
      req(country_sel())
      zoom_bbox <- if (country_sel() == "all") {
        sf::st_bbox(countries_sf)
      } else {
        countries_sf |> dplyr::filter(country == country_sel()) |> sf::st_bbox()
      }
      leafletProxy(ns("map"), session) |>
        fitBounds(zoom_bbox[["xmin"]], zoom_bbox[["ymin"]],
                  zoom_bbox[["xmax"]], zoom_bbox[["ymax"]])
    })

    # ── Visible polygons ──────────────────────────────────────────────────────
    visible_polys <- reactive({
      bounds <- input$map_bounds
      md     <- map_data()
      cents  <- suppressWarnings(sf::st_centroid(md))
      coords <- sf::st_coordinates(cents)
      df <- md |> sf::st_drop_geometry() |>
        mutate(lng = coords[, 1], lat = coords[, 2])
      if (!is.null(bounds)) {
        df <- df |> filter(lng >= bounds$west,  lng <= bounds$east,
                           lat >= bounds$south, lat <= bounds$north)
      }
      df |> select(ca_id, pa_name, endemic, range_size, migratory)
    })

    # ── Bar overlay ───────────────────────────────────────────────────────────
    output$rr_bar <- echarts4r::renderEcharts4r({
      metric <- input$metric
      df <- visible_polys() |>
        rename(value = all_of(metric)) |>
        filter(value > 0) |>
        arrange(value) |>
        slice_tail(n = 15) |>
        mutate(initials = make_initials(pa_name))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      global_vals <- map_data()[[metric]]
      r <- range(global_vals[global_vals > 0], na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)

      pos      <- pmax(0, pmin(1, (df$value - r[1]) / (r[2] - r[1])))
      pal_fn   <- colorRampPalette(viridisLite::viridis(9, option = "D"))(1000)
      df$color <- pal_fn[round(pos * 999) + 1]

      df |>
        e_charts(pa_name) |>
        e_bar(value, legend = FALSE, itemStyle = list(borderWidth = 0)) |>
        e_add_nested("itemStyle", color) |>
        e_flip_coords() |>
        e_labels(
          position   = "left",
          color      = "#ffffff",
          fontSize   = 9,
          fontWeight = "bold",
          formatter  = htmlwidgets::JS(paste0(
            "(function() {",
            "  var labels = ", jsonlite::toJSON(df$initials), ";",
            "  return function(params) { return labels[params.dataIndex]; };",
            "})()"
          ))
        ) |>
        e_tooltip(
          trigger   = "axis",
          formatter = htmlwidgets::JS(paste0("
            function(params) {
              return '<b>' + params[0].name + '</b><br/>",
              metric_label(), ": ' + params[0].value[0];
            }
          "))
        ) |>
        e_x_axis(
          name          = metric_label(),
          nameLocation  = "middle",
          nameGap       = 25,
          nameTextStyle = list(color = "#a0b4c8", fontSize = 10),
          axisLabel     = list(show = TRUE, color = "#a0b4c8", fontSize = 9),
          splitLine     = list(show = FALSE),
          axisLine      = list(show = FALSE)
        ) |>
        e_y_axis(
          axisLabel = list(show = FALSE),
          splitLine = list(show = FALSE),
          axisLine  = list(show = FALSE)
        ) |>
        e_grid(left = "18%", right = "20%", top = "2%", bottom = "15%") |>
        e_on(
          query   = "series",
          event   = "mouseover",
          handler = htmlwidgets::JS("
            function(params) {
              Shiny.setInputValue('endemic-map_hover_pa', params.name, {priority:'event'});
            }
          ")
        ) |>
        e_on(
          query   = "series",
          event   = "mouseout",
          handler = htmlwidgets::JS("
            function(params) {
              Shiny.setInputValue('endemic-map_hover_pa', null, {priority:'event'});
            }
          ")
        ) |>
        e_theme("dark") |>
        htmlwidgets::onRender("
          function(el, x) { el.style.background = 'transparent'; }
        ")
    })

    # Hover → map highlight
    observeEvent(input$map_hover_pa, {
      pa <- input$map_hover_pa
      if (is.null(pa) || pa == "") {
        leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
        return()
      }
      selected <- map_data() |> dplyr::filter(pa_name == pa)
      if (nrow(selected) == 0) return()

      centroid <- suppressWarnings(sf::st_point_on_surface(selected))
      cx <- sf::st_coordinates(centroid)[1, 1]
      cy <- sf::st_coordinates(centroid)[1, 2]
      if (is.na(cx) || is.na(cy) || !is.finite(cx) || !is.finite(cy)) return()

      metric <- input$metric
      val    <- selected[[metric]]
      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data = selected, group = "highlight", fill = FALSE,
                    color = "#27ae60", weight = 3, opacity = 1,
                    layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0(
                    "<b>", selected$pa_name, "</b><br>",
                    metric_label(), ": <b>", val, "</b><br>",
                    "Endemic: <b>",    selected$endemic,    "</b><br>",
                    "Range size: <b>", selected$range_size, "</b><br>",
                    "Migratory: <b>",  selected$migratory,  "</b>"
                  ))
    }, ignoreNULL = FALSE)
  })
}
