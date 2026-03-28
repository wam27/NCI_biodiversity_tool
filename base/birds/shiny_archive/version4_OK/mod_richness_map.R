# modules/mod_richness_map.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map (tiles only), runs once
#   observe #1     → main_layer group (conservation units + legend)
#   observe #2     → wdpa_overlay group (independent, never cleared by #1)
#   observe #3     → zoom to country
# ─────────────────────────────────────────────────────────────────────────────

mod_richness_map_ui <- function(id) {
  ns <- NS(id)
  
  tags$div(
    style = "position: relative; width: 100%; height: calc(100vh - 92px);",
    
    leafletOutput(ns("map"), width = "100%", height = "100%"),
    
    absolutePanel(
      bottom = 30, left = 15,
      width  = 300, height = 400,
      style  = "
        z-index: 500;
        background: rgba(13, 27, 42, 0.85);
        border-radius: 8px;
        backdrop-filter: blur(4px);
        border: 1px solid rgba(79, 195, 247, 0.2);
        padding: 10px;
        overflow: hidden;
      ",
      tags$div(
        style = "color: #4fc3f7; font-size: 10px; font-weight: 700;
                 text-transform: uppercase; letter-spacing: 0.8px;
                 margin-bottom: 6px;",
        icon("map-marker-alt"), " Top areas by richness"
      ),
      echarts4r::echarts4rOutput(ns("richness_bar"), height = "390px")
    )
  )
}


mod_richness_map_server <- function(id, data, layer_sel, country_sel = NULL,
                                    full_data = NULL, source_label = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Richness per polygon ──────────────────────────────────────────────────
    richness_df <- reactive({
      req(data(), layer_sel())
      data() |>
        group_by(poly_id) |>
        summarise(
          richness       = n_distinct(sci_name),
          endemic_spp    = n_distinct(sci_name[endemic == TRUE]),
          rr_spp         = n_distinct(sci_name[range_area_km2 < 50000]),
          threatened_spp = n_distinct(sci_name[iucn_group == "Threatened"]),
          .groups = "drop"
        ) |>
        filter(!is.na(poly_id), poly_id != "")
    })

    # ── Spatial join ──────────────────────────────────────────────────────────
    map_data <- reactive({
      req(richness_df(), layer_sel())
      cfg      <- get_layer_cfg(layer_sel())
      lyr_sf   <- get_layer_sf(layer_sel())
      name_col <- cfg$name_col
      sel      <- if (!is.null(country_sel)) country_sel() else "all"
      if (!is.null(sel) && sel != "all" && "pais" %in% names(lyr_sf))
        lyr_sf <- lyr_sf |> dplyr::filter(pais == sel)

      lyr_sf |>
        dplyr::left_join(richness_df(), by = setNames("poly_id", name_col),
                         relationship = "many-to-one") |>
        dplyr::mutate(
          pa_name        = .data[[name_col]],
          richness       = replace_na(richness,       0),
          endemic_spp    = replace_na(endemic_spp,    0),
          rr_spp         = replace_na(rr_spp,         0),
          threatened_spp = replace_na(threatened_spp, 0)
        )
    })

    # ── WDPA overlay data (depends only on data source) ───────────────────────
    wdpa_overlay <- reactive({
      src <- if (!is.null(source_label)) source_label() else "range"
      stats <- if (src == "occ") wdpa_stats_occ else wdpa_stats_range
      prepare_wdpa_overlay(stats, "richness", "spp")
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

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main conservation-unit layer
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      md   <- req(map_data())
      vals <- md$richness[md$richness > 0]

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |>
        clearControls()

      if (length(vals) == 0) return()

      r <- range(vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)

      pal_fn     <- colorNumeric(viridisLite::turbo(100, begin = 0.1, end = 0.9),
                                 domain = r, na.color = "transparent")
      pal_leg_fn <- colorNumeric(rev(viridisLite::turbo(100, begin = 0.1, end = 0.9)),
                                 domain = r, reverse = FALSE)

      proxy |>
        addPolygons(
          data             = md,
          group            = "main_layer",
          layerId          = ~ca_id,
          fillColor        = ~pal_fn(richness),
          fillOpacity      = ~ifelse(richness == 0, 0, 0.8),
          weight           = ~ifelse(richness == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#000",
                                              bringToFront = FALSE),
          label            = ~paste0(pa_name, ": ", richness, " spp")
        ) |>
        addLegend(position = "bottomright", pal = pal_leg_fn,
                  values = vals, title = "Richness")
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 2 — WDPA overlay (independent of main layer)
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
      df <- md |>
        sf::st_drop_geometry() |>
        mutate(lng = coords[, 1], lat = coords[, 2])
      if (!is.null(bounds)) {
        df <- df |>
          filter(lng >= bounds$west,  lng <= bounds$east,
                 lat >= bounds$south, lat <= bounds$north)
      }
      df |> select(ca_id, pa_name, richness, endemic_spp, rr_spp, threatened_spp)
    })

    # ── Bar chart ─────────────────────────────────────────────────────────────
    output$richness_bar <- echarts4r::renderEcharts4r({
      df <- visible_polys() |>
        filter(richness > 0) |>
        arrange(richness) |>
        slice_tail(n = 15) |>
        mutate(initials = make_initials(pa_name))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      all_r <- map_data()$richness
      r     <- range(all_r[all_r > 0], na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)

      pos      <- pmax(0, pmin(1, (df$richness - r[1]) / (r[2] - r[1])))
      pal_fn   <- colorRampPalette(viridisLite::turbo(9, begin = 0.1, end = 0.9))(1000)
      df$color <- pal_fn[round(pos * 999) + 1]

      df |>
        e_charts(pa_name) |>
        e_bar(richness, legend = FALSE, itemStyle = list(borderWidth = 0)) |>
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
          formatter = htmlwidgets::JS("
            function(params) {
              return '<b>' + params[0].name + '</b><br/>Richness: ' + params[0].value[0];
            }
          ")
        ) |>
        e_x_axis(
          name          = "Richness",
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
              Shiny.setInputValue('map-map_hover_pa', params.name, {priority: 'event'});
            }
          ")
        ) |>
        e_on(
          query   = "series",
          event   = "mouseout",
          handler = htmlwidgets::JS("
            function(params) {
              Shiny.setInputValue('map-map_hover_pa', null, {priority: 'event'});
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

      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data = selected, group = "highlight", fill = FALSE,
                    color = "#4fc3f7", weight = 3, opacity = 1,
                    layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0("<b>", selected$pa_name, "</b><br>",
                                 "Richness: <b>",         selected$richness,       "</b><br>",
                                 "Endemics: <b>",         selected$endemic_spp,    "</b><br>",
                                 "Range-restricted: <b>", selected$rr_spp,         "</b><br>",
                                 "Threatened: <b>",       selected$threatened_spp, "</b>"))
    }, ignoreNULL = FALSE)
  })
}
