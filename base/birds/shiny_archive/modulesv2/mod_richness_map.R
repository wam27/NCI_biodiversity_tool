# modules/mod_richness_map.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map, runs once
#   observe #1     → main_layer (choropleth by richness_index)
#   observe #2     → wdpa_overlay (mirrors richness_index)
#   observe #3     → zoom to country
#
# Richness index selector: count | log_richness_km2 | biodiv_surplus_std
# Palette adapts: sequential for count/density, diverging for surplus
# ─────────────────────────────────────────────────────────────────────────────

mod_richness_map_ui <- function(id) {
  ns <- NS(id)

  tags$div(
    style = "position: relative; width: 100%; height: calc(100vh - 92px);",

    leafletOutput(ns("map"), width = "100%", height = "100%"),

    # ── Richness index selector — top right ───────────────────────────────────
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
        selected = "count",
        inline   = FALSE
      )
    ),

    # ── Bar chart overlay — bottom left ───────────────────────────────────────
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
                                    full_data = NULL, source_label = NULL,
                                    precomp = NULL, pre_map = NULL,
                                    spp_level_data = NULL,
                                    pre_centroids = NULL) {  # ← ADD
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ri_label <- reactive({
      RICHNESS_INDEX_LABELS[[req(input$richness_index)]]
    })

    output$bar_title_txt <- renderUI({
      tags$span(paste(" Top areas \u2014", ri_label()))
    })

    # ── Per-polygon stats (count + polygon-level metrics) ─────────────────────
    # REPLACE lines 76-91 with:
    richness_df <- reactive({
      req(layer_sel())
      src <- if (!is.null(source_label)) source_label() else "range"
      
      # Use pre-computed stats if available — instant lookup
      if (!is.null(precomp)) {
        stats <- if (src == "occ") precomp$occ else precomp$range
        return(stats[[layer_sel()]])
      }
      
      # Fallback: compute reactively (original behavior)
      req(data())
      data() |>
        group_by(poly_id) |>
        summarise(
          count              = n_distinct(sci_name),
          endemic_spp        = n_distinct(sci_name[endemic == TRUE]),
          rr_spp             = n_distinct(sci_name[range_area_km2 < 50000]),
          threatened_spp     = n_distinct(sci_name[iucn_group == "Threatened"]),
          richness_per_km2   = dplyr::first(richness_per_km2),
          log_richness_km2   = log1p(dplyr::first(richness_per_km2)),
          biodiv_surplus_std = dplyr::first(biodiv_surplus_std),
          .groups = "drop"
        ) |>
        filter(!is.na(poly_id), poly_id != "")
    })

    # ── Spatial join ──────────────────────────────────────────────────────────
    # REPLACE lines 94-116 with:
    map_data <- reactive({
      req(layer_sel())
      t1 <- proc.time()
      
      src <- if (!is.null(source_label)) source_label() else "range"
      sel <- if (!is.null(country_sel)) country_sel() else "all"
      lid <- layer_sel()
      
      if (!is.null(pre_map)) {
        maps <- if (src == "occ") pre_map$occ else pre_map$range
        md   <- maps[[lid]]
        if (!is.null(sel) && sel != "all" && "pais" %in% names(md))
          md <- md |> dplyr::filter(pais == sel)
        cat(sprintf("map_data FAST PATH [%s/%s]: %.2fs\n",
                    lid, src, (proc.time()-t1)["elapsed"]))
        return(md)
      }
      
      message(sprintf("map_data SLOW PATH [%s/%s]: computing...\n", lid, src))
      
      # ── Fallback: original reactive join ─────────────────────────────────────
      req(richness_df())
      cfg      <- get_layer_cfg(lid)
      lyr_sf   <- get_layer_sf(lid)
      name_col <- cfg$name_col
      if (!is.null(sel) && sel != "all" && "pais" %in% names(lyr_sf))
        lyr_sf <- lyr_sf |> dplyr::filter(pais == sel)
      
      lyr_sf |>
        dplyr::left_join(richness_df(),
                         by = setNames("poly_id", name_col),
                         relationship = "many-to-one") |>
        dplyr::mutate(
          pa_name            = .data[[name_col]],
          count              = replace_na(count, 0),
          endemic_spp        = replace_na(endemic_spp, 0),
          rr_spp             = replace_na(rr_spp, 0),
          threatened_spp     = replace_na(threatened_spp, 0),
          richness_per_km2   = replace_na(richness_per_km2, 0),
          log_richness_km2   = replace_na(log_richness_km2, 0),
          biodiv_surplus_std = replace_na(biodiv_surplus_std, 0)
        )
    })

    # ── WDPA overlay (mirrors richness index) ─────────────────────────────────
    wdpa_overlay <- reactive({
      ri       <- req(input$richness_index)
      src      <- if (!is.null(source_label)) source_label() else "range"
      overlays <- if (src == "occ") WDPA_OVERLAY_OCC else WDPA_OVERLAY_RANGE
      overlays[[ri]]
    })

    # ═════════════════════════════════════════════════════════════════════════
    # MAP — bare shell
    # ═════════════════════════════════════════════════════════════════════════
    output$map <- renderLeaflet({
      bbox <- sf::st_bbox(countries_sf)
      leaflet(options = leafletOptions(
        preferCanvas = FALSE,     # ← SVG mode: enables hover labels on polygons
        zoomSnap     = 0.5,
        zoomDelta    = 0.5
      )) |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]],
                  bbox[["xmax"]], bbox[["ymax"]])
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main layer (palette adapts to metric type)
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      
      t1 <- proc.time()
      
      md <- req(map_data())
      ri <- req(input$richness_index)
      vals    <- md[[ri]]
      is_div  <- ri %in% DIVERGING_INDICES
      is_count <- (ri == "count")

      # Build adaptive palette
      pal_info <- make_palette(vals, ri)

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |> clearControls()

      if (length(pal_info$pos_vals) == 0) return()

      # Opacity: hide zeros for counts; faint for zero in continuous
      f_opacity <- if (is_count) {
        ifelse(vals == 0, 0, 0.8)
      } else if (is_div) {
        ifelse(is.finite(vals), 0.8, 0)
      } else {
        ifelse(!is.finite(vals) | vals == 0, 0.05, 0.8)
      }

      f_weight <- if (is_count) ifelse(vals == 0, 0, 0.4) else 0.4

      proxy |>
        addPolygons(
          data = md, group = "main_layer", layerId = ~ca_id,
          fillColor = pal_info$pal_fn(vals),
          fillOpacity = f_opacity, weight = f_weight, color = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#000",
                                              bringToFront = FALSE),
          label = paste0(md$pa_name, ": ",
                         sapply(vals, format_ri, ri = ri), " ",
                         RICHNESS_INDEX_SHORT[[ri]])
        ) |>
        addLegend(position = "bottomright",
                  pal = pal_info$pal_leg_fn,
                  values = pal_info$pos_vals,
                  title = ri_label())
      message(sprintf("addPolygons [%s]: %.2fs",
                      layer_sel(), (proc.time()-t1)["elapsed"]))
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 2 — WDPA overlay
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      t1 <- proc.time()
      overlay <- req(wdpa_overlay())
      csel    <- if (!is.null(country_sel)) country_sel() else "all"
      add_wdpa_layer(leafletProxy(ns("map"), session), overlay, csel)
      message(sprintf("wdpa_overlay [richness]: %.2fs", (proc.time()-t1)["elapsed"]))
    })

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 3 — zoom
    # ═════════════════════════════════════════════════════════════════════════
    observeEvent(country_sel(), {
      req(country_sel())
      zoom_bbox <- if (country_sel() == "all") sf::st_bbox(countries_sf)
      else countries_sf |> dplyr::filter(country == country_sel()) |> sf::st_bbox()
      leafletProxy(ns("map"), session) |>
        fitBounds(zoom_bbox[["xmin"]], zoom_bbox[["ymin"]],
                  zoom_bbox[["xmax"]], zoom_bbox[["ymax"]])
    })

    # ── Visible polygons ──────────────────────────────────────────────────────
    visible_polys <- reactive({
      t1 <- proc.time()
      bounds <- input$map_bounds
      src    <- if (!is.null(source_label)) source_label() else "range"
      sel    <- if (!is.null(country_sel)) country_sel() else "all"
      lid    <- layer_sel()
      
      # Fast path — pre-computed centroids
      if (!is.null(pre_centroids)) {
        centroids <- if (src == "occ") pre_centroids$occ else pre_centroids$range
        df <- centroids[[lid]]
        if (!is.null(sel) && sel != "all" && "pais" %in% names(df))
          df <- df |> dplyr::filter(pais == sel)
      } else {
        # Fallback
        md     <- map_data()
        cents  <- suppressWarnings(sf::st_centroid(md))
        coords <- sf::st_coordinates(cents)
        df     <- md |> sf::st_drop_geometry() |>
          dplyr::mutate(lng = coords[, 1], lat = coords[, 2])
      }
      
      if (!is.null(bounds))
        df <- df |> dplyr::filter(
          lng >= bounds$west,  lng <= bounds$east,
          lat >= bounds$south, lat <= bounds$north)
      message(sprintf("visible_polys: pre_centroids_null=%s lid=%s",
                      is.null(pre_centroids), layer_sel()))
      
      df
    })

    # ── Bar chart (shows active richness index) ───────────────────────────────
    output$richness_bar <- echarts4r::renderEcharts4r({
      t1 <- proc.time()
      ri     <- req(input$richness_index)
      is_div <- ri %in% DIVERGING_INDICES
      
      vp <- visible_polys()
      message(sprintf("richness_bar input: rows=%d has_count=%s",
                      nrow(vp), "count" %in% names(vp)))
      
      df <- vp |> mutate(value = .data[[ri]])
      message(sprintf("richness_bar after mutate: value_gt0=%d value_NA=%d",
                      sum(df$value > 0, na.rm=TRUE),
                      sum(is.na(df$value))))
      
      if (is_div) {
        df <- df |> filter(is.finite(value) & value != 0) |>
          mutate(abs_val = abs(value)) |>
          arrange(abs_val) |> slice_tail(n = 15) |>
          arrange(value)
      } else {
        df <- df |> filter(is.finite(value) & value > 0) |>
          arrange(value) |> slice_tail(n = 15)
      }
      message(sprintf("richness_bar after filter+slice: rows=%d", nrow(df)))

      df <- df |> mutate(initials = make_initials(pa_name))
      if (nrow(df) == 0) return(echarts4r::e_charts())

      # Color bars using the same palette as the map
      all_vals <- map_data()[[ri]]
      pal_info <- make_palette(all_vals, ri)

      bar_colors <- pal_info$pal_fn(df$value)
      df$color <- bar_colors
      message(sprintf("richness_bar: %.2fs", (proc.time()-t1)["elapsed"]))

      df |>
        e_charts(pa_name) |>
        e_bar(value, legend = FALSE, itemStyle = list(borderWidth = 0)) |>
        e_add_nested("itemStyle", color) |>
        e_flip_coords() |>
        e_labels(
          position = "left", color = "#ffffff", fontSize = 9, fontWeight = "bold",
          formatter = htmlwidgets::JS(paste0(
            "(function(){var l=", jsonlite::toJSON(df$initials),
            ";return function(p){return l[p.dataIndex]};})()"
          ))
        ) |>
        e_tooltip(
          trigger = "axis",
          formatter = htmlwidgets::JS(paste0("
            function(params){
              return '<b>'+params[0].name+'</b><br/>",
              ri_label(), ": '+params[0].value[0];
            }
          "))
        ) |>
        e_x_axis(name = ri_label(), nameLocation = "middle", nameGap = 25,
                 nameTextStyle = list(color = "#a0b4c8", fontSize = 10),
                 axisLabel = list(show = TRUE, color = "#a0b4c8", fontSize = 9),
                 splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        e_y_axis(axisLabel = list(show = FALSE),
                 splitLine = list(show = FALSE), axisLine = list(show = FALSE)) |>
        e_grid(left = "18%", right = "20%", top = "2%", bottom = "15%") |>
        e_on(query = "series", event = "mouseover",
             handler = htmlwidgets::JS(paste0(
               "(function(){var ids=", jsonlite::toJSON(df$ca_id), ";",
               "return function(p){Shiny.setInputValue('map-map_hover_pa',",
               "ids[p.dataIndex]+'|||'+p.name,{priority:'event'});};",
               "})()"
             ))) |>
        e_on(query = "series", event = "mouseout",
             handler = htmlwidgets::JS("function(p){Shiny.setInputValue('map-map_hover_pa',null,{priority:'event'});}")) |>
        e_theme("dark") |>
        htmlwidgets::onRender("function(el){el.style.background='transparent';}")
    })

    # ── Hover → highlight ─────────────────────────────────────────────────────
    observeEvent(input$map_hover_pa, {
      val <- input$map_hover_pa
      if (is.null(val) || val == "") {
        leafletProxy(ns("map"), session) |>
          clearGroup("highlight") |> clearPopups()
        return()
      }
      
      # Parse "ca_id|||pa_name"
      parts      <- strsplit(val, "|||", fixed = TRUE)[[1]]
      hover_caid <- as.integer(parts[1])
      
      # Match by unique ca_id
      selected <- isolate(map_data()) |>
        dplyr::filter(ca_id == hover_caid)
      if (nrow(selected) == 0) return()
      
      # Robust centroid with fallbacks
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
      
      ri  <- isolate(input$richness_index)
      val_ri <- selected[[ri]]
      
      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data = selected, group = "highlight",
                    fill = FALSE, color = "#4fc3f7",
                    weight = 3, opacity = 1,
                    layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0(
                    "<b>", selected$pa_name, "</b><br>",
                    ri_label(), ": <b>", format_ri(val_ri, ri), "</b><br>",
                    "Species: <b>",          selected$count,          "</b><br>",
                    "Endemics: <b>",         selected$endemic_spp,    "</b><br>",
                    "Range-restricted: <b>", selected$rr_spp,         "</b><br>",
                    "Threatened: <b>",       selected$threatened_spp, "</b>"
                  ))
    }, ignoreNULL = FALSE, priority = 10)
    
    # Keep the mouseout observer:
    observeEvent(input$map_hover_pa, {
      if (is.null(input$map_hover_pa))
        leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |> clearPopups()
    }, ignoreNULL = FALSE)
  })
}
