# modules/mod_iucn.R
# ─────────────────────────────────────────────────────────────────────────────
# ARCHITECTURE:
#   renderLeaflet  → bare map (tiles only), runs once
#   observe #1     → main_layer group (threatened species choropleth)
#   observe #2     → wdpa_overlay group (independent)
#   observe #3     → zoom to country
# ─────────────────────────────────────────────────────────────────────────────

mod_iucn_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      style = "position: relative; width: 100%; height: 50vh;",
      leafletOutput(ns("map"), width = "100%", height = "100%"),
      absolutePanel(
        bottom = 20, left = 15, width = 300, height = 450,
        style = "z-index:500; background:rgba(13,27,42,0.85);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(204, 0, 0, 0.3);
                 padding:10px; overflow:hidden;",
        tags$div(
          style = "color:#e74c3c; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:6px;",
          icon("paw"), " Top areas by threatened species"
        ),
        echarts4r::echarts4rOutput(ns("top_pa_bar"), height = "390px")
      )
    ),
    fluidRow(
      style = "margin-top: 8px;",
      box(
        width = 4, title = "Species by IUCN Category",
        echarts4r::echarts4rOutput(ns("donut"), height = 320)
      ),
      box(
        width = 4, title = "Threatened Species by Family",
        echarts4r::echarts4rOutput(ns("threat_family"), height = 320)
      ),
      box(
        width = 4, title = "Population Trend",
        style = "background:#16213e; border:none;",
        echarts4r::echarts4rOutput(ns("trend_plot"), height = 320)
      )
    )
  )
}


mod_iucn_server <- function(id, data, layer_sel, country_sel = NULL,
                            full_data = NULL, source_label = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── One row per species ───────────────────────────────────────────────────
    spp_level <- reactive({
      req(data())
      data() |> distinct(sci_name, .keep_all = TRUE)
    })

    # ── Threatened richness per polygon ───────────────────────────────────────
    threatened_df <- reactive({
      req(data(), layer_sel())
      data() |>
        filter(iucn_group == "Threatened") |>
        group_by(poly_id) |>
        summarise(threatened = n_distinct(sci_name), .groups = "drop") |>
        filter(!is.na(poly_id), poly_id != "")
    })

    # ── Spatial join ──────────────────────────────────────────────────────────
    map_data <- reactive({
      req(threatened_df(), layer_sel())
      cfg      <- get_layer_cfg(layer_sel())
      lyr_sf   <- get_layer_sf(layer_sel())
      name_col <- cfg$name_col
      sel <- if (!is.null(country_sel)) country_sel() else "all"
      if (!is.null(sel) && sel != "all" && "pais" %in% names(lyr_sf))
        lyr_sf <- lyr_sf |> dplyr::filter(pais == sel)

      lyr_sf |>
        dplyr::left_join(threatened_df(),
                         by = setNames("poly_id", name_col),
                         relationship = "many-to-one") |>
        dplyr::mutate(
          pa_name    = .data[[name_col]],
          threatened = replace_na(threatened, 0)
        )
    })

    # ── WDPA overlay data ─────────────────────────────────────────────────────
    wdpa_overlay <- reactive({
      src <- if (!is.null(source_label)) source_label() else "range"
      stats <- if (src == "occ") wdpa_stats_occ else wdpa_stats_range
      prepare_wdpa_overlay(stats, "threatened", "threatened spp")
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

    # Keep map alive even when tab is hidden so proxy updates land
    outputOptions(output, "map", suspendWhenHidden = FALSE)

    # ═════════════════════════════════════════════════════════════════════════
    # OBSERVER 1 — main layer (threatened choropleth)
    # ═════════════════════════════════════════════════════════════════════════
    observe({
      md   <- req(map_data())
      vals <- md$threatened[md$threatened > 0]

      proxy <- leafletProxy(ns("map"), session) |>
        clearGroup("main_layer") |>
        clearControls()

      if (length(vals) == 0) return()

      r <- range(vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)

      pal_fn  <- colorNumeric(RColorBrewer::brewer.pal(9, "YlOrRd"), domain = r)
      pal_leg <- colorNumeric(rev(RColorBrewer::brewer.pal(9, "YlOrRd")),
                              domain = r, reverse = FALSE)

      proxy |>
        addPolygons(
          data             = md,
          group            = "main_layer",
          layerId          = ~ca_id,
          fillColor        = ~pal_fn(threatened),
          fillOpacity      = ~ifelse(threatened == 0, 0, 0.8),
          weight           = ~ifelse(threatened == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#e74c3c",
                                              bringToFront = FALSE),
          label            = ~paste0(pa_name, ": ", threatened, " threatened species")
        ) |>
        addLegend(
          position  = "bottomright", pal = pal_leg, values = vals,
          title     = "Threatened Species",
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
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
      df <- md |> sf::st_drop_geometry() |>
        mutate(lng = coords[, 1], lat = coords[, 2])
      if (!is.null(bounds)) {
        df <- df |> filter(lng >= bounds$west,  lng <= bounds$east,
                           lat >= bounds$south, lat <= bounds$north)
      }
      df |> select(ca_id, pa_name, threatened)
    })

    # ── Top areas bar chart ───────────────────────────────────────────────────
    output$top_pa_bar <- echarts4r::renderEcharts4r({
      df <- visible_polys() |>
        filter(threatened > 0) |>
        arrange(threatened) |>
        slice_tail(n = 15) |>
        mutate(initials = make_initials(pa_name))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      global_vals <- map_data()$threatened[map_data()$threatened > 0]
      r <- range(global_vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)

      pos      <- pmax(0, pmin(1, (df$threatened - r[1]) / (r[2] - r[1])))
      pal_fn   <- colorRampPalette(RColorBrewer::brewer.pal(9, "YlOrRd"))(1000)
      df$color <- pal_fn[round(pos * 999) + 1]

      df |>
        e_charts(pa_name) |>
        e_bar(threatened, legend = FALSE, itemStyle = list(borderWidth = 0)) |>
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
              return '<b>' + params[0].name + '</b><br/>Threatened: ' + params[0].value[0];
            }
          ")
        ) |>
        e_x_axis(
          name          = "Threatened Species",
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
              Shiny.setInputValue('iucn-map_hover_pa', params.name, {priority: 'event'});
            }
          ")
        ) |>
        e_on(
          query   = "series",
          event   = "mouseout",
          handler = htmlwidgets::JS("
            function(params) {
              Shiny.setInputValue('iucn-map_hover_pa', null, {priority: 'event'});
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
                    color = "#e74c3c", weight = 3, opacity = 1,
                    layerId = "highlight") |>
        addPopups(lng = cx, lat = cy,
                  popup = paste0("<b>", selected$pa_name, "</b><br>",
                                 "Threatened: <b>", selected$threatened, "</b>"))
    }, ignoreNULL = FALSE)

    observeEvent(input$map_hover_pa, {
      if (is.null(input$map_hover_pa)) {
        leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
      }
    }, ignoreNULL = FALSE)

    # ── IUCN donut ────────────────────────────────────────────────────────────
    output$donut <- echarts4r::renderEcharts4r({
      req(spp_level())
      iucn_colors <- c(
        "NE" = "#494848", "DD" = "#777777", "LC" = "#4D61D6",
        "NT" = "#3320B5", "VU" = "#7703F0", "EN" = "#9B00FB", "CR" = "#34006A"
      )
      df <- spp_level() |>
        mutate(iucn_lbl = if_else(is.na(iucn) | iucn == "", "NE", iucn)) |>
        count(iucn_lbl, name = "species") |>
        mutate(
          color = iucn_colors[as.character(iucn_lbl)],
          pct   = round(species / sum(species) * 100, 1)
        ) |>
        arrange(desc(species))

      grand_total <- sum(df$species)

      df |>
        e_charts(iucn_lbl) |>
        e_bar(species, legend = FALSE,
              itemStyle = list(borderRadius = c(4, 4, 0, 0))) |>
        e_add_nested("itemStyle", color) |>
        e_flip_coords() |>
        e_tooltip(
          trigger   = "axis",
          formatter = htmlwidgets::JS(paste0("
            function(params) {
              var grand_total = ", grand_total, ";
              var name  = params[0].name;
              var value = parseFloat(params[0].value[0]);
              var pct   = (value / grand_total * 100).toFixed(1);
              return name + ' - ' + value + ' species (' + pct + '%)';
            }
          "))
        ) |>
        e_datazoom(type = "slider", orient = "vertical",
                   startValue = 0, endValue = 6) |>
        e_toolbox_feature("dataZoom") |>
        e_toolbox_feature("restore") |>
        e_x_axis(
          name          = "Species",
          nameTextStyle = list(color = "#a0b4c8"),
          axisLabel     = list(color = "#a0b4c8"),
          splitLine     = list(show = FALSE),
          axisLine      = list(show = FALSE)
        ) |>
        e_y_axis(
          axisLabel = list(color = "#e0e0e0", fontSize = 11),
          splitLine = list(show = FALSE),
          axisLine  = list(show = FALSE)
        ) |>
        e_grid(left = "20%", right = "10%", top = "5%", bottom = "15%") |>
        e_legend(show = FALSE) |>
        e_theme("dark") |>
        htmlwidgets::onRender("
          function(el, x) { el.style.background = 'transparent'; }
        ")
    })

    # ── Threatened by family ──────────────────────────────────────────────────
    output$threat_family <- echarts4r::renderEcharts4r({
      iucn_colors <- c(CR = "#34006A", EN = "#9B00FB", VU = "#7703F0")
      df <- spp_level() |>
        filter(iucn %in% c("CR", "EN", "VU")) |>
        mutate(
          family_en = if_else(
            is.na(family_english_name) | family_english_name == "",
            family, family_english_name
          )
        ) |>
        count(family_en, iucn, name = "species") |>
        group_by(family_en) |> mutate(total = sum(species)) |> ungroup() |>
        slice_max(total, n = 15, with_ties = FALSE) |>
        mutate(family_en = forcats::fct_reorder(family_en, total))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      df |>
        group_by(iucn) |>
        e_charts(family_en) |>
        e_bar(species, stack = "total", legend = TRUE) |>
        e_color(unname(iucn_colors)) |>
        e_flip_coords() |>
        e_tooltip(
          trigger   = "axis",
          formatter = htmlwidgets::JS("
            function(params) {
              var result = params[0].name + '<br/>';
              var total  = 0;
              params.forEach(function(p) {
                result += p.marker + p.seriesName + ': ' + p.value[0] + '<br/>';
                total  += p.value[0];
              });
              result += '<b>Total: ' + total + '</b>';
              return result;
            }
          ")
        ) |>
        e_x_axis(
          axisLabel = list(color = "#a0b4c8"),
          splitLine = list(show = FALSE),
          axisLine  = list(show = FALSE)
        ) |>
        e_y_axis(
          axisLabel = list(color = "#e0e0e0", fontSize = 10),
          splitLine = list(show = FALSE),
          axisLine  = list(show = FALSE)
        ) |>
        e_grid(left = "25%", right = "15%", top = "5%", bottom = "10%") |>
        e_legend(
          orient    = "vertical",
          right     = "2%",
          top       = "center",
          textStyle = list(color = "#e0e0e0", fontSize = 11)
        ) |>
        e_theme("dark") |>
        htmlwidgets::onRender("
          function(el, x) { el.style.background = 'transparent'; }
        ")
    })

    # ── Population trend donut ────────────────────────────────────────────────
    output$trend_plot <- echarts4r::renderEcharts4r({
      req(spp_level())
      trend_colors <- c(
        "Increasing"  = "#00f5d4",
        "Stable"      = "#00bbf9",
        "Decreasing"  = "#f15bb5",
        "Fluctuating" = "#fee440",
        "Unknown"     = "#4d4d4d"
      )
      df <- spp_level() |>
        mutate(population_trend = if_else(
          is.na(population_trend) | population_trend == "", "Unknown", population_trend
        )) |>
        count(population_trend, name = "species") |>
        mutate(
          color = trend_colors[population_trend],
          color = if_else(is.na(color), "#bdc3c7", color)
        ) |>
        arrange(desc(species))

      grand_total <- sum(df$species)

      df |>
        e_charts(population_trend) |>
        e_pie(
          species,
          radius    = c("45%", "70%"),
          itemStyle = list(
            borderWidth = 1, borderColor = "#ffffff",
            shadowBlur = 10, shadowColor = "rgba(0, 245, 212, 0.4)"
          ),
          label    = list(show = TRUE, formatter = "{b}",
                          color = "#e0e0e0", fontSize = 11),
          emphasis = list(
            itemStyle = list(shadowBlur = 30,
                             shadowColor = "rgba(255,255,255,0.3)"),
            label     = list(show = TRUE, fontSize = 13,
                             color = "#ffffff", fontWeight = "bold")
          )
        ) |>
        e_add_nested("itemStyle", color) |>
        e_tooltip(
          trigger   = "item",
          formatter = htmlwidgets::JS(paste0("
            function(params) {
              var grand_total = ", grand_total, ";
              var pct = (params.value / grand_total * 100).toFixed(1);
              return params.name + ' - ' + params.value + ' species (' + pct + '%)';
            }
          "))
        ) |>
        e_legend(show = FALSE) |>
        e_theme("dark") |>
        htmlwidgets::onRender("
          function(el, x) { el.style.background = 'transparent'; }
        ")
    })
  })
}
