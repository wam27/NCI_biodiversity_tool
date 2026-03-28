# modules/mod_endemic.R
# data()      : pre-filtered from app.R
# layer_sel() : reactive passed from app.R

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
        # Radio buttons — top right panel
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
        
        conditionalPanel(
          condition = "input.main_tabs == 'endemic'",
          tags$div(
            style = "margin-top: 4px;"
          )
        ),
        
        # Range size slider — shown only when range_size selected
        conditionalPanel(
          condition = sprintf("input['%s'] == 'range_size'", ns("metric")),
          tags$div(
            style = "margin-top: 8px;",
            tags$div(
              style = "color:#a0b4c8; font-size:10px; font-weight:600;
               text-transform:uppercase; letter-spacing:0.6px; margin-bottom:4px;",
              "Max range size (km²)"
            ),
            sliderInput(
              ns("range_threshold"),
              label = NULL,
              min   = 10000,
              max   = 100000,
              value = 50000,
              step  = 10000,
              ticks = FALSE
            )
          )
        ),
        
        # Migration type selector — shown only when migratory selected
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
              ns("migration_types"),
              label    = NULL,
              choices  = c(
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


mod_endemic_server <- function(id, data, layer_sel, country_sel = NULL, show_wdpa = NULL, full_data = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # wdpa_richness — use full_data instead of data(), remove duplicate definition
    wdpa_richness <- reactive({
      req(full_data())
      
      richness_wdpa <- full_data() |>
        dplyr::filter(layer == "wdpa") |>
        dplyr::group_by(poly_id) |>
        dplyr::summarise(richness = dplyr::n_distinct(sci_name, na.rm = TRUE), .groups = "drop")
      
      wdpa_sf |>
        dplyr::left_join(richness_wdpa, by = c("name" = "poly_id")) |>
        dplyr::mutate(richness = tidyr::replace_na(richness, 0))
    }) |> bindCache(full_data())   # <-- cache keyed to data, avoids recompute on toggle
    
    # ── WDPA overlay helper — call this instead of repeating addPolygons ──
    add_wdpa_overlay <- function(proxy, country_sel_val = "all") {
      overlay <- wdpa_richness()
      if (country_sel_val != "all" && "pais" %in% names(overlay)) {
        overlay <- overlay |> dplyr::filter(pais == country_sel_val)
      }
      proxy |>
        clearGroup("wdpa_overlay") |>
        addPolygons(
          data         = overlay,
          group        = "wdpa_overlay",
          layerId      = paste0("wdpa_", overlay$ca_id),
          fillColor    = "#444444",
          fillOpacity  = 0.3,
          weight       = 0.5,
          color        = "#888888",
          label        = ~paste0(name, " (WDPA) — ", richness, " spp"),
          labelOptions = labelOptions(
            style = list(
              "background-color" = "rgba(13, 27, 42, 0.85)",
              "color"            = "#e0e0e0",
              "border-color"     = "rgba(79, 195, 247, 0.3)",
              "border-radius"    = "4px",
              "font-size"        = "12px"
            )
          )
        )
    }
    
    # ── WDPA toggle observer ──────────────────────────────────────────────
    observeEvent(show_wdpa(), {
      proxy <- leafletProxy(ns("map"), session)
      if (isTRUE(show_wdpa())) {
        sel <- if (!is.null(country_sel)) country_sel() else "all"
        add_wdpa_overlay(proxy, sel)
      } else {
        proxy |> clearGroup("wdpa_overlay")
      }
    }, ignoreNULL = FALSE)
    
    observeEvent(map_data(), {
      md    <- map_data()
      vals  <- md$richness[md$richness > 0]   # adjust column per module
      
      if (length(vals) == 0) return()
      
      r <- range(vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)
      
      pal_fn     <- leaflet::colorNumeric(viridisLite::turbo(100, begin=0.1, end=0.9), domain=r)
      pal_leg_fn <- leaflet::colorNumeric(rev(viridisLite::turbo(100, begin=0.1, end=0.9)), domain=r, reverse=FALSE)
      
      zoom_bbox <- if (!is.null(country_sel) && country_sel() != "all") {
        countries_sf |> dplyr::filter(country == country_sel()) |> sf::st_bbox()
      } else {
        sf::st_bbox(countries_sf)
      }
      
      leafletProxy(ns("map"), session) |>
        clearShapes() |> clearControls() |>
        addPolygons(
          data             = md,
          layerId          = ~ca_id,
          fillColor        = ~pal_fn(richness),
          fillOpacity      = ~ifelse(richness == 0, 0, 0.8),
          weight           = ~ifelse(richness == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight=3, color="#000", bringToFront=TRUE),
          label            = ~paste0(pa_name, ": ", richness, " spp")
        ) |>
        addLegend(position="bottomright", pal=pal_leg_fn, values=vals, title="Richness") |>
        fitBounds(zoom_bbox["xmin"], zoom_bbox["ymin"], zoom_bbox["xmax"], zoom_bbox["ymax"])
      
      
      # Re-apply WDPA overlay if toggle is on
      if (!is.null(show_wdpa) && isTRUE(show_wdpa())) {
        wdpa_overlay <- wdpa_sf
        sel <- if (!is.null(country_sel)) country_sel() else "all"
        add_wdpa_overlay(leafletProxy(ns("map"), session), sel)
        if (!is.null(sel) && sel != "all") {
          wdpa_overlay <- wdpa_overlay |> dplyr::filter(pais == sel)
        }
        leafletProxy(ns("map"), session) |>
          clearGroup("wdpa_overlay") |>
          addPolygons(
            data        = wdpa_overlay,
            group       = "wdpa_overlay",
            layerId     = paste0("wdpa_", wdpa_overlay$ca_id),
            fillColor   = "#444444",
            fillOpacity = 0.3,
            weight      = 0.5,
            color       = "#888888",
            label       = ~paste0(name, " (WDPA)")
          )
      }
    })
    
    # ── Re-apply overlay when data source changes ─────────────────────────────
    observeEvent(full_data(), {
      if (!is.null(show_wdpa) && isTRUE(show_wdpa())) {
        sel <- if (!is.null(country_sel)) country_sel() else "all"
        add_wdpa_overlay(leafletProxy(ns("map"), session), sel)
      }
    })
    
    observeEvent(country_sel(), {
      req(country_sel())
      zoom_bbox <- if (country_sel() == "all") {
        sf::st_bbox(countries_sf)
      } else {
        countries_sf |> dplyr::filter(country == country_sel()) |> sf::st_bbox()
      }
      leafletProxy(ns("map"), session) |>
        fitBounds(
          zoom_bbox[["xmin"]], zoom_bbox[["ymin"]],
          zoom_bbox[["xmax"]], zoom_bbox[["ymax"]]
        )
    })
    
    small_words <- c("de","del","la","las","los","el","y","e","a",
                     "en","por","para","con","sin","al","un","una")

    title_case_es <- function(x) {
      words <- strsplit(x, " ")[[1]]
      words <- imap_chr(words, function(w, i) {
        if (i == 1 || !tolower(w) %in% small_words)
          paste0(toupper(substr(w,1,1)), tolower(substr(w,2,nchar(w))))
        else tolower(w)
      })
      paste(words, collapse = " ")
    }

    # ── One row per species ───────────────────────────────────────────────────
    spp_table <- reactive({
      req(data())
      data() |> distinct(sci_name, .keep_all = TRUE)
    })

    # ── Active metric label ───────────────────────────────────────────────────
    metric_label <- reactive({
      switch(input$metric,
             endemic    = "Endemic species",
             range_size = paste0("Range < ", format(input$range_threshold, big.mark = ","), " km²"),
             migratory  = paste(input$migration_types, collapse = " / ")
      )
    })

    output$bar_title_txt <- renderUI({
      tags$span(paste("Top areas —", metric_label()))
    })

    # ── Per-polygon richness for all three metrics ────────────────────────────
    poly_df <- reactive({
      req(data(), layer_sel(), input$metric)
      
      data() |>
        group_by(poly_id) |>
        summarise(
          endemic    = n_distinct(sci_name[!is.na(endemic) & endemic]),
          range_size = n_distinct(sci_name[!is.na(range_area_km2) & range_area_km2 < input$range_threshold]),
          migratory  = n_distinct(sci_name[migration %in% req(input$migration_types)]),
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
      if (!is.null(sel) && sel != "all" && "pais" %in% names(lyr_sf)) {
        lyr_sf <- lyr_sf |> dplyr::filter(pais == sel)
      }
      
      lyr_sf |>
        dplyr::left_join(
          poly_df(),
          by           = setNames("poly_id", name_col),
          relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          pa_name    = .data[[name_col]],
          endemic    = replace_na(endemic,    0),
          range_size = replace_na(range_size, 0),
          migratory  = replace_na(migratory,  0)
        )
    })

    # ── Active metric column from map_data ────────────────────────────────────
    active_vals <- reactive({
      md <- map_data()
      md[[input$metric]]
    })

    # ── Map ───────────────────────────────────────────────────────────────────
    output$map <- renderLeaflet({
      md       <- map_data()
      vals     <- md[["endemic"]]
      pos_vals <- vals[vals > 0]
      
      bbox <- sf::st_bbox(countries_sf)
      
      # ── Guard: no positive values → render empty map ─────────────────────────
      if (length(pos_vals) == 0) {
        return(
          leaflet() |>
            addProviderTiles("CartoDB.DarkMatter") |>
            fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]]) |>
            addControl("<b style='color:white'>No endemic species found</b>",
                       position = "topright")
        )
      }
      
      r <- range(pos_vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)
      
      pal_fn  <- leaflet::colorNumeric(viridisLite::viridis(100, option = "D"), domain = r)
      pal_leg <- leaflet::colorNumeric(rev(viridisLite::viridis(100, option = "D")),
                                       domain = r, reverse = FALSE)
      
      leaflet(md) |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]]) |>
        addPolygons(
          layerId          = ~ca_id,
          fillColor        = pal_fn(vals),
          fillOpacity      = ifelse(vals == 0, 0, 0.8),
          weight           = ifelse(vals == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#27ae60",
                                              bringToFront = TRUE),
          label            = paste0(md$pa_name, ": ", vals, " endemic species")
        ) |>
        addLegend(
          position  = "bottomright",
          pal       = pal_leg,
          values    = pos_vals,
          title     = "Endemic species",
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
    })
    
    # Then observe handles metric switching
    observe({
      req(input$metric, map_data())
      md       <- map_data()
      metric   <- input$metric
      vals     <- md[[metric]]
      pos_vals <- vals[vals > 0]
      
      leafletProxy(ns("map"), session) |>
        clearShapes() |> clearControls()
      
      if (length(pos_vals) == 0) return() 
      
      r <- range(pos_vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)
      
      pal_fn  <- leaflet::colorNumeric(
        viridisLite::viridis(100, option = "D"), domain = r)
      pal_leg <- leaflet::colorNumeric(
        rev(viridisLite::viridis(100, option = "D")), domain = r, reverse = FALSE)
      
      leafletProxy(ns("map"), session) |>
        addPolygons(
          data             = md,
          layerId          = ~ca_id,
          fillColor        = pal_fn(vals),
          fillOpacity      = ifelse(vals == 0, 0, 0.8),
          weight           = ifelse(vals == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight=3, color="#27ae60",
                                              bringToFront=TRUE),
          label            = paste0(md$pa_name, ": ", vals, " ", metric_label())
        ) |>
        addLegend(
          position  = "bottomright",
          pal       = pal_leg,
          values    = pos_vals,
          title     = metric_label(),
          labFormat = labelFormat(transform = function(x) sort(x, decreasing=TRUE))
        )
    })


    # ── Visible polygons ──────────────────────────────────────────────────────
    visible_polys <- reactive({
      bounds <- input$map_bounds
      md     <- map_data()
      cents  <- suppressWarnings(sf::st_centroid(md))
      coords <- sf::st_coordinates(cents)
      df <- md |> sf::st_drop_geometry() |>
        mutate(lng = coords[,1], lat = coords[,2])
      if (!is.null(bounds)) {
        df <- df |> filter(lng >= bounds$west, lng <= bounds$east,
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
        mutate(initials = sapply(pa_name, function(x) {
          words <- strsplit(trimws(x), "\\s+")[[1]]
          words <- words[!tolower(words) %in% small_words]
          paste0(toupper(substr(words,1,1)), collapse="")
        }))

      if (nrow(df) == 0) return(echarts4r::e_charts())

      # Global range for color consistency with map
      global_vals <- map_data()[[metric]]
      r <- range(global_vals[global_vals > 0], na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)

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
          nameTextStyle = list(color="#a0b4c8", fontSize=10),
          axisLabel     = list(show=TRUE, color="#a0b4c8", fontSize=9),
          splitLine     = list(show=FALSE),
          axisLine      = list(show=FALSE)
        ) |>
        e_y_axis(
          axisLabel = list(show=FALSE),
          splitLine = list(show=FALSE),
          axisLine  = list(show=FALSE)
        ) |>
        e_grid(left="18%", right="20%", top="2%", bottom="15%") |>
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
      
      # FIX: st_point_on_surface always returns a point inside the polygon
      centroid <- suppressWarnings(sf::st_point_on_surface(selected))
      cx <- sf::st_coordinates(centroid)[1, 1]
      cy <- sf::st_coordinates(centroid)[1, 2]
      
      if (is.na(cx) || is.na(cy) || !is.finite(cx) || !is.finite(cy)) return()
      
      metric <- input$metric
      val    <- selected[[metric]]
      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data=selected, group="highlight", fill=FALSE,
                    color="#27ae60", weight=3, opacity=1, layerId="highlight") |>
        addPopups(lng=cx, lat=cy,
                  popup = paste0(
                    "<b>", selected$pa_name, "</b><br>",
                    metric_label(), ": <b>", val, "</b><br>",
                    "Endemic: <b>",    selected$endemic,    "</b><br>",
                    "Range size: <b>", selected$range_size, "</b><br>",
                    "Migratory: <b>",  selected$migratory,  "</b>"
                  )
                  )
    }, ignoreNULL = FALSE)
  })
}
