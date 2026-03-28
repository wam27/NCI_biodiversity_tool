# modules/mod_richness_map.R
# data()      : pre-filtered from app.R
# layer_sel() : reactive passed from app.R — reactive(input$layer_sel)

mod_richness_map_ui <- function(id) {
  ns <- NS(id)
  
  tags$div(
    style = "position: relative; width: 100%; height: calc(100vh - 92px);",
    
    # Full bleed map
    leafletOutput(ns("map"), width = "100%", height = "100%"),
    
    # Bar chart overlay — bottom left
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


mod_richness_map_server <-  function(id, data, layer_sel, country_sel = NULL, show_wdpa = NULL, full_data = NULL){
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
    
    small_words <- c("de", "del", "la", "las", "los", "el", "y", "e", "a",
                     "en", "por", "para", "con", "sin", "al", "un", "una")
    
    title_case_es <- function(x) {
      words <- strsplit(x, " ")[[1]]
      words <- imap_chr(words, function(w, i) {
        if (i == 1 || !tolower(w) %in% small_words) {
          paste0(toupper(substr(w, 1, 1)), tolower(substr(w, 2, nchar(w))))
        } else {
          tolower(w)
        }
      })
      paste(words, collapse = " ")
    }
    

    # ── Richness per polygon ──────────────────────────────────────────────────
    richness_df <- reactive({
      req(data(), layer_sel())
      cfg      <- get_layer_cfg(layer_sel())
      name_col <- cfg$name_col
      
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
      
      sel <- if (!is.null(country_sel)) country_sel() else "all"
      if (!is.null(sel) && sel != "all" && "pais" %in% names(lyr_sf)) {
        lyr_sf <- lyr_sf |> dplyr::filter(pais == sel)
      }
      
      lyr_sf |>
        dplyr::left_join(
          richness_df(),
          by           = setNames("poly_id", name_col),
          relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          pa_name        = .data[[name_col]],
          richness       = replace_na(richness,       0),
          endemic_spp    = replace_na(endemic_spp,    0),
          rr_spp         = replace_na(rr_spp,         0),
          threatened_spp = replace_na(threatened_spp, 0)
        )
    })
    
    
    # ── Map title ─────────────────────────────────────────────────────────────
    output$map_title <- renderUI({
      paste0("Species Richness — ", LAYER_LABELS[layer_sel()])
    })


    # ── Palettes ──────────────────────────────────────────────────────────────
    # Replace rng, pal, pal_legend with this single function
    bar_color <- function(richness_val, all_richness) {
      r <- range(all_richness[all_richness > 0], na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)
      pos <- (richness_val - r[1]) / (r[2] - r[1])
      pos <- pmax(0, pmin(1, pos))
      viridisLite::turbo(1000, begin = 0.1, end = 0.9)[round(pos * 999) + 1]
    }
    # ── Map ───────────────────────────────────────────────────────────────────
    output$map <- renderLeaflet({
      md    <- map_data()
      all_r <- md$richness
      vals  <- all_r[all_r > 0]
      
      bbox <- sf::st_bbox(countries_sf)
      
      if (length(vals) == 0) {
        return(
          leaflet() |>
            addProviderTiles("CartoDB.DarkMatter") |>
            addControl("<b style='color:white'>No species found for this filter</b>",
                       position = "topright")
        )
      }
      
      r <- range(vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)
      
      pal_fn     <- leaflet::colorNumeric(viridisLite::turbo(100, begin = 0.1, end = 0.9), domain = r, 
                                          na.color = "transparent")
      pal_leg_fn <- leaflet::colorNumeric(rev(viridisLite::turbo(100, begin = 0.1, end = 0.9)),
                                          domain = r, reverse = FALSE)
      
      # Initial view centered on all 5 countries
      leaflet(md) |>
        addProviderTiles("CartoDB.DarkMatter") |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]]) |>
        addPolygons(
          layerId          = ~ca_id,
          fillColor        = ~pal_fn(richness),
          fillOpacity      = ~ifelse(richness == 0, 0, 0.8),
          weight           = ~ifelse(richness == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#000", bringToFront = TRUE),
          label            = ~paste0(pa_name, ": ", richness, " spp")
        ) |>
        addLegend(position  = "bottomright",pal = pal_leg_fn, values = vals, title = "Richness")
    })
    

    # ── Visible polygons ──────────────────────────────────────────────────────
    visible_polys <- reactive({
      bounds <- input$map_bounds
      md     <- map_data()
      
      cents  <- sf::st_centroid(md)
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
        mutate(initials = sapply(pa_name, function(x) {
          words <- strsplit(trimws(x), "\\s+")[[1]]
          words <- words[!tolower(words) %in% small_words]
          paste0(toupper(substr(words, 1, 1)), collapse = "")
        }))
      
      if (nrow(df) == 0) return(echarts4r::e_charts())
      
      # Global range for color consistency with map
      all_r <- map_data()$richness
      r     <- range(all_r[all_r > 0], na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)
      
      pos      <- pmax(0, pmin(1, (df$richness - r[1]) / (r[2] - r[1])))
      pal_fn   <- colorRampPalette(viridisLite::turbo(9, begin=0.1, end=0.9))(1000)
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
        addPolygons(data=selected, group="highlight", fill=FALSE,
                    color="#4fc3f7", weight=3, opacity=1, layerId="highlight") |>
        addPopups(lng=cx, lat=cy,
                  popup=paste0("<b>", selected$pa_name, "</b><br>",
                               "Richness: <b>",         selected$richness,       "</b><br>",
                               "Endemics: <b>",         selected$endemic_spp,    "</b><br>",
                               "Range-restricted: <b>", selected$rr_spp,         "</b><br>",
                               "Threatened: <b>",       selected$threatened_spp, "</b>"))
    }, ignoreNULL = FALSE)
  })
}
