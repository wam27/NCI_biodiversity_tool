# modules/mod_richness_map.R

mod_richness_map_ui <- function(id) {
  ns <- NS(id)

  fluidRow(

    # ── Map ──────────────────────────────────────────────────────────────────
    box(
      width = 8,
      title = uiOutput(ns("map_title")),
      leafletOutput(ns("map"), height = 520)
    ),

    # ── Stats sidebar ────────────────────────────────────────────────────────
    box(
      width = 4,
      title = "Summary Statistics",

      valueBoxOutput(ns("vbox_total"),   width = 12),
      valueBoxOutput(ns("vbox_endemic"), width = 12),
      valueBoxOutput(ns("vbox_rr"),      width = 12),
      valueBoxOutput(ns("vbox_threat"),  width = 12)
    ),

    # ── Bar chart ────────────────────────────────────────────────────────────
    box(
      width = 12,
      title = "Richness per Polygon (visible map extent)",
      plotlyOutput(ns("richness_bar"), height = 320)
    )
  )
}


mod_richness_map_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    # ── Filtered long table ──────────────────────────────────────────────────
    filtered <- reactive({
      req(data(), input$layer_sel, input$range_filter)

      filter_ranges(
        df           = data(),
        layer_id     = input$layer_sel,
        range_filter = input$range_filter,
        endemic_only = isTRUE(input$endemic_only),
        seasonal_filter = if_else(isTRUE(input$native_only), "native", "all")  
      )
    })

    # ── Richness per polygon ─────────────────────────────────────────────────
    richness_df <- reactive({
      req(filtered())

      cfg      <- LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == input$layer_sel][[1]]
      poly_col <- cfg$poly_col
      name_col <- cfg$name_col

      filtered() |>
        group_by(poly_id, across(any_of(c(poly_col, name_col, "pais")))) |>
        summarise(
          richness        = n_distinct(sci_name),
          endemic_spp     = n_distinct(sci_name[endemic == TRUE]),
          rr_spp          = n_distinct(sci_name[range_area_km2 < 50000]),
          threatened_spp  = n_distinct(sci_name[!iucn %in% c("LC","DD","NT","NE","")]),
          .groups = "drop"
        ) |>
        rename(pa_name = all_of(name_col))
    })

    # ── Spatial join for map ─────────────────────────────────────────────────
    map_data <- reactive({
      req(richness_df(), input$layer_sel)
      
      cfg      <- get_layer_cfg(input$layer_sel)
      lyr_sf   <- get_layer_sf(input$layer_sel)
      name_col <- cfg$name_col
      
      lyr_sf |>
        left_join(richness_df(), by = setNames("pa_name", name_col)) |>
        mutate(
          richness       = replace_na(richness, 0),
          endemic_spp    = replace_na(endemic_spp, 0),
          rr_spp         = replace_na(rr_spp, 0),
          threatened_spp = replace_na(threatened_spp, 0)
        )
    })

    # ── Map title ────────────────────────────────────────────────────────────
    output$map_title <- renderUI({
      lbl   <- LAYER_LABELS[input$layer_sel]
      rlbl  <- RANGE_LABELS[input$range_filter]
      end_s <- if (isTRUE(input$endemic_only)) " | Endemics only" else ""
      paste0("Species Richness — ", lbl, " | ", rlbl, end_s)
    })

    # ── Value boxes ──────────────────────────────────────────────────────────
    output$vbox_total <- renderValueBox({
      n <- n_distinct(filtered()$sci_name)
      valueBox(n, "Total species", icon = icon("dove"), color = "blue")
    })

    output$vbox_endemic <- renderValueBox({
      n <- n_distinct(filtered()$sci_name[filtered()$endemic == TRUE])
      valueBox(n, "Endemic species", icon = icon("map-pin"), color = "green")
    })

    output$vbox_rr <- renderValueBox({
      n <- n_distinct(filtered()$sci_name[filtered()$range_area_km2 < 50000])
      valueBox(n, "Range-restricted (< 50k km²)", icon = icon("compress-arrows-alt"), color = "orange")
    })

    output$vbox_threat <- renderValueBox({
      n <- n_distinct(filtered()$sci_name[!filtered()$iucn %in% c("LC","DD","NT","NE","")])
      valueBox(n, "Threatened species", icon = icon("exclamation-triangle"), color = "red")
    })

    # ── Colour palette ───────────────────────────────────────────────────────
    pal <- reactive({
      vals <- map_data()$richness
      leaflet::colorNumeric(palette = viridisLite::turbo(100), domain = range(vals, na.rm = TRUE))
    })

    pal_legend <- reactive({
      vals <- map_data()$richness
      leaflet::colorNumeric(palette = rev(viridisLite::turbo(100)),
                            domain  = range(vals, na.rm = TRUE), reverse = FALSE)
    })

    # ── Render map ───────────────────────────────────────────────────────────
    output$map <- renderLeaflet({
      pal_fun        <- pal()
      pal_legend_fun <- pal_legend()
      md             <- map_data()

      leaflet(md) |>
        addProviderTiles("CartoDB.Positron") |>
        addPolygons(
          layerId      = ~ca_id,
          fillColor    = ~pal_fun(richness),
          fillOpacity  = 0.8,
          weight       = 0.4,
          color        = "#444",
          highlightOptions = highlightOptions(weight = 3, color = "#000", bringToFront = TRUE),
          label = ~paste0(nombre_1, ": ", richness, " spp")
        ) |>
        addLegend(
          pal      = pal_legend_fun,
          values   = ~richness,
          title    = "Richness",
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
    })

    # ── Fit bounds on data change ─────────────────────────────────────────────
    observe({
      req(map_data())
      bbox <- sf::st_bbox(map_data())
      leafletProxy(ns("map")) |>
        fitBounds(bbox["xmin"], bbox["ymin"], bbox["xmax"], bbox["ymax"])
    })

    # ── Visible polygons (within map bounds) ─────────────────────────────────
    visible_polys <- reactive({
      bounds <- input$map_bounds
      df     <- richness_df()

      if (is.null(bounds)) return(df)

      centroids <- map_data() |>
        sf::st_centroid() |>
        mutate(
          lng = sf::st_coordinates(.)[, 1],
          lat = sf::st_coordinates(.)[, 2]
        ) |>
        sf::st_drop_geometry() |>
        select(ca_id, lng, lat)

      map_data() |>
        sf::st_drop_geometry() |>
        left_join(centroids, by = "ca_id") |>
        filter(
          lng >= bounds$west,  lng <= bounds$east,
          lat >= bounds$south, lat <= bounds$north
        ) |>
        select(ca_id, pa_name = all_of(name_col), richness,
               endemic_spp, rr_spp, threatened_spp)
    })

    # ── Bar chart ─────────────────────────────────────────────────────────────
    output$richness_bar <- renderPlotly({
      df         <- visible_polys()
      full_range <- range(map_data()$richness, na.rm = TRUE)

      p <- ggplot(df, aes(x = reorder(pa_name, richness), y = richness,
                          fill = richness, key = ca_id)) +
        geom_col() +
        scale_fill_gradientn(colours = viridisLite::turbo(100), limits = full_range) +
        labs(y = "Species richness", x = NULL) +
        theme_minimal() +
        theme(legend.position = "none", axis.text.x = element_blank(),
              panel.grid = element_blank())

      ggplotly(p, source = "pa_bar", tooltip = "none") |>
        event_register("plotly_hover") |>
        layout(dragmode = "zoom")
    })

    # ── Hover → zoom & popup ──────────────────────────────────────────────────
    observeEvent(event_data("plotly_hover", source = "pa_bar"), {
      d <- event_data("plotly_hover", source = "pa_bar")
      if (is.null(d) || nrow(d) == 0) return()

      selected <- map_data() |> dplyr::filter(ca_id == d$key)
      if (nrow(selected) == 0) return()

      centroid <- sf::st_centroid(selected)
      bbox     <- sf::st_bbox(selected)

      leafletProxy(ns("map"), session) |>
        clearPopups() |>
        fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]]) |>
        addPolygons(data = selected, fill = FALSE, color = "black",
                    weight = 4, layerId = "highlight") |>
        addPopups(
          lng   = sf::st_coordinates(centroid)[1],
          lat   = sf::st_coordinates(centroid)[2],
          popup = paste0(
            "<b>", selected$nombre_1, "</b><br>",
            "Richness: <b>",       selected$richness,       "</b><br>",
            "Endemics: <b>",       selected$endemic_spp,    "</b><br>",
            "Range-restricted: <b>",selected$rr_spp,        "</b><br>",
            "Threatened: <b>",     selected$threatened_spp, "</b>"
          )
        )
    })

  })
}
