mod_richness_map_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      width = 12,
      leafletOutput(ns("map"), height = 500)
    ),
    box(
      width = 12,
      title = "Protected Areas by Bird Richness",
      plotlyOutput(ns("richness_bar"), height = 300)
    )
  )
}

mod_richness_map_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # ---- compute richness per protected area ----
    
    richness_pa <- reactive({
      
      req(data())
      
      data() %>%
        distinct(ca_id, sci_name) %>%
        count(ca_id, name = "richness") %>%
        left_join(
          pa_sf %>% 
            st_drop_geometry() %>% 
            select(ca_id, nombre_1) %>%
            rename(pa_name = nombre_1),
          by = "ca_id"
        )
      
    })
    
    
    # ---- join richness with spatial polygons ----
    
    pa_map_data <- reactive({
      
      req(data())
      
      selected_countries <- unique(data()$pais)
      
      df <- pa_sf %>%
        dplyr::filter(pais %in% selected_countries) %>%
        left_join(richness_pa(), by = "ca_id") %>%
        mutate(richness = replace_na(richness, 0))
      
      df
    })
    
    
    # ---- render map ----
    
    pal <- reactive({
      vals <- pa_map_data()$richness
      rng  <- range(vals, na.rm = TRUE)
      
      leaflet::colorNumeric(
        palette = viridisLite::turbo(100), 
        domain = rng
      )
    })
    
    pal_legend <- reactive({
      vals <- pa_map_data()$richness
      rng  <- range(vals, na.rm = TRUE)
      
      leaflet::colorNumeric(
        palette = rev(viridisLite::turbo(100)),
        domain = rng,
        reverse = FALSE
      )
    })
    
    output$map <- renderLeaflet({
      pal_fun        <- pal()
      pal_legend_fun <- pal_legend()
      
      leaflet(pa_map_data()) %>%
        addProviderTiles("CartoDB.Positron") %>%
        
        addPolygons(
          layerId = ~ca_id,
          fillColor = ~pal_fun(richness),
          fillOpacity = 0.8,
          weight = 0.4,
          color = "#444",
          
          highlightOptions = highlightOptions(
            weight = 3,
            color = "#000",
            bringToFront = TRUE
          ),
          
          label = ~paste0( pa_name,": ",
                           richness
          )
        ) %>%
        
        addLegend(
          pal = pal_legend_fun,
          values = ~richness,
          title = "Species richness",
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
    })
    
    observe({
      
      req(pa_map_data())
      
      bbox <- sf::st_bbox(pa_map_data())
      
      leafletProxy(ns("map")) %>%
        fitBounds(
          lng1 = bbox["xmin"],
          lat1 = bbox["ymin"],
          lng2 = bbox["xmax"],
          lat2 = bbox["ymax"]
        )
      
    })
    
    # ---- filter PAs visible in current map bounds ----
    
    visible_pa <- reactive({
      bounds <- input$map_bounds
      
      if (is.null(bounds)) {
        # no bounds yet: show all
        return(richness_pa())
      }
      
      # filter polygons whose centroid falls within map bounds
      centroids <- pa_map_data() %>%
        sf::st_centroid() %>%
        mutate(
          lng = sf::st_coordinates(.)[, 1],
          lat = sf::st_coordinates(.)[, 2]
        ) %>%
        sf::st_drop_geometry()
      
      centroids %>%
        filter(
          lng >= bounds$west,
          lng <= bounds$east,
          lat >= bounds$south,
          lat <= bounds$north
        ) %>%
        select(ca_id, pa_name, richness)
    })
    
    output$richness_bar <- renderPlotly({
      
      df <- visible_pa()
      full_range <- range(pa_map_data()$richness, na.rm = TRUE)
      
      p <- ggplot(
        df,
        aes(
          x     = reorder(pa_name, richness),
          y     = richness,
          fill  = richness,
          key   = ca_id
        )
      ) +
        
        geom_col() +
        
        scale_fill_gradientn(
          colours = viridisLite::turbo(100),
          limits  = full_range
        ) +
        
        labs(
          y = "Species richness",
          x = NULL
        ) +
        
        theme_minimal() +
        
        theme(
          legend.position  = "none",
          axis.text.x      = element_blank(),
          panel.grid       = element_blank()
        )
      
      p_plotly <- ggplotly(
        p,
        source  = "pa_bar",
        tooltip = "none"
      )
      
      event_register(p_plotly, "plotly_hover")
      
    })
    
    observeEvent(event_data("plotly_hover", source = "pa_bar"), {
      
      d <- event_data("plotly_hover", source = "pa_bar")
      
      if (is.null(d) || nrow(d) == 0) return()
      
      selected <- pa_map_data() %>%
        dplyr::filter(ca_id == d$key)
      
      if (nrow(selected) == 0) return()
      
      centroid <- sf::st_centroid(selected)
      bbox <- sf::st_bbox(selected)        # <-- get bounding box
      
      leafletProxy(ns("map"), session) %>%
        
        clearPopups() %>%
        
        fitBounds(                          # <-- zoom to polygon
          lng1 = bbox[["xmin"]],
          lat1 = bbox[["ymin"]],
          lng2 = bbox[["xmax"]],
          lat2 = bbox[["ymax"]]
        ) %>%
        
        addPolygons(
          data = selected,
          fill = FALSE,
          color = "black",
          weight = 4,
          layerId = "highlight"
        ) %>%
        
        addPopups(
          lng = sf::st_coordinates(centroid)[1],
          lat = sf::st_coordinates(centroid)[2],
          popup = paste0(
            "<b>", selected$pa_name, "</b><br>",
            "Species richness: ", selected$richness
          )
        )
      
    })
    
  })
}