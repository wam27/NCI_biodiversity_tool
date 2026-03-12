# modules/mod_iucn.R

mod_iucn_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    
    # ── Donut ─────────────────────────────────────────────────────────────────
    box(
      width = 6,
      title = "Species by IUCN Category",
      plotlyOutput(ns("donut"), height = 400)
    ),
    
    # ── Top polygons ──────────────────────────────────────────────────────────
    box(
      width = 6,
      title = "Top Polygons by Threatened Species",
      plotlyOutput(ns("top_pa"), height = 400)      # plotly instead of ggplot
    ),
    
    # ── Threatened breakdown by family ────────────────────────────────────────
    box(
      width = 6,
      title = "Threatened Species by Family (Top 15)",
      plotlyOutput(ns("threat_family"), height = 380)
    ),
    
    # ── Trend × IUCN heatmap ──────────────────────────────────────────────────
    box(
      width = 6,
      title = "Population Trend × IUCN Category",
      plotlyOutput(ns("trend_iucn"), height = 380)
    )
  )
}


mod_iucn_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    
    # ── Filtered to active layer ──────────────────────────────────────────────
    layer_data <- reactive({
      req(data(), input$layer_sel, input$range_filter)
      
      filter_ranges(
        df           = data(),
        layer_id     = input$layer_sel,
        range_filter = input$range_filter,
        endemic_only = isTRUE(input$endemic_only),
        seasonal_filter = if_else(isTRUE(input$native_only), "native", "all") 
      )
    })
    
    # ── Species-level (deduplicated) ──────────────────────────────────────────
    spp_level <- reactive({
      req(layer_data())
      layer_data() |> distinct(sci_name, .keep_all = TRUE)
    })
    
    # ── IUCN category counts ──────────────────────────────────────────────────
    iucn_summary <- reactive({
      spp_level() |>
        count(iucn, name = "species") |>
        mutate(iucn = if_else(is.na(iucn) | iucn == "", "Unknown", iucn))
    })
    
    # ── Threatened species per polygon ───────────────────────────────────────
    threatened_pa <- reactive({
      cfg      <- LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == input$layer_sel][[1]]
      name_col <- cfg$name_col
      
      layer_data() |>
        filter(!iucn %in% c("LC", "DD", "NT", "NE", "")) |>
        group_by(poly_id, .data[[name_col]]) |>
        summarise(threatened_species = n_distinct(sci_name), .groups = "drop") |>
        rename(poly_name = all_of(name_col)) |>
        slice_max(threatened_species, n = 15)
    })
    
    # ── Threatened by family ──────────────────────────────────────────────────
    threat_family <- reactive({
      spp_level() |>
        filter(!iucn %in% c("LC", "DD", "NT", "NE", "")) |>
        count(family, iucn, name = "species") |>
        group_by(family) |>
        mutate(total = sum(species)) |>
        ungroup() |>
        slice_max(total, n = 15, with_ties = FALSE)
    })
    
    # ── Trend × IUCN heatmap data ─────────────────────────────────────────────
    trend_iucn <- reactive({
      spp_level() |>
        mutate(iucn = if_else(is.na(iucn) | iucn == "", "Unknown", iucn)) |>
        count(population_trend, iucn, name = "species")
    })
    
    # ── Donut chart ───────────────────────────────────────────────────────────
    output$donut <- renderPlotly({
      req(iucn_summary())
      
      # IUCN standard colours
      iucn_colors <- c(
        EX = "#000000", EW = "#542344", CR = "#CC0000",
        EN = "#CC6600", VU = "#CCCC00", NT = "#006666",
        LC = "#006600", DD = "#808080", Unknown = "#BBBBBB"
      )
      
      df  <- iucn_summary()
      clr <- iucn_colors[df$iucn]
      clr[is.na(clr)] <- "#BBBBBB"
      
      plot_ly(df,
              labels        = ~iucn,
              values        = ~species,
              type          = "pie",
              hole          = 0.55,
              marker        = list(colors = clr),
              textinfo      = "label+percent",
              hovertemplate = "%{label}<br>Species: %{value}<extra></extra>")
    })
    
    # ── Top polygons bar (plotly, interactive) ────────────────────────────────
    output$top_pa <- renderPlotly({
      req(threatened_pa())
      
      df <- threatened_pa()
      
      plot_ly(df,
              x           = ~threatened_species,
              y           = ~reorder(poly_name, threatened_species),
              type        = "bar",
              orientation = "h",
              marker      = list(color = "#C0392B"),
              hovertemplate = "%{y}<br>Threatened spp: %{x}<extra></extra>") |>
        layout(
          xaxis  = list(title = "Threatened species"),
          yaxis  = list(title = ""),
          margin = list(l = 200)
        )
    })
    
    # ── Threatened by family stacked bar ─────────────────────────────────────
    output$threat_family <- renderPlotly({
      req(threat_family())
      
      iucn_colors <- c(CR = "#CC0000", EN = "#CC6600", VU = "#CCCC00",
                       NT = "#006666", Other = "#BBBBBB")
      
      df <- threat_family() |>
        mutate(iucn_grp = if_else(iucn %in% names(iucn_colors), iucn, "Other"))
      
      plot_ly(df,
              x           = ~species,
              y           = ~reorder(family, total),
              color       = ~iucn_grp,
              colors      = iucn_colors,
              type        = "bar",
              orientation = "h") |>
        layout(
          barmode = "stack",
          xaxis   = list(title = "Threatened species"),
          yaxis   = list(title = ""),
          margin  = list(l = 150)
        )
    })
    
    # ── Trend × IUCN heatmap ─────────────────────────────────────────────────
    output$trend_iucn <- renderPlotly({
      req(trend_iucn())
      
      df <- trend_iucn() |>
        pivot_wider(names_from = iucn, values_from = species, values_fill = 0)
      
      mat     <- as.matrix(df[, -1])
      rownames(mat) <- df$population_trend
      
      plot_ly(
        x          = colnames(mat),
        y          = rownames(mat),
        z          = mat,
        type       = "heatmap",
        colorscale = "YlOrRd",
        hovertemplate = "Trend: %{y}<br>IUCN: %{x}<br>Species: %{z}<extra></extra>"
      ) |>
        layout(
          xaxis  = list(title = "IUCN Category"),
          yaxis  = list(title = "Population Trend"),
          margin = list(l = 150)
        )
    })
    
  })
}