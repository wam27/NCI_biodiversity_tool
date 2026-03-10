# modules/mod_summary.R

mod_summary_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(

    
    # ── Value boxes ───────────────────────────────────────────────────────────
    box(width = 3, valueBoxOutput(ns("vbox_spp"),    width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_family"), width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_order"),  width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_poly"),   width = 12)),
    
    # ── Family bar ────────────────────────────────────────────────────────────
    box(
      width = 6,
      title = "Top 15 Bird Families",
      plotlyOutput(ns("family_plot"), height = 400)
    ),
    
    # ── Population trend treemap ──────────────────────────────────────────────
    box(
      width = 6,
      title = "Population Trend",
      plotlyOutput(ns("trend_plot"), height = 400)
    ),
    
    # ── IUCN × Family heatmap ─────────────────────────────────────────────────
    box(
      width = 6,
      title = "Top Families by IUCN Category",
      plotlyOutput(ns("family_iucn"), height = 380)
    ),
    
    # ── Order richness ────────────────────────────────────────────────────────
    box(
      width = 6,
      title = "Species per Order",
      plotlyOutput(ns("order_plot"), height = 380)
    )
  )
}


mod_summary_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    
    # ── Filtered to active layer, deduplicated to species level ───────────────
    spp_table <- reactive({
      req(data(), input$layer_sel, input$range_filter)
      
      filter_ranges(
        df           = data(),
        layer_id     = input$layer_sel,
        range_filter = input$range_filter,
        endemic_only = isTRUE(input$endemic_only),
        seasonal_filter = if_else(isTRUE(input$native_only), "native", "all")
      ) |>
        distinct(sci_name, .keep_all = TRUE)   # one row per species
    })
    
    # ── Value boxes ───────────────────────────────────────────────────────────
    output$vbox_spp <- renderValueBox({
      valueBox(n_distinct(spp_table()$sci_name),
               "Total species", icon = icon("dove"), color = "blue")
    })
    
    output$vbox_family <- renderValueBox({
      valueBox(n_distinct(spp_table()$family),
               "Families", icon = icon("layer-group"), color = "purple")
    })
    
    output$vbox_order <- renderValueBox({
      valueBox(n_distinct(spp_table()$order),
               "Orders", icon = icon("sitemap"), color = "teal")
    })
    
    output$vbox_poly <- renderValueBox({
      cfg <- get_layer_cfg(input$layer_sel)
      n   <- data() |>
        filter(layer == input$layer_sel) |>
        pull(poly_id) |>
        n_distinct()
      valueBox(n, paste("Polygons —", cfg$label),
               icon = icon("map"), color = "green")
    })
    
    # ── Family summary ────────────────────────────────────────────────────────
    family_summary <- reactive({
      spp_table() |>
        count(family, sort = TRUE, name = "species") |>
        slice_max(species, n = 15, with_ties = FALSE)
    })
    
    # ── Trend summary ─────────────────────────────────────────────────────────
    trend_summary <- reactive({
      spp_table() |>
        count(population_trend, name = "species") |>
        mutate(population_trend = if_else(
          is.na(population_trend) | population_trend == "",
          "Unknown", population_trend))
    })
    
    # ── Family × IUCN ─────────────────────────────────────────────────────────
    family_iucn <- reactive({
      spp_table() |>
        filter(!is.na(family), !is.na(iucn), iucn != "") |>
        count(family, iucn, name = "species") |>
        group_by(family) |>
        mutate(total = sum(species)) |>
        ungroup() |>
        slice_max(total, n = 12, with_ties = FALSE)
    })
    
    # ── Order summary ─────────────────────────────────────────────────────────
    order_summary <- reactive({
      spp_table() |>
        count(order, sort = TRUE, name = "species") |>
        filter(!is.na(order), order != "") |>
        slice_max(species, n = 15, with_ties = FALSE)
    })
    
    # ── Family bar ────────────────────────────────────────────────────────────
    output$family_plot <- renderPlotly({
      req(family_summary())
      
      plot_ly(family_summary(),
              x           = ~species,
              y           = ~reorder(family, species),
              type        = "bar",
              orientation = "h",
              marker      = list(color = "#2C3E50"),
              hovertemplate = "%{y}<br>Species: %{x}<extra></extra>") |>
        layout(
          xaxis  = list(title = "Number of species"),
          yaxis  = list(title = ""),
          margin = list(l = 160)
        )
    })
    
    # ── Trend treemap ─────────────────────────────────────────────────────────
    output$trend_plot <- renderPlotly({
      req(trend_summary())
      
      plot_ly(trend_summary(),
              type          = "treemap",
              labels        = ~population_trend,
              values        = ~species,
              parents       = "",
              textinfo      = "label+percent entry",
              hovertemplate = "%{label}<br>Species: %{value}<extra></extra>")
    })
    
    # ── Family × IUCN heatmap ─────────────────────────────────────────────────
    output$family_iucn <- renderPlotly({
      req(family_iucn())
      
      df  <- family_iucn() |>
        pivot_wider(names_from = iucn, values_from = species,
                    values_fill = 0, id_cols = family)
      mat <- as.matrix(df[, -1])
      rownames(mat) <- df$family
      
      plot_ly(x          = colnames(mat),
              y          = rownames(mat),
              z          = mat,
              type       = "heatmap",
              colorscale = "Blues",
              hovertemplate = "Family: %{y}<br>IUCN: %{x}<br>Species: %{z}<extra></extra>") |>
        layout(
          xaxis  = list(title = "IUCN Category"),
          yaxis  = list(title = ""),
          margin = list(l = 160)
        )
    })
    
    # ── Order bar ─────────────────────────────────────────────────────────────
    output$order_plot <- renderPlotly({
      req(order_summary())
      
      plot_ly(order_summary(),
              x           = ~species,
              y           = ~reorder(order, species),
              type        = "bar",
              orientation = "h",
              marker      = list(color = "#8E44AD"),
              hovertemplate = "%{y}<br>Species: %{x}<extra></extra>") |>
        layout(
          xaxis  = list(title = "Number of species"),
          yaxis  = list(title = ""),
          margin = list(l = 160)
        )
    })
    
  })
}