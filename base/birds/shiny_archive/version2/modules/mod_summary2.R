# modules/mod_summary.R
# data() arrives pre-filtered from app.R — no local filter_ranges() calls

mod_summary_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    box(width = 3, valueBoxOutput(ns("vbox_spp"),    width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_family"), width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_order"),  width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_poly"),   width = 12)),
    box(width = 6, title = "Species per Order",
        plotlyOutput(ns("order_plot"), height = 400)),
    box(width = 6, title = "Population Trend",
        plotlyOutput(ns("trend_plot"), height = 400)),
    box(width = 12, title = "Top 15 Bird Families",
        plotlyOutput(ns("family_plot"), height = 400))
  )
}

mod_summary_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # One row per species
    spp_table <- reactive({
      req(data())
      data() |> distinct(sci_name, .keep_all = TRUE)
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
      valueBox(n_distinct(data()$poly_id),
               "Polygons", icon = icon("map"), color = "green")
    })

    # ── Summaries ─────────────────────────────────────────────────────────────
    family_summary <- reactive({
      spp_table() |> count(family, sort = TRUE, name = "species") |>
        slice_max(species, n = 15, with_ties = FALSE)
    })
    trend_summary <- reactive({
      spp_table() |> count(population_trend, name = "species") |>
        mutate(population_trend = if_else(
          is.na(population_trend) | population_trend == "", "Unknown", population_trend))
    })
   
    order_summary <- reactive({
      spp_table() |> count(order, sort = TRUE, name = "species") |>
        filter(!is.na(order), order != "") |>
        slice_max(species, n = 15, with_ties = FALSE)
    })

    # ── Plots ─────────────────────────────────────────────────────────────────
    output$family_plot <- renderPlotly({
      req(family_summary())
      plot_ly(family_summary(), x = ~species, y = ~reorder(family, species),
              type = "bar", orientation = "h", marker = list(color = "#2C3E50"),
              hovertemplate = "%{y}<br>Species: %{x}<extra></extra>") |>
        layout(xaxis = list(title = "Number of species"),
               yaxis = list(title = ""), margin = list(l = 160))
    })
    output$trend_plot <- renderPlotly({
      req(trend_summary())
      
      df <- trend_summary() |>
        mutate(population_trend = if_else(
          is.na(population_trend) | population_trend == "", "Unknown", population_trend
        ))
      
      # Candid color palette per trend
      trend_colors <- c(
        "Increasing"  = "#2ecc71",
        "Stable"      = "#3498db",
        "Decreasing"  = "#e74c3c",
        "Unknown"     = "#95a5a6",
        "Fluctuating" = "#f39c12"
      )
      colors <- sapply(df$population_trend, function(t) {
        if (t %in% names(trend_colors)) trend_colors[[t]] else "#bdc3c7"
      })
      
      plot_ly(
        df,
        labels       = ~population_trend,
        values       = ~species,
        type         = "pie",
        hole         = 0.65,
        marker       = list(
          colors     = colors,
          line       = list(color = "#0d1b2a", width = 3)
        ),
        textinfo     = "none",
        hovertemplate = "<b>%{label}</b><br>Species: %{value}<br>%{percent}<extra></extra>",
        direction    = "clockwise",
        sort         = FALSE
      ) |>
        layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor  = "rgba(0,0,0,0)",
          showlegend    = TRUE,
          legend = list(
            orientation = "v",
            x           = 0.75,
            y           = 0.5,
            font        = list(color = "#e0e0e0", size = 11, family = "Segoe UI"),
            bgcolor     = "rgba(0,0,0,0)"
          ),
          margin = list(l = 10, r = 10, t = 40, b = 10),
          annotations = list(list(
            text      = paste0(
              "<b>", sum(df$species), "</b><br><span style='font-size:11px'>Species</span>"
            ),
            x         = 0.5, y = 0.5,
            xref      = "paper", yref = "paper",
            showarrow = FALSE,
            font      = list(size = 18, color = "#e0e0e0", family = "Segoe UI")
          ))
        ) |>
        config(displayModeBar = FALSE)
    })

    output$order_plot <- renderPlotly({
      req(order_summary())
      plot_ly(order_summary(), x = ~species, y = ~reorder(order, species),
              type = "bar", orientation = "h", marker = list(color = "#8E44AD"),
              hovertemplate = "%{y}<br>Species: %{x}<extra></extra>") |>
        layout(xaxis = list(title = "Number of species"),
               yaxis = list(title = ""), margin = list(l = 160))
    })
  })
}
