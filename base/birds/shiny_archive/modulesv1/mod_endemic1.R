# modules/mod_endemic.R

mod_endemic_ui <- function(id) {
  ns <- NS(id)

  fluidRow(

    # Value boxes
    box(width = 3, valueBoxOutput(ns("vbox_endemic"),    width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_rr"),         width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_small"),      width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_end_threat"), width = 12)),

    # Endemic breakdown chart
    box(
      width = 6,
      title = "Endemic Species Breakdown",
      plotlyOutput(ns("endemic_bar"), height = 380)
    ),

    # Range size distribution
    box(
      width = 6,
      title = "Range Size Distribution",
      plotlyOutput(ns("range_hist"), height = 380)
    ),

    # Endemics per polygon
    box(
      width = 12,
      title = "Endemic Species per Polygon",
      plotlyOutput(ns("endemic_poly_bar"), height = 350)
    )
  )
}


mod_endemic_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # ── Species-level table (one row per unique species) ─────────────────────
    spp_table <- reactive({
      req(data(), input$layer_sel)

      data() |>
        filter(layer == input$layer_sel) |>
        distinct(sci_name, .keep_all = TRUE)
    })

    # ── Filtered by range size ────────────────────────────────────────────────
    spp_filtered <- reactive({
      req(spp_table(), input$range_filter)

      df <- spp_table()
      if (input$range_filter != "all") {
        thresh <- RANGE_THRESHOLDS[[input$range_filter]]
        df     <- df |> filter(range_area_km2 < thresh)
      }
      df
    })

    # ── Value boxes ───────────────────────────────────────────────────────────
    output$vbox_endemic <- renderValueBox({
      n <- sum(spp_filtered()$endemic == TRUE, na.rm = TRUE)
      valueBox(n, "Endemic species", icon = icon("map-pin"), color = "green")
    })

    output$vbox_rr <- renderValueBox({
      n <- sum(spp_filtered()$range_area_km2 < 50000, na.rm = TRUE)
      valueBox(n, "Range-restricted (< 50k km²)", icon = icon("compress-arrows-alt"), color = "orange")
    })

    output$vbox_small <- renderValueBox({
      n <- sum(spp_filtered()$range_area_km2 < 100000, na.rm = TRUE)
      valueBox(n, "Small range (< 100k km²)", icon = icon("search-minus"), color = "yellow")
    })

    output$vbox_end_threat <- renderValueBox({
      df <- spp_filtered()
      n  <- sum(df$endemic == TRUE &
                  !df$iucn %in% c("LC","DD","NT","NE",""), na.rm = TRUE)
      valueBox(n, "Threatened endemics", icon = icon("exclamation-triangle"), color = "red")
    })

    # ── Endemic breakdown bar ─────────────────────────────────────────────────
    output$endemic_bar <- renderPlotly({
      req(input$group_by)

      df <- spp_filtered() |>
        filter(endemic == TRUE) |>
        count(.data[[input$group_by]], name = "species", sort = TRUE) |>
        slice_max(species, n = 15)

      plot_ly(df,
              x           = ~species,
              y           = ~reorder(.data[[input$group_by]], species),
              type        = "bar",
              orientation = "h",
              marker      = list(color = viridisLite::viridis(nrow(df)))) |>
        layout(
          xaxis = list(title = "Number of endemic species"),
          yaxis = list(title = ""),
          margin = list(l = 180)
        )
    })

    # ── Range size histogram ──────────────────────────────────────────────────
    output$range_hist <- renderPlotly({
      df <- spp_filtered() |>
        mutate(
          range_class = case_when(
            range_area_km2 < 50000  ~ "Range-restricted\n(< 50k)",
            range_area_km2 < 100000 ~ "Small\n(50k–100k)",
            range_area_km2 < 500000 ~ "Medium\n(100k–500k)",
            TRUE                    ~ "Large\n(> 500k)"
          ),
          endemic_flag = if_else(endemic == TRUE, "Endemic", "Non-endemic")
        ) |>
        count(range_class, endemic_flag)

      plot_ly(df,
              x      = ~range_class,
              y      = ~n,
              color  = ~endemic_flag,
              colors = c("Endemic" = "#E67E22", "Non-endemic" = "#2980B9"),
              type   = "bar") |>
        layout(
          barmode = "stack",
          xaxis   = list(title = "Range size class",
                         categoryorder = "array",
                         categoryarray = c("Range-restricted\n(< 50k)",
                                           "Small\n(50k–100k)",
                                           "Medium\n(100k–500k)",
                                           "Large\n(> 500k)")),
          yaxis   = list(title = "Number of species"),
          legend  = list(title = list(text = ""))
        )
    })

    # ── Endemics per polygon ──────────────────────────────────────────────────
    output$endemic_poly_bar <- renderPlotly({
      req(data(), input$layer_sel)

      cfg      <- LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == input$layer_sel][[1]]
      name_col <- cfg$name_col

      df <- data() |>
        filter(layer == input$layer_sel, endemic == TRUE) |>
        group_by(poly_id, .data[[name_col]]) |>
        summarise(endemic_spp = n_distinct(sci_name), .groups = "drop") |>
        slice_max(endemic_spp, n = 20) |>
        rename(pa_name = all_of(name_col))

      plot_ly(df,
              x           = ~endemic_spp,
              y           = ~reorder(pa_name, endemic_spp),
              type        = "bar",
              orientation = "h",
              marker      = list(color = "#27AE60")) |>
        layout(
          xaxis  = list(title = "Endemic species"),
          yaxis  = list(title = ""),
          margin = list(l = 200)
        )
    })

  })
}
