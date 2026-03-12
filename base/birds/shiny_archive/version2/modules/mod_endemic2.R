# modules/mod_endemic.R
# data()      : pre-filtered from app.R
# layer_sel() : reactive passed from app.R

mod_endemic_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    box(width = 3, valueBoxOutput(ns("vbox_endemic"),    width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_rr"),         width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_small"),      width = 12)),
    box(width = 3, valueBoxOutput(ns("vbox_end_threat"), width = 12)),
    box(width = 6, title = "Endemic Species Breakdown",
        plotlyOutput(ns("endemic_bar"), height = 380)),
    box(width = 6, title = "Range Size Distribution",
        plotlyOutput(ns("range_hist"), height = 380)),
    box(width = 12, title = "Top 20 Polygons by Endemic Species",
        plotlyOutput(ns("endemic_poly_bar"), height = 350))
  )
}

mod_endemic_server <- function(id, data, layer_sel) {
  moduleServer(id, function(input, output, session) {

    # One row per species
    spp_table <- reactive({
      req(data())
      data() |> distinct(sci_name, .keep_all = TRUE)
    })

    # ── Value boxes ───────────────────────────────────────────────────────────
    output$vbox_endemic <- renderValueBox({
      valueBox(sum(spp_table()$endemic == TRUE, na.rm = TRUE),
               "Endemic species", icon = icon("map-pin"), color = "green")
    })
    output$vbox_rr <- renderValueBox({
      valueBox(sum(spp_table()$range_area_km2 < 50000, na.rm = TRUE),
               "Range-restricted (< 50k km²)", icon = icon("compress-arrows-alt"), color = "orange")
    })
    output$vbox_small <- renderValueBox({
      valueBox(sum(spp_table()$range_area_km2 < 100000, na.rm = TRUE),
               "Small range (< 100k km²)", icon = icon("search-minus"), color = "yellow")
    })
    output$vbox_end_threat <- renderValueBox({
      df <- spp_table()
      n  <- sum(df$endemic == TRUE & !df$iucn %in% c("LC","DD","NT","NE",""), na.rm = TRUE)
      valueBox(n, "Threatened endemics", icon = icon("exclamation-triangle"), color = "red")
    })

    # ── Endemic breakdown bar ─────────────────────────────────────────────────
    output$endemic_bar <- renderPlotly({
      df <- spp_table() |> filter(endemic == TRUE) |>
        count(family, sort = TRUE, name = "species") |>
        slice_max(species, n = 15, with_ties = FALSE)
      plot_ly(df, x = ~species, y = ~reorder(family, species),
              type = "bar", orientation = "h",
              marker = list(color = viridisLite::viridis(nrow(df)))) |>
        layout(xaxis = list(title = "Endemic species"),
               yaxis = list(title = ""), margin = list(l = 180))
    })

    # ── Range size histogram ──────────────────────────────────────────────────
    output$range_hist <- renderPlotly({
      df <- spp_table() |>
        mutate(
          range_class = case_when(
            range_area_km2 < 50000  ~ "Range-restricted (<50k)",
            range_area_km2 < 100000 ~ "Small (50k-100k)",
            range_area_km2 < 500000 ~ "Medium (100k-500k)",
            TRUE                    ~ "Large (>500k)"
          ),
          endemic_flag = if_else(endemic == TRUE, "Endemic", "Non-endemic")
        ) |>
        count(range_class, endemic_flag)
      plot_ly(df, x = ~range_class, y = ~n, color = ~endemic_flag,
              colors = c("Endemic" = "#E67E22", "Non-endemic" = "#2980B9"),
              type = "bar") |>
        layout(barmode = "stack",
               xaxis = list(title = "Range size class",
                            categoryorder = "array",
                            categoryarray = c("Range-restricted (<50k)",
                                              "Small (50k-100k)",
                                              "Medium (100k-500k)",
                                              "Large (>500k)")),
               yaxis = list(title = "Number of species"))
    })

    # ── Endemics per polygon ──────────────────────────────────────────────────
    output$endemic_poly_bar <- renderPlotly({
      req(layer_sel())
      cfg      <- get_layer_cfg(layer_sel())
      name_col <- cfg$name_col
      df <- data() |>
        filter(endemic == TRUE) |>
        group_by(poly_id, .data[[name_col]]) |>
        summarise(endemic_spp = n_distinct(sci_name), .groups = "drop") |>
        slice_max(endemic_spp, n = 20, with_ties = FALSE) |>
        rename(pa_name = all_of(name_col))
      plot_ly(df, x = ~endemic_spp, y = ~reorder(pa_name, endemic_spp),
              type = "bar", orientation = "h",
              marker = list(color = "#27AE60"),
              hovertemplate = "%{y}<br>Endemic spp: %{x}<extra></extra>") |>
        layout(xaxis = list(title = "Endemic species"),
               yaxis = list(title = ""), margin = list(l = 200))
    })
  })
}
