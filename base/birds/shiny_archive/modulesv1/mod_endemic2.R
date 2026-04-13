# modules/mod_endemic.R
# data()      : pre-filtered from app.R
# layer_sel() : reactive passed from app.R

mod_endemic_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # ── Map row ───────────────────────────────────────────────────────────────
    tags$div(
      style = "position: relative; width: 100%; height: 50vh;",
      leafletOutput(ns("map"), width = "100%", height = "100%"),
      absolutePanel(
        bottom = 20, left = 15, width = 280, height = 380,
        style = "z-index:500; background:rgba(13,27,42,0.85);
                 border-radius:8px; backdrop-filter:blur(4px);
                 border:1px solid rgba(79,195,247,0.2);
                 padding:10px; overflow:hidden;",
        tags$div(
          style = "color:#27ae60; font-size:10px; font-weight:700;
                   text-transform:uppercase; letter-spacing:0.8px; margin-bottom:6px;",
          icon("map-pin"), " Top areas — range-restricted species"
        ),
        plotlyOutput(ns("top_rr_bar"), height = "320px")
      )
    ),
    # ── Value boxes row ───────────────────────────────────────────────────────
    fluidRow(
      style = "margin-top: 8px;",
      box(width = 3, valueBoxOutput(ns("vbox_endemic"),    width = 12)),
      box(width = 3, valueBoxOutput(ns("vbox_rr"),         width = 12)),
      box(width = 3, valueBoxOutput(ns("vbox_small"),      width = 12)),
      box(width = 3, valueBoxOutput(ns("vbox_end_threat"), width = 12))
    ),
    # ── Charts row ────────────────────────────────────────────────────────────
    fluidRow(
      box(
        width = 6, title = "Endemic Species by Family (Top 15)",
        style = "background:#16213e; border:none;",
        plotlyOutput(ns("endemic_bar"), height = 320)
      ),
      box(
        width = 6, title = "Range Size Distribution",
        style = "background:#16213e; border:none;",
        plotlyOutput(ns("range_hist"), height = 320)
      )
    )
  )
}


mod_endemic_server <- function(id, data, layer_sel) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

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

    # ── Range-restricted richness per polygon ─────────────────────────────────
    rr_df <- reactive({
      req(data(), layer_sel())
      data() |>
        filter(range_area_km2 < 50000) |>
        group_by(poly_id) |>
        summarise(
          rr_spp     = n_distinct(sci_name),
          endemic_spp = n_distinct(sci_name[endemic == TRUE]),
          .groups    = "drop"
        ) |>
        filter(!is.na(poly_id), poly_id != "") |>
        mutate(poly_id = vapply(poly_id, title_case_es, character(1)))
    })

    # ── Spatial join ──────────────────────────────────────────────────────────
    map_data <- reactive({
      req(rr_df(), layer_sel())
      cfg      <- get_layer_cfg(layer_sel())
      lyr_sf   <- get_layer_sf(layer_sel())
      name_col <- cfg$name_col

      lyr_sf |>
        mutate(across(all_of(name_col), ~ vapply(.x, title_case_es, character(1)))) |>
        left_join(rr_df(), by = setNames("poly_id", name_col),
                  relationship = "many-to-many") |>
        mutate(
          pa_name    = .data[[name_col]],
          rr_spp     = replace_na(rr_spp, 0),
          endemic_spp = replace_na(endemic_spp, 0)
        )
    })

    # ── Map ───────────────────────────────────────────────────────────────────
    output$map <- renderLeaflet({
      md   <- map_data()
      vals <- md$rr_spp[md$rr_spp > 0]

      if (length(vals) == 0) {
        return(leaflet() |> addProviderTiles("CartoDB.DarkMatter") |>
                 setView(lng = -75, lat = -5, zoom = 5))
      }

      r <- range(vals, na.rm = TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)

      pal_fn  <- leaflet::colorNumeric(
        viridisLite::viridis(100, begin=0.1, end=0.9), domain = r)
      pal_leg <- leaflet::colorNumeric(
        rev(viridisLite::viridis(100, begin=0.1, end=0.9)), domain = r, reverse=FALSE)

      leaflet(md) |>
        addProviderTiles("CartoDB.DarkMatter") |>
        setView(lng = -75, lat = -5, zoom = 5) |>
        addPolygons(
          layerId          = ~ca_id,
          fillColor        = ~pal_fn(rr_spp),
          fillOpacity      = ~ifelse(rr_spp == 0, 0, 0.8),
          weight           = ~ifelse(rr_spp == 0, 0, 0.4),
          color            = "#444",
          highlightOptions = highlightOptions(weight=3, color="#27ae60",
                                              bringToFront=TRUE),
          label            = ~paste0(pa_name, ": ", rr_spp, " range-restricted spp")
        ) |>
        addLegend(pal=pal_leg, values=vals, title="Range-restricted spp")
    })

    observeEvent(layer_sel(), {
      req(map_data())
      bbox <- sf::st_bbox(map_data())
      leafletProxy(ns("map"), session) |>
        fitBounds(bbox["xmin"], bbox["ymin"], bbox["xmax"], bbox["ymax"])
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
      df |> select(ca_id, pa_name, rr_spp, endemic_spp)
    })

    # ── Top areas bar overlay ─────────────────────────────────────────────────
    output$top_rr_bar <- renderPlotly({
      df <- visible_polys() |>
        filter(rr_spp > 0) |>
        arrange(rr_spp) |>
        slice_tail(n = 15) |>
        mutate(initials = sapply(pa_name, function(x) {
          words <- strsplit(trimws(x), "\\s+")[[1]]
          words <- words[!tolower(words) %in% small_words]
          paste0(toupper(substr(words,1,1)), collapse="")
        }))

      if (nrow(df) == 0) return(plotly_empty() |>
        layout(paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)"))

      r      <- range(df$rr_spp, na.rm=TRUE)
      if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)
      pos    <- (df$rr_spp - r[1]) / (r[2] - r[1])
      colors <- viridisLite::viridis(1000, begin=0.1, end=0.9)[round(pos*999)+1]

      plot_ly(df, x=~rr_spp, y=~reorder(pa_name, rr_spp),
              type="bar", orientation="h",
              source="rr_bar", customdata=~ca_id,
              marker=list(color=colors, line=list(width=0)),
              text=~initials, textposition="inside",
              insidetextanchor="start", textangle=0,
              textfont=list(color="white", size=9),
              hoverinfo="none", showlegend=FALSE) |>
        add_annotations(x=~rr_spp, y=~reorder(pa_name, rr_spp),
                        text=~as.character(rr_spp),
                        xanchor="left", xshift=5, showarrow=FALSE,
                        font=list(color="#e0e0e0", size=11)) |>
        event_register("plotly_hover") |>
        event_register("plotly_unhover") |>
        layout(
          paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
          margin=list(l=5, r=40, t=5, b=30), bargap=0.15,
          xaxis=list(title=list(text="Range-restricted spp",
                                font=list(color="#a0b4c8", size=10)),
                     showticklabels=FALSE, showgrid=FALSE,
                     zeroline=FALSE, showline=FALSE,
                     range=c(0, max(df$rr_spp)*1.15)),
          yaxis=list(title="", showticklabels=FALSE,
                     showgrid=FALSE, zeroline=FALSE, showline=FALSE)
        ) |>
        config(displayModeBar=FALSE)
    })

    # Hover → highlight
    observeEvent(event_data("plotly_hover", source="rr_bar"), {
      d  <- event_data("plotly_hover", source="rr_bar")
      if (is.null(d)) return()
      ca <- as.integer(d$customdata)
      if (is.na(ca)) return()
      selected <- map_data() |> dplyr::filter(ca_id == ca)
      if (nrow(selected) == 0) return()
      centroid <- suppressWarnings(sf::st_centroid(selected))
      cx <- sf::st_coordinates(centroid)[1]
      cy <- sf::st_coordinates(centroid)[2]
      leafletProxy(ns("map"), session) |>
        clearGroup("highlight") |>
        addPolygons(data=selected, group="highlight", fill=FALSE,
                    color="#27ae60", weight=3, opacity=1, layerId="highlight") |>
        addPopups(lng=cx, lat=cy,
                  popup=paste0("<b>",selected$pa_name,"</b><br>",
                               "Range-restricted: <b>",selected$rr_spp,"</b><br>",
                               "Endemic: <b>",selected$endemic_spp,"</b>"))
    })

    observeEvent(event_data("plotly_unhover", source="rr_bar"), {
      leafletProxy(ns("map"), session) |> clearGroup("highlight") |> clearPopups()
    })

    # ── Value boxes ───────────────────────────────────────────────────────────
    output$vbox_endemic <- renderValueBox({
      valueBox(sum(spp_table()$endemic == TRUE, na.rm=TRUE),
               "Endemic species", icon=icon("map-pin"), color="green")
    })
    output$vbox_rr <- renderValueBox({
      valueBox(sum(spp_table()$range_area_km2 < 50000, na.rm=TRUE),
               "Range-restricted (<50k km²)", icon=icon("compress-arrows-alt"), color="orange")
    })
    output$vbox_small <- renderValueBox({
      valueBox(sum(spp_table()$range_area_km2 < 100000, na.rm=TRUE),
               "Small range (<100k km²)", icon=icon("search-minus"), color="yellow")
    })
    output$vbox_end_threat <- renderValueBox({
      n <- sum(spp_table()$endemic == TRUE &
                 spp_table()$iucn_group == "Threatened", na.rm=TRUE)
      valueBox(n, "Threatened endemics", icon=icon("exclamation-triangle"), color="red")
    })

    # ── Endemic by family ─────────────────────────────────────────────────────
    output$endemic_bar <- renderPlotly({
      df <- spp_table() |>
        filter(endemic == TRUE) |>
        count(family, sort=TRUE, name="species") |>
        slice_max(species, n=15, with_ties=FALSE)

      if (nrow(df) == 0) return(plotly_empty())

      plot_ly(df, x=~species, y=~reorder(family, species),
              type="bar", orientation="h",
              marker=list(color=viridisLite::viridis(nrow(df), begin=0.2, end=0.8)),
              hovertemplate="%{y}<br>Endemic spp: %{x}<extra></extra>") |>
        layout(paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
               xaxis=list(title="Endemic species", color="#a0b4c8",
                          gridcolor="#1e3a5f"),
               yaxis=list(title="", color="#a0b4c8"),
               margin=list(l=150, r=10, t=10, b=40)) |>
        config(displayModeBar=FALSE)
    })

    # ── Range size distribution ───────────────────────────────────────────────
    output$range_hist <- renderPlotly({
      df <- spp_table() |>
        mutate(
          range_class = case_when(
            range_area_km2 < 50000  ~ "Range-restricted\n(<50k)",
            range_area_km2 < 100000 ~ "Small\n(50k-100k)",
            range_area_km2 < 500000 ~ "Medium\n(100k-500k)",
            TRUE                    ~ "Large\n(>500k)"
          ),
          endemic_flag = if_else(endemic == TRUE, "Endemic", "Non-endemic")
        ) |>
        count(range_class, endemic_flag)

      plot_ly(df, x=~range_class, y=~n, color=~endemic_flag,
              colors=c("Endemic"="#E67E22", "Non-endemic"="#2980B9"),
              type="bar") |>
        layout(barmode="stack",
               paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
               xaxis=list(title="Range size class", color="#a0b4c8",
                          categoryorder="array",
                          categoryarray=c("Range-restricted\n(<50k)",
                                          "Small\n(50k-100k)",
                                          "Medium\n(100k-500k)",
                                          "Large\n(>500k)")),
               yaxis=list(title="Number of species", color="#a0b4c8",
                          gridcolor="#1e3a5f"),
               legend=list(font=list(color="#e0e0e0")),
               margin=list(l=60, r=10, t=10, b=60)) |>
        config(displayModeBar=FALSE)
    })
  })
}
