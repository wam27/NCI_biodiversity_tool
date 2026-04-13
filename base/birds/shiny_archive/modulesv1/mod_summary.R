mod_summary_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    
    box(
      width = 6,
      title = "Top Bird Families Represented",
      plotOutput(ns("family_plot"), height = 400)
    ),
    
    box(
      width = 6,
      title = "Population Trend of Species",
      plotlyOutput(ns("trend_plot"), height = 400)
    )
    
  )
}



mod_summary_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    
    # ---- family summary ----
    
    family_summary <- reactive({
      
      req(data())
      
      data() %>%
        distinct(sci_name, family) %>%
        count(family, sort = TRUE, name = "species") %>%
        slice_max(species, n = 10)
      
    })
    
    
    # ---- population trend summary ----
    
    trend_summary <- reactive({
      
      req(data())
      
      data() %>%
        distinct(sci_name, population_trend) %>%
        count(population_trend, name = "species")
      
    })
    
    
    # ---- family plot ----
    
    output$family_plot <- renderPlot({
      
      req(family_summary())
      
      ggplot(
        family_summary(),
        aes(
          x = reorder(family, species),
          y = species
        )
      ) +
        
        geom_col(fill = "#2C3E50") +
        
        coord_flip() +
        
        labs(
          x = "Bird Family",
          y = "Number of Species"
        ) +
        
        theme_minimal(base_size = 13)
      
    })
    
    
    # ---- trend treemap ----
    
    output$trend_plot <- renderPlotly({
      
      req(trend_summary())
      
      plot_ly(
        trend_summary(),
        type = "treemap",
        labels = ~population_trend,
        values = ~species,
        parents = "",
        textinfo = "label+percent entry",
        hovertemplate = "%{label}<br>Species: %{value}<extra></extra>"
      )
      
    })
    
  })
}