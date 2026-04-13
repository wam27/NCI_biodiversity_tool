mod_iucn_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      width = 6,
      title = "Species by IUCN Category",
      plotlyOutput(ns("donut"), height = 400)
    ),
    
    box(
      width = 6,
      title = "Protected Areas with Most Threatened Species",
      plotOutput(ns("top_pa"), height = 400)
    )
  )
}

mod_iucn_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    
    # ---- IUCN distribution ----
    
    iucn_summary <- reactive({
      
      req(data())
      
      data() %>%
        distinct(sci_name, iucn) %>%
        count(iucn, name = "species")
      
    })
    
    
    # ---- threatened species per PA ----
    
    threatened_pa <- reactive({
      
      req(data())
      
      data() %>%
        filter(!iucn %in% c("LC","DD","NT","NE")) %>%
        distinct(ca_id, nombre_1, sci_name) %>%
        count(nombre_1, sort = TRUE, name = "threatened_species") %>%
        slice_max(threatened_species, n = 10)
      
    })
    
    
    # ---- donut chart ----
    
    output$donut <- renderPlotly({
      
      req(iucn_summary())
      
      plot_ly(
        iucn_summary(),
        labels = ~iucn,
        values = ~species,
        type = "pie",
        hole = 0.55,
        textinfo = "label+percent",
        hovertemplate = "%{label}<br>Species: %{value}<extra></extra>"
      )
      
    })
    
    
    # ---- top protected areas plot ----
    
    output$top_pa <- renderPlot({
      
      req(threatened_pa())
      
      ggplot(
        threatened_pa(),
        aes(x = reorder(nombre_1, threatened_species),
            y = threatened_species)
      ) +
        
        geom_col(fill = "#C0392B") +
        
        coord_flip() +
        
        labs(
          x = "Protected Area",
          y = "Number of Threatened Species"
        ) +
        
        theme_minimal(base_size = 13)
      
    })
    
  })
}