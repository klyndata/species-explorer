# R/mod_timeline.R
mod_timeline_ui <- function(id){
  ns <- NS(id)
  tagList(
    plotly::plotlyOutput(ns("tl"), height = 200) %>% shinycssloaders::withSpinner()
  )
}

mod_timeline_server <- function(id, occurrences, selected_taxon){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
    
    # Safe accessors
    get_selected <- reactive({
      if (is.null(selected_taxon) || !is.function(selected_taxon)) return(NULL)
      selected_taxon()
    })
    
    get_occ <- reactive({
      if (is.null(occurrences) || !is.function(occurrences)) return(NULL)
      occurrences()
    })
    
    output$tl <- plotly::renderPlotly({
      tryCatch({
        # Require a selected taxon
        if (!shiny::isTruthy(get_selected())) {
          validate(need(FALSE, "Select a species"))
        }
        
        df <- get_occ()
        if (is.null(df) || nrow(df) == 0 || !"eventDate" %in% names(df)) {
          validate(need(FALSE, "Select a species"))
        }
        
        # Coerce to Date and drop NAs
        df$eventDate <- safe_event_year(df$eventDate)
        df <- df[!is.na(df$eventDate), , drop = FALSE]
        if (nrow(df) == 0) {
          validate(need(FALSE, "Select a species"))
        }
        
        # Yearly aggregation
        df$eventDate <- safe_event_year(df$eventDate)
        agg <- df |>
          dplyr::count(.data$eventDate, name = "n") |>
          dplyr::arrange(.data$eventDate)
        
        if (nrow(agg) == 0) {
          validate(need(FALSE, "Select a species"))
        }
        
        plotly::plot_ly(
          agg,
          x = ~eventDate, y = ~n,
          type = "scatter", mode = "lines+markers",
          fill = "tozeroy"
        ) |>
          plotly::layout(
            xaxis = list(title = "Year"),
            yaxis = list(title = "Events Count"),
            margin = list(l = 50, r = 10, t = 10, b = 40)
          )
      },
      error = function(e) {
        # Any unexpected error falls back to the message
        validate(need(FALSE, "Select a species"))
      })
    })
  })
}
