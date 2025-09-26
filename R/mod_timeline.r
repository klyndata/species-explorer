# R/mod_timeline.R
mod_timeline_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("text_ui"), height = 100),
    plotly::plotlyOutput(ns("tl"), height = 150)
  )
}

mod_timeline_server <- function(id, occurrences, selected_taxon) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Safe accessors
    get_selected <- reactive({
      if (is.null(selected_taxon) ||
          !is.function(selected_taxon))
        return(NULL)
      selected_taxon()
    })
    
    get_occ <- reactive({
      if (is.null(occurrences) || !is.function(occurrences))
        return(NULL)
      occurrences()
    })
    
    output$text_ui <- renderUI({
      res <- tryCatch(
        get_selected(),
        error = function(e)
          NULL   # return NULL on error
      )
      if (!is.null(res)) {
        tags$p(paste0(
          "Event Count for '",
          ifelse(
            unique(get_occ()$vernacularName) == "",
            unique(get_occ()$scientificName),
            unique(get_occ()$vernacularName)
          ),
          "' by Year"
        ), style = "color: #888888; margin: 0;")
      } else {
        tags$p("Please select a species to display timeline.", style = "color: #888888; margin: 0;")
      }
    })
    
    output$tl <- plotly::renderPlotly({
      df <- get_occ()
      
      # Coerce to Date and drop NAs
      df$eventDate <- safe_event_year(df$eventDate)
      df <- df[!is.na(df$eventDate), , drop = FALSE]
      
      # Yearly aggregation
      df$eventDate <- safe_event_year(df$eventDate)
      agg <- df |>
        dplyr::count(.data$eventDate, name = "n") |>
        dplyr::arrange(.data$eventDate)
      
      agg <- dplyr::arrange(agg, eventDate)
      
      plotly::plot_ly(
        agg,
        x = ~ eventDate,
        y = ~ n,
        type = "scatter",
        mode = "lines+markers",
        fill = "tozeroy",
        marker = list(size = 6),
        line   = list(width = 2),
        hovertemplate = paste(
          "Date: %{x|%Y-%m-%d}<br>",
          "Count: %{y:,}",
          "<extra></extra>"
        )
      ) |>
        plotly::layout(
          template = "plotly_white",
          hovermode = "x unified",
          margin = list(
            l = 60,
            r = 20,
            t = 10,
            b = 50
          ),
          xaxis = list(
            title = "Year",
            tickformat = "%Y",
            dtick = 1,
            showgrid = FALSE,
            zeroline = FALSE,
            showspikes = TRUE,
            spikemode = "across",
            spikesnap = "cursor",
            spikethickness = 1
          ),
          yaxis = list(
            title = "Event Count",
            tickformat = ",d",
            rangemode = "tozero",
            zeroline = TRUE,
            showgrid = TRUE,
            gridcolor = "rgba(0,0,0,0.08)"
          ),
          showlegend = FALSE
        )
    })
  })
}
