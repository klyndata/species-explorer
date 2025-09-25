# R/mod_timeline.R
mod_timeline_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("gif_ui"), height = 200),
    plotly::plotlyOutput(ns("tl"), height = 200) %>% shinycssloaders::withSpinner()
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
    
    output$gif_ui <- renderUI({
      res <- tryCatch(
        get_selected(),
        error = function(e)
          NULL   # return NULL on error
      )
      
      if (is.null(res)) {
        # show GIF when get_selected() errors
        tags$div(
          class = "text-center",
          style = "margin-top:0; padding-top:0;",
          # remove top spacing
          tags$img(src = "https://media1.giphy.com/media/v1.Y2lkPTc5MGI3NjExNWV0Z3FnN2xzbHY1c2E4ZDVqcDlkZmRzYjRseTVzam84OXV6cjJ2ayZlcD12MV9pbnRlcm5hbF9naWZfYnlfaWQmY3Q9Zw/xdH0MjQ83lGFVv7gjR/giphy.gif", style = "max-width:200px; border-radius:12px; margin-top:0; display:inline-block;"),
          tags$p("...for you to search and select a species")
        )
      } else {
        tags$p(
          paste0(
            "Event count for '",
            ifelse(
              unique(get_occ()$vernacularName) == "",
              unique(get_occ()$scientificName),
              unique(get_occ()$vernacularName)
            ),
            "'"
          ),
          style = "color: #888888; margin: 0;"
        )
      }
    })
    
    output$tl <- plotly::renderPlotly({
      tryCatch({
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
              title = "Events Count",
              tickformat = ",d",
              rangemode = "tozero",
              zeroline = TRUE,
              showgrid = TRUE,
              gridcolor = "rgba(0,0,0,0.08)"
            ),
            showlegend = FALSE
          )
      }, error = function(e) {
        # Any unexpected error falls back to ""
        validate(need(FALSE, ""))
      })
    })
  })
}
