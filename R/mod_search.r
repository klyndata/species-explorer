# R/mod_search.R
mod_search_ui <- function(id) {
  ns <- NS(id)
  tagList(div(
    class = "card p-3",
    textInput(
      ns("q"),
      "Type vernacular or scientific name below:",
      placeholder = "(min. 2 characters for suggestions)"
    ),
    radioButtons(
      ns("pick"),
      label = NULL,
      choices  = setNames(character(0), character(0)),
      selected = character(0)
    ),
    uiOutput(ns("status"))
  ))
}

mod_search_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # 0) small helpers (avoid %||% dependency)
    `%or%` <- function(x, y)
      if (is.null(x))
        y
    else
      x
    
    # 1) Debounced query text (prevents thrash on every keystroke)
    q_debounced <- debounce(reactive({
      x <- trimws(input$q %or% "")
      if (nchar(x) < 2)
        ""
      else
        x
    }), millis = 300)
    
    # 2) Suggestions source with error/empty guards
    suggestions <- reactive({
      q <- q_debounced()
      if (!nzchar(q))
        return(tibble::tibble(label = character(0)))
      # Be defensive: if get_suggestions errors, return empty tibble
      tryCatch({
        df <- get_suggestions(q)
        # Ensure a label column exists and is character
        if (!"label" %in% names(df)) {
          tibble::tibble(label = character(0))
        } else {
          df$label <- as.character(df$label)
          df
        }
      }, error = function(e)
        tibble::tibble(label = character(0)))
    })
    
    # 3) Update the radioButtons instead of re-rendering the input
    observeEvent(suggestions(), {
      df <- suggestions()
      ch <- unique(df$label)
      # keep prior selection if it still exists
      prior <- isolate(input$pick)
      sel <- if (!is.null(prior) &&
                 prior %in% ch)
        prior
      else
        character(0)
      updateRadioButtons(session,
                         "pick",
                         choices = ch,
                         selected = sel)
    }, ignoreInit = TRUE)
    
    # 4) status message
    output$status <- renderUI({
      if (nrow(suggestions()) == 0 & input$q == "") {
        # show GIF when get_selected() errorsw
        tags$div(
          class = "text-center",
          style = "margin-top:0; padding-top:0;",
          tags$img(src = "https://media1.giphy.com/media/v1.Y2lkPTc5MGI3NjExNWV0Z3FnN2xzbHY1c2E4ZDVqcDlkZmRzYjRseTVzam84OXV6cjJ2ayZlcD12MV9pbnRlcm5hbF9naWZfYnlfaWQmY3Q9Zw/xdH0MjQ83lGFVv7gjR/giphy.gif", style = "max-width:200px; border-radius:12px; margin-top:0; display:inline-block;"),
          tags$p("...for you to search and select a species")
        )
      } else if (nrow(suggestions()) == 0 & input$q != "" & length(input$q) > 1) {
        tags$div(
          class = "text",
          style = "margin-top:0; padding-top:0; color: red;",
          tags$p("No species found. Please try another species.")
        )
      } else {
        df <- suggestions()
        if (!nzchar(q_debounced())) {
          HTML("")
        } else if (nrow(df) == 0) {
          HTML("<em>No suggestions found. Try a different term.</em>")
        } else {
          NULL
        }
      }
    })
    
    # 5) Selected taxon (safe even when choices refresh)
    selected_taxon <- reactive({
      pk <- input$pick
      req(nzchar(pk))
      dplyr::filter(suggestions(), .data$label == pk)
    })
    
    return(selected_taxon = selected_taxon)
  })
}
