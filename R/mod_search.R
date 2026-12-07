# R/mod_search.R — species search with suggestions and quick picks
#
# Returns a reactive holding the selected scientific name. It starts on
# `default`, so the app shows an example as soon as it opens.

QUICK_PICKS <- data.frame(
  sci  = c("Buteo buteo", "Alcedo atthis", "Platalea leucorodia",
           "Ciconia ciconia", "Polyommatus icarus", "Sympetrum striolatum"),
  vern = c("Common Buzzard", "Kingfisher", "Spoonbill",
           "White Stork", "Common Blue", "Common Darter"),
  icon = c("feather", "fish", "water", "dove", "leaf", "bug")
)

mod_search_ui <- function(id) {
  ns <- NS(id)
  quick_id <- ns("quick")

  tagList(
    div(
      class = "search-box",
      icon("magnifying-glass", class = "search-icon"),
      textInput(ns("q"), label = NULL, placeholder = "Search e.g. heron, Falco, owl…",
                width = "100%")
    ),
    uiOutput(ns("status")),
    div(
      class = "suggestions",
      radioButtons(ns("pick"), label = NULL, choices = setNames(character(0), character(0)),
                   selected = character(0), width = "100%")
    ),
    div(class = "section-label", "Or try one of these"),
    div(
      class = "quick-picks",
      lapply(seq_len(nrow(QUICK_PICKS)), function(i) {
        tags$button(
          type = "button",
          class = "quick-pick",
          `data-sci` = QUICK_PICKS$sci[i],
          onclick = sprintf(
            "Shiny.setInputValue('%s', this.dataset.sci, {priority: 'event'})",
            quick_id
          ),
          icon(QUICK_PICKS$icon[i]),
          QUICK_PICKS$vern[i]
        )
      })
    )
  )
}

mod_search_server <- function(id, queries, default = "Buteo buteo") {
  moduleServer(id, function(input, output, session) {

    selected <- reactiveVal(default)

    # Debounce so the status line doesn't flicker while the user is typing.
    query <- debounce(reactive(trimws(input$q %||% "")), millis = 300)

    suggestions <- reactive({
      q <- query()
      if (nchar(q) < 2) return(empty_suggestions())
      tryCatch(queries$suggestions(q), error = function(e) empty_suggestions())
    })

    # Refresh the list; keep the current species highlighted if it's listed.
    observeEvent(suggestions(), {
      df <- suggestions()
      names_html <- lapply(seq_len(nrow(df)), function(i) {
        has_vern <- !is.na(df$vernacularName[i]) && nzchar(df$vernacularName[i])
        HTML(sprintf(
          '<span class="sugg-name">%s</span><span class="sugg-sci">%s</span><span class="sugg-count">%s</span>',
          htmltools::htmlEscape(if (has_vern) df$vernacularName[i] else df$scientificName[i]),
          if (has_vern) htmltools::htmlEscape(df$scientificName[i]) else "",
          fmt_num(df$n_obs[i])
        ))
      })
      current <- isolate(selected())
      updateRadioButtons(
        session, "pick",
        choiceNames  = names_html,
        choiceValues = df$scientificName,
        selected     = if (current %in% df$scientificName) current else character(0)
      )
    })

    observeEvent(input$pick, {
      if (input$pick %in% suggestions()$scientificName) selected(input$pick)
    })

    # Quick pick: select it and show it in the search box too.
    observeEvent(input$quick, {
      selected(input$quick)
      updateTextInput(session, "q", value = QUICK_PICKS$vern[QUICK_PICKS$sci == input$quick])
    })

    output$status <- renderUI({
      q <- query()
      switch(
        search_status(q, nrow(suggestions())),
        too_short = div(class = "search-status", "Keep typing…"),
        none = div(
          class = "search-status search-status-none",
          icon("circle-exclamation"),
          sprintf("No species match “%s”. Try a common or scientific name.", q)
        ),
        NULL
      )
    })

    selected
  })
}
