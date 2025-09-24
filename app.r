#rm(list = ls())
# app.R
library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(dplyr)
library(lubridate)
library(stringr)
library(httr2)
library(memoise)
library(shinycssloaders)
library(purrr)
library(duckdb)

# source modules/utils
source("R/util_functions.r")
source("R/mod_search.r")
source("R/mod_map.r")
source("R/mod_timeline.r")

app_theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#0b7a75",
  base_font = bslib::font_google("Inter")
)

ui <- bslib::page_fluid(
  theme = app_theme,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$style(
      HTML(
        "
      .app-header {
        background: linear-gradient(90deg, var(--bs-primary), #60a5fa);
        color: #fff; padding: 12px 16px; border-radius: 14px;
        box-shadow: 0 6px 18px rgba(0,0,0,0.08); margin-bottom: 12px;
      }
      .app-header h3 { margin: 0; letter-spacing: .2px; }
      .app-subtle { color: rgba(255,255,255,.9); font-weight: 500; }

      .main-grid {
        display: grid; grid-template-columns: 1.6fr 1fr; gap: 16px;
      }
      @media (max-width: 1200px) {
        .main-grid { grid-template-columns: 1fr; }
      }

      .app-sidebar {
        position: sticky; top: 12px; height: calc(100vh - 24px);
        overflow: auto; border-right: 1px solid #eef2f7;
        padding-right: 8px;
      }

      .card { border-radius: 16px; border: 1px solid #edf2f7; }
      .card.p-0 { overflow: hidden; }
      .shadow-sm { box-shadow: 0 8px 24px rgba(16,24,40,0.06); }
    "
      )
    )
  ),
  
  # Header
  div(
    class = "app-header d-flex align-items-center justify-content-between",
    div(
      class = "d-flex align-items-center gap-2",
      shiny::icon("leaf"),
      h3("GBIF Duckdb — Species Explorer", class = "m-0")
    ),
    span(class = "app-subtle", "by Jake Klyn"),
    # Info button
    actionButton(
      "info_circle",
      label = NULL,
      icon = icon("circle-info"),
      class = "btn btn-light btn-sm rounded-pill"
    )
  ),
  
  # Sidebar + Main
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 420,
      open = "always",
      class = "app-sidebar",
      mod_search_ui("search")
    ),
    
    # main content
    div(
      tags$style(
        HTML(
          "
  .main-grid { grid-template-columns: 1fr !important; gap: 16px; }
"
        )
      ),
      class = "main-grid",
      bslib::card(
        class = "map-card p-0 shadow-sm",
        bslib::card_header("Observation map"),
        # keep header minimal so your map gets space
        bslib::card_body_fill(mod_map_ui("map"))
      ),
      bslib::card(
        class = "side-card p-3 shadow-sm",
        bslib::card_header("Timeline"),
        mod_timeline_ui("timeline")
      )
    )
  )
)


server <- function(input, output, session) {
  # 1) Selected species (taxon) from search module
  selected_taxon <- mod_search_server("search")
  
  data <- reactive({
    #f <- filt()
    sn <- selected_taxon()$scientificName
    get_data(sn = sn, filters = f)
  })
  
  # 2) Map & timeline consume the same occurrence reactive
  mod_map_server("map", occurrences = data, selected_taxon = selected_taxon)
  mod_timeline_server("timeline",
                      occurrences = data,
                      selected_taxon = selected_taxon)
  
  observeEvent(input$info_circle, {
    showModal(
      modalDialog(
        title = "About this app",
        easyClose = TRUE,
        footer = modalButton("Close"),
        tagList(
          p("Explore observations with map and a yearly timeline."),
          tags$ul(
            tags$li(
              "Data source: Duckdb file (the file consists of 500k records, due to shinyapp.io's limited bundle size)"
            ),
            tags$li(
              "However, this app can handle over 30gb of data, if hosted on better infracture."
            ),
            tags$li("Click points on the map to inspect records.")
          )
        )
      )
    )
  })
}

shinyApp(ui, server)
