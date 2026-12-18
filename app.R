# app.R — Species Explorer
#
# Files in R/ are sourced automatically by Shiny before this file runs:
#   R/db.R           DuckDB queries
#   R/utils.R        pure helpers (popups, bounds, summaries)
#   R/mod_search.R   search box, suggestions, quick picks
#   R/mod_map.R      Leaflet map
#   R/mod_timeline.R yearly and monthly charts
#   R/more_work.R    links to the rest of the portfolio
# Styles live in www/styles.css.

library(shiny)
library(bslib)
library(leaflet)

DEFAULT_SPECIES <- "Buteo buteo"
HERO_WIDTH <- 960  # px, the photo card at 2x on most screens

# Keep the compiled theme and fonts with the app, so a freshly woken server
# doesn't download the fonts and rebuild the theme before showing the page.
theme_cache <- sass::sass_file_cache("app_cache/sass")
options(sass.cache = theme_cache)

# One read-only connection for the life of the app.
con <- db_connect()
onStop(function() db_disconnect(con))
queries <- make_queries(con)
dataset <- get_dataset_stats(con)
context <- get_context(con)   # dataset-wide baselines for comparison

species_photos <- function(df) {
  if (is.null(df)) return(character(0))
  unique(df$photo[is_img_url(upgrade_to_https(df$photo))])
}
first_photo <- species_photos(queries$species(DEFAULT_SPECIES))[1]

app_theme <- bs_theme(
  version = 5,
  primary = "#0b7a75",
  secondary = "#64748b",
  base_font = font_google("Inter", cache = theme_cache),
  heading_font = font_google("Fraunces", wght = c(500, 600, 700), cache = theme_cache),
  "border-radius" = "0.75rem"
)

header_stat <- function(value, label) {
  div(class = "header-stat", span(class = "header-stat-value", value),
      span(class = "header-stat-label", label))
}

ui <- page_fluid(
  theme = app_theme,
  class = "app-page",
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$title("Species Explorer"),
    # Fetch the opening photo with the page, not after the app has connected.
    if (!is.na(first_photo)) tags$link(
      rel = "preload", as = "image", fetchpriority = "high", referrerpolicy = "no-referrer",
      href = proxy_img(upgrade_to_https(first_photo), HERO_WIDTH)
    ),
    visit_beacon("species-explorer")
  ),

  # ---------------------------------------------------------------- header --
  tags$header(
    class = "app-header",
    div(
      class = "app-brand",
      div(class = "app-logo", icon("leaf")),
      div(
        h1("Species Explorer"),
        p(class = "app-tagline",
          "Wildlife sightings from GBIF, queried live with DuckDB")
      )
    ),
    div(
      class = "app-header-right",
      header_stat(fmt_num(dataset$n_obs), "observations"),
      header_stat(fmt_num(dataset$n_species), "species"),
      header_stat(fmt_num(dataset$n_countries), "countries"),
      actionButton("info", label = NULL, icon = icon("circle-info"),
                   class = "btn-info-circle", title = "About this app")
    )
  ),

  layout_sidebar(
    class = "app-body",
    fillable = FALSE,
    border = FALSE,
    bg = "#f3f6f5",
    fg = "#0f172a",
    sidebar = sidebar(
      width = 340,
      open = list(desktop = "always", mobile = "always"),
      class = "app-sidebar",
      div(class = "section-label", "Find a species"),
      mod_search_ui("search"),
      div(class = "sidebar-foot", "by Jake Klyn \u00b7 ", tags$a(href = portfolio_urls$portfolio, "More work"))
    ),

    # ---------------------------------------------------------- species hero --
    div(
      class = "hero-card",
      div(
        class = "hero-photo",
        uiOutput("hero_photo", class = "hero-photo-inner"),
        actionButton("next_photo", label = "Another photo", icon = icon("shuffle"),
                     class = "photo-btn")
      ),
      div(
        class = "hero-body",
        uiOutput("hero_text"),
        uiOutput("stats", class = "stats-row")
      )
    ),

    # ------------------------------------------------------------------ map --
    card(
      class = "panel-card",
      full_screen = TRUE,
      card_header("Where it has been recorded",
                  span(class = "card-hint", "Numbers are records per cluster. Click to zoom, click a dot for details")),
      card_body(class = "p-0 map-body", mod_map_ui("map")),
      card_footer(class = "chart-note", sprintf(
        "Dots show where people reported the species, not its full range: %s of all records in this dataset come from %s.",
        scales_pct(context$top_country_share), context$top_country
      ))
    ),

    # --------------------------------------------------------------- charts --
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      card(
        class = "panel-card",
        card_header("Share of records by year"),
        card_body(mod_timeline_years_ui("timeline"))
      ),
      card(
        class = "panel-card",
        card_header("When to look: share of records by month"),
        card_body(mod_timeline_season_ui("timeline"))
      )
    ),
    p(class = "source-note",
      "Counts are observations (one per record, however many photos). ",
      "Grey lines show the same share for all species combined, so you can tell a real pattern from when people happened to be recording."),
    more_work("species")
  )
)

server <- function(input, output, session) {
  selected_sn <- mod_search_server("search", queries, default = DEFAULT_SPECIES)

  occurrences <- reactive({
    req(selected_sn())
    queries$species(selected_sn())
  })

  summary <- reactive(summarise_species(occurrences()))

  mod_map_server("map", occurrences)
  mod_timeline_server("timeline", occurrences, context)

  # ---------------------------------------------------------- hero text --
  output$hero_text <- renderUI({
    df <- occurrences()
    if (is.null(df) || !nrow(df)) {
      return(tagList(div(class = "hero-eyebrow", "Now exploring"),
                     h2(class = "hero-name", selected_sn())))
    }
    s <- summary()
    vern <- df$vernacularName[nzchar(df$vernacularName)][1]
    sci  <- df$scientificName[1]
    years <- if (is.finite(s$first_year)) {
      if (s$first_year == s$last_year) s$first_year else paste0(s$first_year, "–", s$last_year)
    }
    tagList(
      div(class = "hero-eyebrow", icon("binoculars"), "Now exploring"),
      h2(class = "hero-name", display_name(vern, sci)),
      if (!is.na(vern)) div(class = "hero-sci", sci),
      if (length(s$top_places)) div(
        class = "hero-places",
        span(class = "hero-places-label", "Most seen in"),
        lapply(s$top_places, function(p) span(class = "place-chip", icon("location-dot"), p))
      ),
      if (!is.null(years)) div(class = "hero-years", icon("clock"), paste("Recorded", years))
    )
  })

  # Each number carries its comparison (Few): rank among all species,
  # photos per record, and how concentrated the records are.
  output$stats <- renderUI({
    s <- summary()
    stat <- function(value, label, context_line, extra = NULL) {
      div(class = "stat",
          div(class = "stat-top", span(class = "stat-value", value), span(class = "stat-label", label)),
          if (!is.null(extra)) extra,
          div(class = "stat-context", context_line))
    }
    tagList(
      stat(fmt_num(s$n_obs), "records",
           rank_label(unname(context$rank[selected_sn()]), context$n_species),
           HTML(sparkline_svg(s$years))),
      stat(fmt_num(s$n_photos), "photos",
           if (s$n_obs) sprintf("%.1f per record", s$n_photos / s$n_obs) else ""),
      stat(fmt_num(s$n_countries), if (s$n_countries == 1) "country" else "countries",
           if (!is.na(s$top_country)) sprintf("%s in %s", scales_pct(s$top_country_share), s$top_country) else "")
    )
  })

  # --------------------------------------------------------- hero photo --
  photos <- reactive(species_photos(occurrences()))
  other_photo <- function(n, current) if (n > 1) 1 + (current - 1 + sample.int(n - 1, 1)) %% n
  photo_i <- reactiveVal(1)
  observeEvent(photos(), photo_i(1))
  # Chosen ahead of time, so the browser can load it before the click.
  next_i <- reactive(other_photo(length(photos()), photo_i()))
  observeEvent(input$next_photo, if (!is.null(next_i())) photo_i(next_i()))

  output$hero_photo <- renderUI({
    p <- photos()
    if (!length(p)) {
      return(div(class = "hero-photo-empty", icon("image"), "No photo for this species"))
    }
    url <- p[min(photo_i(), length(p))]
    tagList(
      tags$a(
        href = upgrade_to_https(url), target = "_blank", rel = "noopener",
        title = "Open full photo",
        HTML(img_html(url, class = "hero-img", alt = "Species photo", width = HERO_WIDTH))
      ),
      if (!is.null(next_i())) tags$img(
        src = proxy_img(upgrade_to_https(p[next_i()]), HERO_WIDTH),
        hidden = NA, alt = "", referrerpolicy = "no-referrer"
      )
    )
  })

  # --------------------------------------------------------------- about --
  observeEvent(input$info, {
    showModal(modalDialog(
      title = "About Species Explorer",
      easyClose = TRUE,
      footer = modalButton("Close"),
      p("Explore wildlife observations on a map, over the years, and through the seasons."),
      tags$ul(
        tags$li("Search by common or scientific name, or pick a suggested species."),
        tags$li("Click a map cluster to zoom in, and a dot to see the record and its photo."),
        tags$li("“When to look” shows which months the species is most often recorded."),
        tags$li("The grey line in each chart is the baseline for all species: where the bars rise above it, the species really is recorded more at that time."),
        tags$li(sprintf(
          "Data: %s GBIF records in a local DuckDB file (trimmed to fit shinyapps.io; the same code scales to tens of GB).",
          fmt_num(dataset$n_obs)
        ))
      )
    ))
  })
}

shinyApp(ui, server)
