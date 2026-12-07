# R/mod_timeline.R — when the species is recorded: by year and by month
#
# Design notes:
# * Both charts plot the species' SHARE of its own records next to the share
#   for ALL species (the grey line). Most records in this dataset come from a
#   few years and from spring/summer, so raw counts mostly show when people
#   were recording. The baseline makes that visible (Cairo: show context, don't
#   let the data mislead).
# * One axis, both in percent: no dual scales.
# * The headline above each chart states the finding in words (Few); only the
#   peak bar carries a direct label (Tufte: maximise data-ink, label selectively).

COL_SPECIES  <- "#0b7a75"
COL_BASELINE <- "#475467"

mod_timeline_years_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("years_insight")),
    plotly::plotlyOutput(ns("years"), height = 240)
  )
}

mod_timeline_season_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("season_insight")),
    plotly::plotlyOutput(ns("season"), height = 240)
  )
}

# ---------------------------------------------------------- aggregation ----

# Share of records per year, zero-filled, with the dataset-wide share over
# the same years (rescaled to sum to 1 across them, so both are comparable).
count_by_year <- function(dates, baseline = NULL) {
  years <- as.integer(format(as.Date(dates), "%Y"))
  years <- years[!is.na(years)]
  if (!length(years)) {
    return(data.frame(year = integer(0), n = integer(0), share = numeric(0), base = numeric(0)))
  }
  all_years <- seq(min(years), max(years))
  n <- tabulate(match(years, all_years), length(all_years))
  base <- if (is.null(baseline)) rep(NA_real_, length(all_years)) else {
    b <- unname(baseline[as.character(all_years)])
    b[is.na(b)] <- 0
    b / sum(b)
  }
  data.frame(year = all_years, n = n, share = n / sum(n), base = base)
}

count_by_month <- function(dates, baseline = NULL) {
  m <- as.integer(format(as.Date(dates), "%m"))
  n <- tabulate(m[!is.na(m)], 12)
  data.frame(
    month = factor(month.abb, levels = month.abb),
    month_name = month.name,
    n = n,
    share = if (sum(n)) n / sum(n) else rep(0, 12),
    base = if (is.null(baseline)) NA_real_ else baseline
  )
}

# Year tick spacing: every year for short ranges, otherwise automatic.
nice_year_step <- function(n_years) {
  if (n_years <= 6) 1 else NULL  # plotly picks a spacing that fits the width
}

# ------------------------------------------------------------- insights ----

# One-sentence readings of each chart, written for a non-specialist.
year_insight <- function(agg) {
  if (!nrow(agg)) return(NULL)
  peak <- agg$year[which.max(agg$n)]
  if (nrow(agg) == 1) return(sprintf("All records are from %d.", peak))
  base_peak <- agg$year[which.max(agg$base)]
  top <- agg$share[agg$year == peak]
  if (!is.na(base_peak) && base_peak == peak) {
    sprintf(
      "%s of records are from %d, the busiest year for the whole dataset too, so the peak likely reflects recording effort rather than a real change in numbers.",
      scales_pct(top), peak
    )
  } else {
    sprintf(
      "Records peak in %d (%s of them), while the dataset as a whole peaks in %d.",
      peak, scales_pct(top), base_peak
    )
  }
}

month_insight <- function(agg) {
  if (!sum(agg$n)) return(NULL)
  peak <- which.max(agg$n)
  ratio <- agg$share / agg$base
  ratio[!is.finite(ratio)] <- NA
  over <- which.max(ratio)
  msg <- sprintf("Most often recorded in %s (%s of records).",
                 agg$month_name[peak], scales_pct(agg$share[peak]))
  if (length(over) && ratio[over] >= 1.3) {
    msg <- paste(msg, sprintf(
      "Compared with all species, it is most over-represented in %s: %.1f× the usual share.",
      agg$month_name[over], ratio[over]
    ))
  }
  msg
}


# --------------------------------------------------------------- charts ----

share_chart <- function(agg, x, x_hover, dtick = NULL, categorical = FALSE) {
  peak <- which.max(agg$share)
  hover_species <- sprintf("%s records (%s)", fmt_num(agg$n), scales_pct(agg$share))

  p <- plotly::plot_ly(agg, x = x) |>
    plotly::add_bars(
      y = ~share, name = "This species",
      marker = list(color = COL_SPECIES),
      text = hover_species, textposition = "none",
      hovertemplate = paste0(x_hover, "<br>This species: %{text}<extra></extra>")
    )
  if (!all(is.na(agg$base))) {
    p <- p |>
      plotly::add_lines(
        y = ~base, name = "All species",
        line = list(color = COL_BASELINE, width = 2, dash = "dot", shape = "spline", smoothing = 0.4),
        hovertemplate = "All species: %{y:.0%}<extra></extra>"
      )
  }
  p |>
    plotly::layout(
      bargap = 0.3,
      margin = list(l = 40, r = 8, t = 28, b = 30),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font = list(family = "Inter, sans-serif", color = "#475467", size = 12),
      hovermode = "x unified",
      legend = list(orientation = "h", x = 0, y = 1.18, xanchor = "left",
                    font = list(size = 12), bgcolor = "rgba(0,0,0,0)"),
      xaxis = c(
        list(title = "", showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE,
             ticks = "outside", ticklen = 3, tickcolor = "#cbd5e1", tickangle = 0,
             linecolor = "#cbd5e1", showline = TRUE),
        if (categorical) list(type = "category") else list(tickformat = "d", dtick = dtick, nticks = 7)
      ),
      yaxis = list(title = "", tickformat = ".0%", rangemode = "tozero", nticks = 4,
                   gridcolor = "rgba(16,24,40,0.06)", zeroline = FALSE, fixedrange = TRUE),
      annotations = list(list(
        x = if (categorical) as.character(agg[[1]][peak]) else agg[[1]][peak],
        y = agg$share[peak], text = scales_pct(agg$share[peak]),
        showarrow = FALSE, yanchor = "bottom", yshift = 2,
        font = list(color = "#0f172a", size = 12, family = "Inter, sans-serif")
      )),
      hoverlabel = list(bgcolor = "#0f172a", bordercolor = "#0f172a",
                        font = list(color = "#fff", family = "Inter, sans-serif"))
    ) |>
    plotly::config(displayModeBar = FALSE)
}

mod_timeline_server <- function(id, occurrences, context) {
  moduleServer(id, function(input, output, session) {

    by_year <- reactive({
      df <- occurrences()
      if (is.null(df) || !nrow(df)) return(NULL)
      count_by_year(df$eventDate, context$year_share)
    })
    by_month <- reactive({
      df <- occurrences()
      if (is.null(df) || !nrow(df)) return(NULL)
      count_by_month(df$eventDate, context$month_share)
    })

    output$years_insight <- renderUI({
      req(by_year())
      p(class = "chart-insight", year_insight(by_year()))
    })
    output$season_insight <- renderUI({
      req(by_month())
      p(class = "chart-insight", month_insight(by_month()))
    })

    output$years <- plotly::renderPlotly({
      agg <- by_year()
      validate(need(!is.null(agg) && nrow(agg) > 0, "No dated records for this species."))
      share_chart(agg, ~year, "<b>%{x}</b>", dtick = nice_year_step(nrow(agg)))
    })

    output$season <- plotly::renderPlotly({
      agg <- by_month()
      validate(need(!is.null(agg) && sum(agg$n) > 0, "No dated records for this species."))
      share_chart(agg, ~month, "<b>%{x}</b>", categorical = TRUE)
    })
  })
}
