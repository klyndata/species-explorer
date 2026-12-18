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
# * No legend box: a one-line key above the chart names each series in its own
#   colour (labels at the line's end collided with the bars). The baseline is a thin solid line
#   with straight segments, since years and months are separate values and a
#   smoothed curve would suggest values between them.
# * Sample size is part of the finding: half the species here have 3 or fewer
#   records. Below FEW_RECORDS the chart is faded and the headline says there
#   are too few records to read a pattern into; below ENOUGH_RECORDS it warns
#   that small differences may be chance. Every chart carries its source and n.

COL_SPECIES  <- "#0b7a75"
COL_BASELINE <- "#475467"

FEW_RECORDS    <- 20   # below this, don't describe a pattern at all
ENOUGH_RECORDS <- 100  # below this, flag that differences may be chance
MIN_MONTH_N    <- 10   # a month needs this many records to be called over-represented

# Bars and lines only need plotly's "basic" build, about a third of the full one.
# It goes in the page head (deferred, so it downloads alongside everything else):
# Shiny doesn't wait for scripts from another site that arrive with an output,
# so the first chart would be drawn before plotly exists.
plotly_basic <- function() {
  deps <- plotly::partial_bundle(plotly::plot_ly(type = "bar"), type = "basic", local = FALSE)$dependencies
  dep <- Filter(function(d) grepl("^plotly-basic", d$name), deps)[[1]]
  dep$script <- list(src = unlist(dep$script)[[1]], defer = NA)
  dep
}

mod_timeline_years_ui <- function(id) {
  ns <- NS(id)
  tagList(
    plotly_basic(),
    uiOutput(ns("years_insight")),
    plotly::plotlyOutput(ns("years"), height = 240),
    uiOutput(ns("years_source"))
  )
}

mod_timeline_season_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("season_insight")),
    plotly::plotlyOutput(ns("season"), height = 240),
    uiOutput(ns("season_source"))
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

# Year tick spacing: the smallest round step that keeps labels to max_ticks,
# so long ranges (e.g. 1988-2015) don't print every year on top of each other.
nice_year_step <- function(n_years, max_ticks = 7) {
  steps <- c(1, 2, 5, 10, 20, 25, 50, 100)
  steps[which(ceiling(n_years / steps) <= max_ticks)[1]]
}

# ------------------------------------------------------------- insights ----

# One-sentence readings of each chart, written for a non-specialist.
records_phrase <- function(n) sprintf("%s dated record%s", fmt_num(n), if (n == 1) "" else "s")

too_few_message <- function(n) {
  sprintf("Only %s, too few to read a pattern into.", records_phrase(n))
}

chance_caveat <- function(n) {
  if (n < ENOUGH_RECORDS) sprintf(" Based on %s, so small differences may be chance.", records_phrase(n)) else ""
}

year_insight <- function(agg) {
  if (!nrow(agg)) return(NULL)
  total <- sum(agg$n)
  if (total < FEW_RECORDS) return(too_few_message(total))
  peak <- agg$year[which.max(agg$n)]
  if (nrow(agg) == 1) return(sprintf("All %s are from %d.", records_phrase(total), peak))
  base_peak <- agg$year[which.max(agg$base)]
  top <- agg$share[agg$year == peak]
  msg <- if (!is.na(base_peak) && base_peak == peak) {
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
  paste0(msg, chance_caveat(total))
}

month_insight <- function(agg) {
  total <- sum(agg$n)
  if (!total) return(NULL)
  if (total < FEW_RECORDS) return(too_few_message(total))
  peak <- which.max(agg$n)
  ratio <- agg$share / agg$base
  ratio[!is.finite(ratio) | agg$n < MIN_MONTH_N] <- NA
  over <- which.max(ratio)
  msg <- sprintf("Most often recorded in %s (%s of records).",
                 agg$month_name[peak], scales_pct(agg$share[peak]))
  if (length(over) && !is.na(ratio[over]) && ratio[over] >= 1.3) {
    msg <- paste(msg, sprintf(
      "Compared with all species, it is most over-represented in %s: %.1f× the usual share.",
      agg$month_name[over], ratio[over]
    ))
  }
  paste0(msg, chance_caveat(total))
}

# Source line under each chart: where the data is from, how much, and how recent.
chart_source <- function(n, last_date = NULL) {
  through <- if (length(last_date) && !is.na(last_date)) {
    paste0(" · records through ", format(as.Date(last_date), "%b %Y"))
  } else ""
  sprintf("Source: GBIF (mostly observation.org) · n = %s%s", records_phrase(n), through)
}


# --------------------------------------------------------------- charts ----

share_chart <- function(agg, x, x_hover, dtick = NULL, categorical = FALSE) {
  peak <- which.max(agg$share)
  faded <- sum(agg$n) < FEW_RECORDS  # too few records: show the data, don't feature it
  hover_species <- sprintf("%s records (%s)", fmt_num(agg$n), scales_pct(agg$share))

  p <- plotly::plot_ly(agg, x = x) |>
    plotly::add_bars(
      y = ~share, name = "This species",
      marker = list(color = COL_SPECIES, opacity = if (faded) 0.35 else 1),
      text = hover_species, textposition = "none",
      hovertemplate = paste0(x_hover, "<br>This species: %{text}<extra></extra>")
    )
  if (!all(is.na(agg$base))) {
    p <- p |>
      plotly::add_lines(
        y = ~base, name = "All species",
        line = list(color = COL_BASELINE, width = 1.5, shape = "linear"),
        hovertemplate = "All species: %{y:.0%}<extra></extra>"
      )
  }
  x_at <- function(i) if (categorical) as.character(agg[[1]][i]) else agg[[1]][i]
  label_font <- function(col) list(color = col, size = 12, family = "Inter, sans-serif")

  # A one-line key in the series' own colours instead of a plotly legend box.
  # (A label at the end of the line would sit on top of the last bar.)
  key <- sprintf('<span style="color:%s">\u25A0 This species</span>', COL_SPECIES)
  if (sum(!is.na(agg$base)) >= 2) {  # one point draws no line, so don't name one
    key <- paste0(key, sprintf('&nbsp;&nbsp;&nbsp;<span style="color:%s">\u2014 All species</span>', COL_BASELINE))
  }
  peak_y <- max(agg$share[peak], agg$base[peak], na.rm = TRUE)
  y_top  <- max(agg$share, agg$base, na.rm = TRUE) * 1.15  # headroom for the label
  labels <- list(
    # Hidden when faded: a big "100%" on 2 records would overstate.
    # Sits above the bar or the grey line, whichever is higher, so the line
    # never runs through it; teal ties the number to the bar, not the line.
    list(x = x_at(peak), y = peak_y, text = if (faded) "" else scales_pct(agg$share[peak]),
         showarrow = FALSE, yanchor = "bottom", yshift = 2, font = label_font(COL_SPECIES)),
    list(x = 0, y = 1, xref = "paper", yref = "paper", text = key,
         showarrow = FALSE, xanchor = "left", yanchor = "bottom", yshift = 6,
         font = label_font(COL_BASELINE))
  )

  p |>
    plotly::layout(
      showlegend = FALSE,
      bargap = 0.3,
      margin = list(l = 40, r = 8, t = 28, b = 30),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font = list(family = "Inter, sans-serif", color = "#475467", size = 12),
      hovermode = "x unified",
      xaxis = c(
        list(title = "", showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE,
             ticks = "outside", ticklen = 3, tickcolor = "#cbd5e1", tickangle = 0,
             linecolor = "#cbd5e1", showline = TRUE),
        if (categorical) list(type = "category") else
          list(tickformat = "d", tickmode = "linear", dtick = dtick,
               tick0 = ceiling(min(agg[[1]]) / dtick) * dtick)
      ),
      yaxis = list(title = "", tickformat = ".0%", range = c(0, y_top), nticks = 4,
                   gridcolor = "rgba(16,24,40,0.06)", zeroline = FALSE, fixedrange = TRUE),
      annotations = labels,
      hoverlabel = list(bgcolor = "#0f172a", bordercolor = "#0f172a",
                        font = list(color = "#fff", family = "Inter, sans-serif"))
    ) |>
    plotly::config(displayModeBar = FALSE) |>
    plotly::partial_bundle(type = "basic", local = FALSE)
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

    output$years_source <- renderUI({
      req(by_year())
      p(class = "chart-source", chart_source(sum(by_year()$n), context$last_date))
    })
    output$season_source <- renderUI({
      req(by_month())
      p(class = "chart-source", chart_source(sum(by_month()$n), context$last_date))
    })

    output$season <- plotly::renderPlotly({
      agg <- by_month()
      validate(need(!is.null(agg) && sum(agg$n) > 0, "No dated records for this species."))
      share_chart(agg, ~month, "<b>%{x}</b>", categorical = TRUE)
    })
  })
}
