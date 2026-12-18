# R/utils.R — pure helpers (no Shiny), unit-tested in tests/testthat

fmt_num <- function(x) formatC(x, format = "d", big.mark = ",")
scales_pct <- function(x) paste0(round(100 * x), "%")

# Display name: "Common Buzzard" if known, otherwise the scientific name.
display_name <- function(vern, sci) {
  ifelse(!is.na(vern) & nzchar(vern), vern, sci)
}

# Which message the search box should show under the input.
#   "empty"     — nothing typed yet
#   "too_short" — fewer than 2 characters
#   "none"      — a real query returned no species
#   "ok"        — there are results
search_status <- function(query, n_results) {
  query <- trimws(query %||% "")
  if (!nzchar(query)) return("empty")
  if (nchar(query) < 2) return("too_short")
  if (n_results == 0) return("none")
  "ok"
}

# ---------------------------------------------------------------- images ----

is_img_url <- function(x) {
  !is.na(x) &
    grepl("^https?://", x, ignore.case = TRUE) &
    grepl("\\.(jpe?g|png|gif|webp)(\\?.*)?$", x, ignore.case = TRUE)
}

upgrade_to_https <- function(u) sub("^http://", "https://", u, ignore.case = TRUE)

# Resized, cached copy of a photo. The photo host is slow (about a second per
# image), while this one answers in about 0.2 s once a photo has been seen.
proxy_img <- function(u, width = 480) {
  u2 <- sub("^https?://", "", u, ignore.case = TRUE)
  paste0(
    "https://images.weserv.nl/?w=", width, "&we&output=webp&url=",
    vapply(u2, utils::URLencode, character(1), reserved = TRUE, USE.NAMES = FALSE)
  )
}

# <img> tags that load the fast copy, fall back to the original, then hide.
# Vectorised; returns "" where there is no usable image.
img_html <- function(url, class = "popup-photo", alt = "Observation photo", width = 480) {
  url <- upgrade_to_https(url)
  ok  <- is_img_url(url)
  out <- character(length(url))
  if (!any(ok)) return(out)
  original <- htmltools::htmlEscape(url[ok], attribute = TRUE)
  proxy    <- htmltools::htmlEscape(proxy_img(url[ok], width), attribute = TRUE)
  out[ok] <- sprintf(
    paste0(
      '<img class="%s" src="%s" alt="%s" referrerpolicy="no-referrer" ',
      "onerror=\"if(this.src!=='%s'){this.src='%s';}else{this.style.display='none';}\"/>"
    ),
    class, proxy, htmltools::htmlEscape(alt, attribute = TRUE), original, original
  )
  out
}

# ---------------------------------------------------------------- popups ----

# One HTML popup per row of get_data() output.
build_popups <- function(df) {
  esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x) | x == "", "—", as.character(x)))

  has_vern <- !is.na(df$vernacularName) & nzchar(df$vernacularName)
  title <- ifelse(
    has_vern,
    sprintf('<div class="popup-title">%s</div><div class="popup-sci">%s</div>',
            esc(df$vernacularName), esc(df$scientificName)),
    sprintf('<div class="popup-title"><i>%s</i></div>', esc(df$scientificName))
  )

  place <- ifelse(
    !is.na(df$stateProvince) & nzchar(df$stateProvince),
    paste0(df$stateProvince, ", ", df$country),
    df$country
  )
  date <- ifelse(is.na(df$eventDate), NA, format(as.Date(df$eventDate), "%e %b %Y"))
  unc  <- ifelse(is.na(df$coordinateUncertaintyInMeters), NA,
                 paste0("± ", fmt_num(df$coordinateUncertaintyInMeters), " m"))

  photo <- img_html(df$photo)
  photo_link <- ifelse(
    is_img_url(upgrade_to_https(df$photo)),
    sprintf(
      '<a class="popup-link" href="%s" target="_blank" rel="noopener">View full photo%s</a>',
      htmltools::htmlEscape(upgrade_to_https(df$photo), attribute = TRUE),
      ifelse(df$n_photos > 1, sprintf(" (1 of %d)", df$n_photos), "")
    ),
    ""
  )

  sprintf(
    paste0(
      '<div class="popup">%s%s',
      '<dl class="popup-facts">',
      "<dt>Seen</dt><dd>%s</dd>",
      "<dt>Where</dt><dd>%s</dd>",
      "<dt>Accuracy</dt><dd>%s</dd>",
      "<dt>Coordinates</dt><dd>%.4f, %.4f</dd>",
      "</dl>%s</div>"
    ),
    photo, title, esc(date), esc(place), esc(unc),
    df$latitudeDecimal, df$longitudeDecimal, photo_link
  )
}

# ------------------------------------------------------------------ maps ----

# Map bounds that frame the bulk of the points: with 20+ points, the 2nd–98th
# percentile box, so one stray record abroad doesn't zoom the map out to a
# whole continent. Padded so single points or tight clusters still show context.
focus_bounds <- function(lon, lat, pad = 0.05) {
  q <- if (length(lon) >= 20) c(0.02, 0.98) else c(0, 1)
  lo <- stats::quantile(lon, q, names = FALSE)
  la <- stats::quantile(lat, q, names = FALSE)
  pad_lon <- max(diff(lo) * pad, 0.05)
  pad_lat <- max(diff(la) * pad, 0.05)
  list(
    lng1 = lo[1] - pad_lon, lat1 = la[1] - pad_lat,
    lng2 = lo[2] + pad_lon, lat2 = la[2] + pad_lat
  )
}

# --------------------------------------------------------------- summary ----

# Headline numbers for the selected species.
summarise_species <- function(df) {
  if (is.null(df) || !nrow(df)) {
    return(list(n_obs = 0, n_photos = 0, n_countries = 0, first_year = NA, last_year = NA,
                top_places = character(0), top_country = NA, top_country_share = NA,
                years = integer(0)))
  }
  years <- as.integer(format(as.Date(df$eventDate), "%Y"))
  place <- ifelse(!is.na(df$stateProvince) & nzchar(df$stateProvince),
                  df$stateProvince, df$country)
  top <- sort(table(place[!is.na(place) & nzchar(place)]), decreasing = TRUE)
  countries <- sort(table(df$country[!is.na(df$country)]), decreasing = TRUE)
  list(
    n_obs       = nrow(df),
    n_photos    = sum(df$n_photos, na.rm = TRUE),
    n_countries = length(countries),
    first_year  = suppressWarnings(min(years, na.rm = TRUE)),
    last_year   = suppressWarnings(max(years, na.rm = TRUE)),
    top_places  = utils::head(names(top), 3),
    top_country = if (length(countries)) names(countries)[1] else NA,
    top_country_share = if (length(countries)) unname(countries[1]) / sum(countries) else NA,
    years       = years[!is.na(years)]
  )
}

# Tufte-style sparkline: a word-sized line of yearly counts, no axes, with the
# peak marked. Returns an inline SVG string.
sparkline_svg <- function(years, width = 110, height = 26, pad = 3) {
  years <- years[!is.na(years)]
  if (length(unique(years)) < 2) return("")
  span <- seq(min(years), max(years))
  n <- tabulate(match(years, span), length(span))
  x <- pad + (seq_along(n) - 1) / (length(n) - 1) * (width - 2 * pad)
  y <- height - pad - n / max(n) * (height - 2 * pad)
  pk <- which.max(n)
  sprintf(
    paste0(
      '<svg class="sparkline" width="%d" height="%d" viewBox="0 0 %d %d" role="img" ',
      'aria-label="Records per year, %d to %d, peaking in %d">',
      '<polyline fill="none" stroke="#0b7a75" stroke-width="1.5" stroke-linejoin="round" points="%s"/>',
      '<circle cx="%.1f" cy="%.1f" r="2.5" fill="#d97706"/></svg>'
    ),
    width, height, width, height, min(span), max(span), span[pk],
    paste(sprintf("%.1f,%.1f", x, y), collapse = " "), x[pk], y[pk]
  )
}

# "#1 of 17,102 species", "top 5%" etc.
rank_label <- function(rank, n_species) {
  if (is.na(rank)) return("")
  pct <- rank / n_species
  tail <- if (rank <= 10) "" else if (pct <= 0.01) " (top 1%)" else if (pct <= 0.1)
    sprintf(" (top %d%%)", ceiling(pct * 100)) else ""
  sprintf("#%s of %s species%s", fmt_num(rank), fmt_num(n_species), tail)
}
