# R/db.R — DuckDB access layer
#
# One read-only connection is opened when the app starts (see app.R) and
# reused for every query. Each query function takes that connection first,
# so the tests can pass in their own.

DB_PATH <- Sys.getenv("SPECIES_DB_PATH", "data/my_database.duckdb")

db_connect <- function(path = DB_PATH) {
  DBI::dbConnect(duckdb::duckdb(path, read_only = TRUE))
}

db_disconnect <- function(con) {
  DBI::dbDisconnect(con, shutdown = TRUE)
}

# Escape LIKE wildcards so "%" or "_" typed by the user match literally.
escape_like <- function(x) {
  gsub("([\\\\%_])", "\\\\\\1", x)
}

# -----------------------------------------------------------------------------
# Search suggestions: one row per species, best matches first.
# Prefix matches on either name rank above "contains" matches, then by
# how many observations the species has.
get_suggestions <- function(con, text_typed, limit = 8) {
  term <- escape_like(trimws(text_typed))
  if (!nzchar(term)) return(empty_suggestions())

  DBI::dbGetQuery(
    con,
    "
    SELECT scientificName,
           max(vernacularName)  AS vernacularName,
           count(DISTINCT id)   AS n_obs
    FROM occurence
    WHERE scientificName ILIKE ? ESCAPE '\\'
       OR vernacularName ILIKE ? ESCAPE '\\'
    GROUP BY scientificName
    ORDER BY bool_or(scientificName ILIKE ? ESCAPE '\\'
                  OR vernacularName ILIKE ? ESCAPE '\\') DESC,
             n_obs DESC,
             scientificName
    LIMIT ?
    ",
    params = list(
      paste0("%", term, "%"), paste0("%", term, "%"),
      paste0(term, "%"), paste0(term, "%"),
      as.integer(limit)
    )
  )
}

empty_suggestions <- function() {
  data.frame(
    scientificName = character(0),
    vernacularName = character(0),
    n_obs = numeric(0)
  )
}

# -----------------------------------------------------------------------------
# Occurrences for one species: one row per observation id. The source table
# has one row per photo, so photos are collapsed into `photo` (the first one)
# and `n_photos`.
get_data <- function(con, sn) {
  if (length(sn) != 1 || is.na(sn) || !nzchar(sn)) return(NULL)

  DBI::dbGetQuery(
    con,
    "
    SELECT id,
           any_value(scientificName)                AS scientificName,
           max(vernacularName)                      AS vernacularName,
           any_value(individualCount)               AS individualCount,
           any_value(longitudeDecimal)              AS longitudeDecimal,
           any_value(latitudeDecimal)               AS latitudeDecimal,
           any_value(coordinateUncertaintyInMeters) AS coordinateUncertaintyInMeters,
           any_value(continent)                     AS continent,
           any_value(country)                       AS country,
           any_value(stateProvince)                 AS stateProvince,
           min(eventDate)                           AS eventDate,
           min(nullif(accessURI, ''))               AS photo,
           count(DISTINCT nullif(accessURI, ''))    AS n_photos
    FROM occurence
    WHERE scientificName = ?
      AND longitudeDecimal IS NOT NULL
      AND latitudeDecimal IS NOT NULL
    GROUP BY id
    ORDER BY eventDate
    ",
    params = list(sn)
  )
}

# Totals for the header.
get_dataset_stats <- function(con) {
  DBI::dbGetQuery(
    con,
    "
    SELECT count(DISTINCT id)             AS n_obs,
           count(DISTINCT scientificName) AS n_species,
           count(DISTINCT country)        AS n_countries
    FROM occurence
    "
  )
}

# Bind the query functions to one connection and cache their results in
# memory, so repeated searches and re-selected species cost nothing.
make_queries <- function(con, max_mb = 100) {
  cache <- cachem::cache_mem(max_size = max_mb * 1024^2)
  list(
    suggestions = memoise::memoise(function(text) get_suggestions(con, text), cache = cache),
    species     = memoise::memoise(function(sn) get_data(con, sn), cache = cache)
  )
}

# -----------------------------------------------------------------------------
# Dataset-wide context, computed once at startup. Per-species numbers are
# shown against these so readers can tell a real pattern from recording effort.
get_context <- function(con) {
  ranks <- DBI::dbGetQuery(
    con,
    "SELECT scientificName, count(DISTINCT id) AS n_obs
     FROM occurence GROUP BY 1 ORDER BY n_obs DESC"
  )
  per_obs <- "
    SELECT id, min(eventDate) AS d, any_value(country) AS country
    FROM occurence GROUP BY id"
  years <- DBI::dbGetQuery(
    con, paste("SELECT year(d) AS year, count(*) AS n FROM (", per_obs, ") GROUP BY 1 ORDER BY 1")
  )
  months <- DBI::dbGetQuery(
    con, paste("SELECT month(d) AS month, count(*) AS n FROM (", per_obs, ") GROUP BY 1 ORDER BY 1")
  )
  top_country <- DBI::dbGetQuery(
    con, paste("SELECT country, count(*) AS n FROM (", per_obs, ") GROUP BY 1 ORDER BY n DESC LIMIT 1")
  )
  last_date <- DBI::dbGetQuery(con, "SELECT max(eventDate) AS d FROM occurence")$d
  list(
    last_date   = last_date,
    rank        = stats::setNames(seq_len(nrow(ranks)), ranks$scientificName),
    n_species   = nrow(ranks),
    year_share  = stats::setNames(years$n / sum(years$n), years$year),
    month_share = tabulate(rep(months$month, months$n), 12) / sum(months$n),
    top_country = top_country$country,
    top_country_share = top_country$n / sum(years$n)
  )
}
