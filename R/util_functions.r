make_patterns <- function(term) {
  c(
    paste0("%", term, "%"),
    # contains
    paste0("%", term),
    # ends with
    paste0(term, "%")        # starts with
  )
}

# -----------------------------------------------------------------------------
get_suggestions <- function(text_typed, filters) {
  db_file <- "data/my_database.duckdb"
  con <- dbConnect(duckdb(db_file, read_only = TRUE))
  
  q <- dbSendQuery(
    con,
    "
  (SELECT DISTINCT scientificName, vernacularName
   FROM occurence
   WHERE upper(scientificName) LIKE upper(?) OR upper(scientificName) LIKE upper(?) OR upper(scientificName) LIKE upper(?)
   LIMIT 4)

  UNION

  (SELECT DISTINCT scientificName, vernacularName
   FROM occurence
   WHERE upper(vernacularName) LIKE upper(?) OR upper(vernacularName) LIKE upper(?) OR upper(vernacularName) LIKE upper(?)
   LIMIT 4)
  "
  )
  
  like_string <- make_patterns(toupper(text_typed))
  
  dbBind(q, as.list(rep(like_string, 2)))
  res <- dbFetch(q) %>% distinct() %>% mutate(label = ifelse(
    vernacularName != "",
    paste0(vernacularName, " - ", scientificName),
    scientificName
  )) %>% distinct()
  dbClearResult(q)
  dbDisconnect(con, shutdown = TRUE)
  return(res)
}

# -----------------------------------------------------------------------------
get_data <- function(sn, filters) {
  db_file <- "data/my_database.duckdb"
  con <- dbConnect(duckdb(db_file, read_only = TRUE))
  
  q <- dbSendQuery(
    con,
    "
SELECT DISTINCT id, scientificName, vernacularName, individualCount, longitudeDecimal, latitudeDecimal, coordinateUncertaintyInMeters, continent, country, stateProvince, eventDate, accessURI
FROM occurence AS o
WHERE scientificName = ?
  AND longitudeDecimal IS NOT NULL
  AND latitudeDecimal IS NOT NULL;
  "
  )
  
  dbBind(q, ifelse(is.null(sn), "", sn))
  res <- dbFetch(q)
  dbClearResult(q)
  dbDisconnect(con, shutdown = TRUE)
  return(res)
}

get_chr_col <- function(d, nm) {
  vapply(seq_len(nrow(d)), function(i) {
    val <- d[[nm]][[i]]
    if (is.null(val) || length(val) == 0 || (length(val) == 1 && is.na(val))) NA_character_
    else as.character(val)[1]
  }, character(1))
}
get_num_col <- function(d, nm) {
  vapply(seq_len(nrow(d)), function(i) {
    val <- d[[nm]][[i]]
    if (is.null(val) || length(val) == 0 || (length(val) == 1 && is.na(val))) NA_real_
    else suppressWarnings(as.numeric(val[1]))
  }, numeric(1))
}

safe_event_year <- function(x) {
  x <- as.character(x)
  
  # 1) Fast path: x is just a 4-digit year
  y <- suppressWarnings(as.integer(x))
  this_year <- year(Sys.Date())
  y[!(y >= 1500 & y <= this_year)] <- NA_integer_
  
  # 2) Try parsing common date/datetime formats where still NA
  idx <- is.na(y)
  if (any(idx)) {
    dt <- suppressWarnings(parse_date_time(
      x[idx],
      orders = c(
        "Y", "Ymd", "Y-m-d", "Y/m/d",
        "mdY", "m/d/Y", "dmy", "d/m/Y",
        "Ymd HMS", "Y-m-d HMS", "Ymd HM", "Y-m-d HM"
      ),
      truncated = 3, quiet = TRUE
    ))
    y[idx] <- year(dt)
  }
  
  # 3) Fallback: extract a plausible 4-digit year with regex
  idx <- is.na(y)
  if (any(idx)) {
    yr_str <- str_extract(x[idx], "\\b(1[6-9]\\d{2}|20\\d{2}|2100)\\b")
    y[idx] <- suppressWarnings(as.integer(yr_str))
  }
  
  # 4) Final sanity clamp
  y[!(y >= 1500 & y <= this_year)] <- NA_integer_
  y
}
