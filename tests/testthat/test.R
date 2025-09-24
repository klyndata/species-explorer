testthat::test_that("Suggestion Logic", {
  #setwd('tests/testthat')
  library(duckdb)
  db_file <- "../../data/my_database.duckdb"
  con <- dbConnect(duckdb(db_file, read_only = TRUE))
  
  q <- dbSendQuery(
    con,
    "
  (SELECT DISTINCT scientificName, vernacularName
   FROM occurence
   WHERE scientificName LIKE ? OR scientificName LIKE ? OR scientificName LIKE ?
   LIMIT 4)

  UNION

  (SELECT DISTINCT scientificName, vernacularName
   FROM occurence
   WHERE vernacularName LIKE ? OR vernacularName LIKE ? OR vernacularName LIKE ?
   LIMIT 4)
  "
  )
  
  dbBind(q,
         list("%brown%", "%brown", "brown%", "%brown%", "%brown", "brown%"))
  res <- dbFetch(q)
  dbClearResult(q)
  dbDisconnect(con, shutdown = TRUE)
  testthat::expect_equal(nrow(res), 4)
})

# ----------------------------------------------------------------------------
testthat::test_that("Test get_data() function", {
  library(duckdb)
  db_file <- "../../data/my_database.duckdb"
  con <- dbConnect(duckdb(db_file, read_only = TRUE))
  sn = "Nemoura cinerea"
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
  testthat::expect_equal(nrow(res), 7)
})
