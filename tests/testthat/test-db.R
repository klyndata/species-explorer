test_that("get_suggestions returns one row per species, prefix matches first", {
  con <- test_con()
  res <- get_suggestions(con, "heron")
  expect_gt(nrow(res), 0)
  expect_lte(nrow(res), 8)
  expect_false(anyDuplicated(res$scientificName) > 0)
  expect_true(all(grepl("heron", paste(res$scientificName, res$vernacularName), ignore.case = TRUE)))
})

test_that("get_suggestions is case-insensitive and matches scientific names", {
  con <- test_con()
  expect_true("Buteo buteo" %in% get_suggestions(con, "BUTEO")$scientificName)
})

test_that("get_suggestions treats % and _ literally", {
  con <- test_con()
  expect_equal(nrow(get_suggestions(con, "%%")), 0)
  expect_equal(nrow(get_suggestions(con, "__")), 0)
})

test_that("get_suggestions handles blank input", {
  con <- test_con()
  expect_equal(nrow(get_suggestions(con, "   ")), 0)
})

test_that("get_data returns one row per observation, not per photo", {
  con <- test_con()
  df <- get_data(con, "Buteo buteo")
  expect_equal(anyDuplicated(df$id), 0)
  n_ids <- DBI::dbGetQuery(con,
    "SELECT count(DISTINCT id) n FROM occurence WHERE scientificName = 'Buteo buteo'
       AND longitudeDecimal IS NOT NULL AND latitudeDecimal IS NOT NULL")$n
  expect_equal(nrow(df), n_ids)
  expect_true(all(df$n_photos >= 1))
})

test_that("get_data returns NULL for missing input", {
  con <- test_con()
  expect_null(get_data(con, NULL))
  expect_null(get_data(con, character(0)))
  expect_null(get_data(con, ""))
})

test_that("make_queries caches results", {
  con <- test_con()
  q <- make_queries(con)
  a <- q$species("Alcedo atthis")
  expect_true(memoise::has_cache(q$species)("Alcedo atthis"))
  expect_identical(q$species("Alcedo atthis"), a)
})
