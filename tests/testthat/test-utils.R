test_that("search_status reports no results for a real query", {
  expect_equal(search_status("", 0), "empty")
  expect_equal(search_status(NULL, 0), "empty")
  expect_equal(search_status("a", 0), "too_short")
  expect_equal(search_status("zzzzqq", 0), "none")
  expect_equal(search_status("heron", 5), "ok")
})

test_that("popups include each row's own photo", {
  df <- data.frame(
    scientificName = c("A a", "B b"), vernacularName = c("Ay", ""),
    stateProvince = c("Utrecht", NA), country = c("The Netherlands", "France"),
    eventDate = as.Date(c("2014-05-01", NA)), coordinateUncertaintyInMeters = c(10L, NA),
    latitudeDecimal = c(52, 48), longitudeDecimal = c(5, 2),
    photo = c("http://observation.org/photos/1.jpg", NA), n_photos = c(2, 0)
  )
  p <- build_popups(df)
  expect_length(p, 2)
  expect_match(p[1], "https://observation.org/photos/1.jpg", fixed = TRUE)
  expect_match(p[1], "1 of 2", fixed = TRUE)
  expect_no_match(p[2], "<img", fixed = TRUE)
  expect_match(p[2], "<i>B b</i>", fixed = TRUE)
})

test_that("popups escape HTML in data", {
  df <- data.frame(
    scientificName = "<script>x</script>", vernacularName = "",
    stateProvince = NA, country = "X", eventDate = as.Date("2014-05-01"),
    coordinateUncertaintyInMeters = NA, latitudeDecimal = 1, longitudeDecimal = 1,
    photo = NA, n_photos = 0
  )
  expect_no_match(build_popups(df), "<script>", fixed = TRUE)
})

test_that("img_html has no crossorigin attribute (it blocks observation.org photos)", {
  h <- img_html("https://observation.org/photos/1.jpg")
  expect_no_match(h, "crossorigin", fixed = TRUE)
  expect_equal(img_html(c(NA, "not a url")), c("", ""))
})

test_that("focus_bounds ignores far-away outliers", {
  lon <- c(rep(5, 50), 100); lat <- c(rep(52, 50), -30)
  b <- focus_bounds(lon, lat)
  expect_lt(b$lng2, 10)
  expect_gt(b$lat1, 50)
})

test_that("count_by_year uses whole years and fills gaps", {
  agg <- count_by_year(as.Date(c("2010-01-01", "2010-06-01", "2012-03-03")))
  expect_equal(agg$year, 2010:2012)
  expect_equal(agg$n, c(2, 0, 1))
})

test_that("count_by_month always has 12 months", {
  agg <- count_by_month(as.Date(c("2010-01-01", "2011-01-05", "2012-07-03")))
  expect_equal(nrow(agg), 12)
  expect_equal(agg$n[c(1, 7)], c(2, 1))
})

test_that("summarise_species copes with no data", {
  expect_equal(summarise_species(NULL)$n_obs, 0)
})

test_that("count_by_year rescales the baseline to the species' own years", {
  base <- c("2009" = 0.1, "2010" = 0.3, "2011" = 0.1, "2020" = 0.5)
  agg <- count_by_year(as.Date(c("2010-01-01", "2011-01-01")), base)
  expect_equal(agg$year, 2010:2011)
  expect_equal(sum(agg$base), 1)
  expect_equal(agg$base, c(0.75, 0.25))
  expect_equal(sum(agg$share), 1)
})

test_that("year_insight flags a peak shared with the whole dataset", {
  agg <- data.frame(year = 2013:2015, n = c(20, 160, 20), share = c(.1, .8, .1), base = c(.2, .6, .2))
  expect_match(year_insight(agg), "recording effort")
  agg$base <- c(.6, .2, .2)
  expect_match(year_insight(agg), "dataset as a whole peaks in 2013")
})

test_that("month_insight names the peak and an over-represented month", {
  agg <- count_by_month(as.Date(c(rep("2014-02-01", 60), rep("2014-07-01", 40))), rep(1 / 12, 12))
  msg <- month_insight(agg)
  expect_match(msg, "Most often recorded in February")
  expect_match(msg, "over-represented in February")
})

test_that("insights refuse to describe a pattern in too few records", {
  few <- count_by_month(as.Date(rep("2014-02-01", 3)), rep(1 / 12, 12))
  expect_equal(month_insight(few), "Only 3 dated records, too few to read a pattern into.")
  one <- count_by_year(as.Date("1988-05-01"), c("1988" = 1))
  expect_equal(year_insight(one), "Only 1 dated record, too few to read a pattern into.")
})

test_that("insights flag chance below ENOUGH_RECORDS, not above", {
  mid <- data.frame(year = 2013:2015, n = c(5, 40, 5), share = c(.1, .8, .1), base = c(.2, .6, .2))
  expect_match(year_insight(mid), "Based on 50 dated records, so small differences may be chance.")
  big <- transform(mid, n = n * 10)
  expect_false(grepl("chance", year_insight(big)))
})

test_that("a month needs MIN_MONTH_N records to be called over-represented", {
  d <- as.Date(c(rep("2014-07-01", 40), rep("2014-01-01", 5)))  # Jan: 5 records only
  base <- c(0.01, rep(0.99 / 11, 11))
  expect_false(grepl("over-represented in January", month_insight(count_by_month(d, base))))
})

test_that("nice_year_step keeps year labels to 7 or fewer", {
  expect_equal(nice_year_step(6), 1)
  expect_equal(nice_year_step(28), 5)   # White Stork: 1988-2015
  expect_equal(nice_year_step(52), 10)
  for (n in c(1, 7, 15, 40, 80, 300)) expect_lte(ceiling(n / nice_year_step(n)), 7)
})

test_that("chart_source states source, n and recency", {
  expect_equal(chart_source(1006, as.Date("2019-08-13")),
               "Source: GBIF (mostly observation.org) · n = 1,006 dated records · records through Aug 2019")
  expect_equal(chart_source(1), "Source: GBIF (mostly observation.org) · n = 1 dated record")
})

test_that("sparkline_svg marks the peak and needs 2+ years", {
  expect_equal(sparkline_svg(c(2010, 2010)), "")
  svg <- sparkline_svg(c(2010, 2011, 2011, 2012))
  expect_match(svg, "<polyline", fixed = TRUE)
  expect_match(svg, "peaking in 2011", fixed = TRUE)
})

test_that("rank_label gives context", {
  expect_equal(rank_label(1, 17102), "#1 of 17,102 species")
  expect_equal(rank_label(150, 17102), "#150 of 17,102 species (top 1%)")
  expect_equal(rank_label(NA, 10), "")
})
