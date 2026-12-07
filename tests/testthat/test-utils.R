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
  agg <- data.frame(year = 2013:2015, n = c(1, 8, 1), share = c(.1, .8, .1), base = c(.2, .6, .2))
  expect_match(year_insight(agg), "recording effort")
  agg$base <- c(.6, .2, .2)
  expect_match(year_insight(agg), "dataset as a whole peaks in 2013")
})

test_that("month_insight names the peak and an over-represented month", {
  agg <- count_by_month(as.Date(c(rep("2014-02-01", 6), rep("2014-07-01", 4))), rep(1 / 12, 12))
  msg <- month_insight(agg)
  expect_match(msg, "Most often recorded in February")
  expect_match(msg, "over-represented in February")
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
