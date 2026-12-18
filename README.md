# Species Explorer · 🌿 Shiny + 🦆 DuckDB + 🗺️ Leaflet

An R Shiny app for exploring GBIF wildlife observations: search any of 17,102 species, see where it has been recorded on an interactive map, and see when it is recorded, by year and by month, compared with every species in the dataset.

Live app: http://jakeklyn.shinyapps.io/species-explorer

---

## 🚀 Quick start

```r
install.packages(c(
  "shiny", "bslib", "leaflet", "plotly", "htmltools", "htmlwidgets",
  "DBI", "duckdb", "memoise", "cachem", "shinycssloaders", "testthat", "withr"
))

shiny::runApp(".")
```

The app opens on an example species (Common Buzzard), so there is something to look at straight away.

**Data:** `data/my_database.duckdb` with a table named `occurence` (note the spelling), one row per photo. Set `SPECIES_DB_PATH` to use a different file.

---

## 🧭 Project structure

```
.
├─ app.R                 # layout, species banner, wiring between modules
├─ R/                    # sourced automatically by Shiny
│  ├─ db.R               # DuckDB connection, queries, caching, dataset baselines
│  ├─ utils.R            # pure helpers: popups, images, bounds, summaries, sparkline
│  ├─ mod_search.R       # search box, suggestions, quick picks
│  ├─ mod_map.R          # Leaflet map with clustered markers
│  └─ mod_timeline.R     # charts by year and by month, with written insights
├─ www/styles.css        # all styling
├─ app_cache/            # compiled theme and fonts (made by the app)
├─ data/                 # the DuckDB file
├─ jobs/data_prep.Rmd    # builds the DuckDB file
└─ tests/testthat/       # unit tests for queries and helpers
```

Run the tests:

```r
testthat::test_dir("tests/testthat")
```

---

## 📊 Data visualization design

The charts follow established data-visualization principles:

- **Context for every number (Stephen Few).** Each headline figure has a comparison next to it: the species' rank among all 17,102 species, photos per record, and how concentrated its records are in one country.
- **Honest comparisons (Alberto Cairo).** Most records come from 2014–15, from the Netherlands, and from spring and summer. Raw counts would mostly show when and where people were recording. Each chart therefore plots the species' *share* of its records next to a grey baseline for all species, and a sentence above each chart says what the comparison shows. The map caption notes that dots show where people reported the species, not its full range.
- **Data-ink (Edward Tufte).** Plain numbers instead of decorative icon tiles, a word-sized sparkline next to the record count, recessive gridlines, a direct label on the peak bar only, and one hue for map clusters (size and the printed count carry the quantity).
- **No dual axes.** Both series in a chart share one percentage axis.

---

## ⚡ Performance

- One read-only DuckDB connection for the life of the app.
- Query results are cached in memory (`memoise` + `cachem`).
- Species data is collapsed to one row per observation in SQL, not per photo.
- Dataset-wide baselines are computed once at startup.
- The opening photo loads with the page, and the next "Another photo" is fetched ahead of the click.
- Map popups are built when a dot is clicked, instead of sending thousands up front.
- Charts use plotly's "basic" bundle, about a third of the full one.
- The compiled theme and fonts ship in `app_cache/`, so a newly woken server doesn't rebuild them.
- The deployed app ships with ~500k rows to fit shinyapps.io bundle limits; the same code scales to tens of GB on stronger infrastructure.

---

## 📦 Deployment (shinyapps.io)

```r
install.packages("rsconnect")
rsconnect::deployApp()
```

Keep the `.duckdb` file and `app_cache/` in the bundle, since the app reads them at startup. Exclude `.git/`, `.Rproj.user/` and `tests/` with a `.rsconnectignore` if you like.

---

## 🧪 Notes

- **Basemap:** CARTO's free basemaps now require an API key, so the map uses Esri's keyless light gray canvas.
- **Photos:** resized, cached copies come from the `images.weserv.nl` proxy, because observation.org is slow to answer. If the proxy fails, the original loads instead.
- **Search:** `ILIKE` with `%` and `_` escaped, so typed characters match literally. Prefix matches rank first, then the most-recorded species.
