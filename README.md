# appsilon_demo · 🌿 Shiny + 🦆 DuckDB + 🗺️ Leaflet

An R Shiny app that uses **DuckDB** for fast, local queries and shows results on an interactive **Leaflet** map with rich popups.

Link To Live App: http://jakeklyn.shinyapps.io/appsilon_demo

> **For future developers:** how the app is structured, how to run it locally, how data flows, how to test, and how to deploy.

---

## 🚀 Quick Start

```r
# 1) Install deps (prefer `renv::restore()` if renv is present)
install.packages(c(
  "shiny","bslib","leaflet","htmltools","shinycssloaders",
  "DBI","duckdb","dplyr","tidyr","stringr"
))

# 2) Run the app from the project root
shiny::runApp(".")
```

> **Data requirement:** place a DuckDB file at `data/my_database.duckdb` with a table named `occurence` (note spelling).

---

## ✨ Highlights

### 🎨 UI
- Built with **`bslib`** for a clean, responsive interface and easy theming.

### ⚡ Performance
- Queries run against a local **DuckDB** file for speed.
- The deployed app ships with ~**500k rows** to respect shinyapps.io bundle limits.
- The codebase scales to **tens of GB** on stronger infrastructure (your own server, external storage, or DuckDB extensions).

### 🧩 JavaScript
- Custom popup logic provides richer point details, including a **photo link** (and image embed where allowed).

---

## 🧭 Project Structure (suggested)

```
.
├─ app.R                         # or server.R/ui.R
├─ R/
│  ├─ mod_map.R                  # Leaflet map module (popups w/ images)
│  ├─ mod_timeline.R             # Plotly timeline chart
│  ├─ util_functions.R             # contains functions for the app
│  └─ mod_search.R               # Search/suggestions module
├─ data/
│  └─ my_database.duckdb         # DuckDB with table `occurence`
├─ jobs/                          # static assets (css/js/images)
│  ├─ data_prep.Rmd             # Creates the duckdb file, if needed
├─ test/                          # static assets (css/js/images)
│  ├─ testthat                  # Contains a script with all the unit tests
└─ README.md
```

---

## 🧪 Tips & Gotchas

- **Case-insensitive search:** when building `LIKE` patterns, use `UPPER()` and precompute patterns like `"%TERM%"`, `"%TERM"`, and `"TERM%"`.
- **Popups with images:** ensure popup content is rendered as real HTML (`htmltools::HTML`) and consider adding `referrerpolicy="no-referrer"` to `<img>` tags if hosts block hotlinking.
- **Bundle size (shinyapps.io):** keep the DuckDB file small for deployment; host larger data elsewhere or on a beefier server.

---

## 📦 Deployment (shinyapps.io)

Add a `.rsconnectignore` next to `app.R` to keep uploads lean:

```gitignore
# .rsconnectignore
.git/
*.Rproj
.Rproj.user/
.Rhistory
.RData

# heavy/local-only assets
data-raw/
*.csv
*.tsv
*.parquet
*.feather
*.duckdb

# optional
tests/
docs/
node_modules/
dist/
```

Then:

```r
install.packages("rsconnect")
options(rsconnect.http.timeout = 600)  # optional: longer upload window
rsconnect::deployApp()
```

---

## 🛠️ Tech Stack

- **R Shiny** (web app)
- **DuckDB** (fast local SQL)
- **Leaflet** (interactive maps)
- **bslib** (theme & layout)
- **htmltools**, **shinycssloaders**, **dplyr/tidyr/stringr** (glue + UX)

---

