# R/mod_map.R
mod_map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    leafletOutput(ns("map"), height = 375),
    uiOutput(ns("map_message"))
  )
}

mod_map_server <- function(id, occurrences, selected_taxon) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ---------------- Base map (render once) ----------------
    output$map <- renderLeaflet({
      leaflet() |>
        addProviderTiles("CartoDB.Positron") |>
        setView(lng = 19.1451, lat = 51.9194, zoom = 6)  # Poland
    })
    
    # ---------------- Source data reactive -----------------
    df_react <- reactive(occurrences())
    
    # ---------------- Helpers -----------------
    `%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
    
    is_img_url <- function(x) {
      x <- x %||% ""
      nzchar(x) &&
        grepl("^https?://", x, ignore.case = TRUE) &&
        grepl("\\.(jpe?g|png|gif)(\\?.*)?$", x, ignore.case = TRUE)
    }
    
    upgrade_to_https <- function(u) sub("^http://", "https://", u, ignore.case = TRUE)
    
    # Proxy to avoid mixed-content/hotlink blocks (works without referrer)
    proxy_img <- function(u) {
      if (!nzchar(u)) return("")
      # strip scheme for weserv and URL-encode
      u2 <- sub("^https?://", "", sub("^http://", "", u, ignore.case = TRUE), ignore.case = TRUE)
      paste0("https://images.weserv.nl/?url=", utils::URLencode(u2, reserved = TRUE))
    }
    
    # Build the <img> HTML with an automatic proxy fallback if the direct load fails
    build_img_html <- function(url) {
      if (!nzchar(url)) return("")
      url <- upgrade_to_https(url)
      if (!is_img_url(url)) return("")
      
      # Escape for attribute safety
      url_esc   <- htmltools::htmlEscape(url)
      proxy_src <- htmltools::htmlEscape(proxy_img(url))
      
      # onerror swaps to proxy if the host blocks hotlinking (403) or similar
      sprintf(
        '<br><img src="%s" alt="Specimen photo" loading="lazy"
           referrerpolicy="no-referrer" crossorigin="anonymous"
           style="max-width:220px;max-height:160px;display:block;margin-top:6px;border-radius:8px;"
           onerror="if (this.src!==\'%s\'){this.src=\'%s\';}else{this.style.display=\'none\';}"/>',
        url_esc, proxy_src, proxy_src
      )
    }
    
    # ---------------- Jitter points -----------------
    jitter_coords <- function(lon, lat, eps = 0.0008) {
      key <- paste(round(lon, 5), round(lat, 5))
      dup_idx <- ave(seq_along(key), key, FUN = function(i) if (length(i) > 1) i else 0)
      jlon <- lon; jlat <- lat
      dup_groups <- split(which(dup_idx != 0), key[dup_idx != 0])
      for (g in dup_groups) {
        k <- seq_along(g)
        ang <- (k * 2 * pi / (length(g) + 1))
        jlon[g] <- lon[g] + cos(ang) * eps
        jlat[g] <- lat[g] + sin(ang) * eps
      }
      list(lon = jlon, lat = jlat)
    }
    
    
    # ---------------- Plot markers -----------------
    observe({
      df <- df_react()
      
      # --- No data selected yet ---
      if (is.null(df) || !nrow(df)) {
        leafletProxy("map", session = session) %>%
          clearMarkers() %>%
          clearMarkerClusters()
        output$map_message <- renderUI({
          div(class = "text-muted fst-italic", "Dots on map have been removed. Select another species for dots to reappear.")
        })
        return(invisible())
      }
      
      lon <- get_num_col(df, "longitudeDecimal")
      lat <- get_num_col(df, "latitudeDecimal")
      idx <- which(!is.na(lon) & !is.na(lat) & is.finite(lon) & is.finite(lat))
      
      if (length(idx) == 0) {
        leafletProxy("map", session = session) %>%
          clearMarkers() %>%
          clearMarkerClusters()
        output$map_message <- renderUI({
          div(class = "text-muted fst-italic", "No records for this selection were found.")
        })
        return(invisible())
      }
      
      output$map_message <- renderUI({ NULL })
      
      vern      <- get_chr_col(df, "vernacularName")[idx]
      sci       <- get_chr_col(df, "scientificName")[idx]
      sp        <- get_chr_col(df, "stateProvince")[idx]
      unc       <- get_chr_col(df, "coordinateUncertaintyInMeters")[idx]
      dte       <- get_chr_col(df, "eventDate")[idx]
      continent <- get_chr_col(df, "continent")[idx]
      country   <- get_chr_col(df, "country")[idx]
      accessURI <- get_chr_col(df, "accessURI")[idx]  # image url (e.g., "https://observation.org/photos/743641.jpg")
      
      df_plot <- data.frame(
        lon = lon[idx],
        lat = lat[idx],
        vern = vern,
        sci  = sci,
        date = dte,
        sp   = ifelse(sp=="", "NA", sp),
        unc  = unc,
        continent = continent,
        country = country,
        accessURI = accessURI,
        stringsAsFactors = FALSE
      )
      
      jit <- jitter_coords(df_plot$lon, df_plot$lat, eps = 0.0006)
      df_plot$lon_j <- jit$lon
      df_plot$lat_j <- jit$lat
      
      vernSafe <- htmltools::htmlEscape(df_plot$vern)
      sciSafe  <- htmltools::htmlEscape(df_plot$sci)
      hasVern  <- !is.na(vernSafe) & nzchar(vernSafe)
      nameHtml <- ifelse(
        hasVern,
        sprintf("<b>%s</b> — <i>%s</i>", vernSafe, sciSafe),
        sprintf("<i>%s</i>", sciSafe)
      )
      
      # Image + link pieces
      imgHtml  <- vapply(df_plot$accessURI, build_img_html, character(1))[[1]]
      linkHtml <- ifelse(
        nzchar(df_plot$accessURI),
        sprintf('<br><a href="%s" target="_blank" rel="noopener">Open image</a>',
                htmltools::htmlEscape(upgrade_to_https(df_plot$accessURI))),
        ""
      )
      
      df_plot$popup <- sprintf(
        "%s<br/>Date: %s<br/>Longitude: %s<br/>Latitude: %s<br/>State/Province: %s<br/>Coordinate uncertainty (m): %s<br/>Country: %s<br/>Continent: %s%s",
        nameHtml,
        htmltools::htmlEscape(df_plot$date),
        htmltools::htmlEscape(df_plot$lon),
        htmltools::htmlEscape(df_plot$lat),
        htmltools::htmlEscape(df_plot$sp),
        htmltools::htmlEscape(df_plot$unc),
        htmltools::htmlEscape(df_plot$country),
        htmltools::htmlEscape(df_plot$continent),
        linkHtml
      )
      
      lp <- leafletProxy("map", session = session, data = df_plot) %>%
        clearMarkers() %>%
        clearMarkerClusters() %>%
        addCircleMarkers(
          lng = ~lon_j, lat = ~lat_j, radius = 6,
          stroke = T, fillOpacity = 0.6, weight = 1,
          # IMPORTANT: treat popup as HTML
          popup = lapply(df_plot$popup, htmltools::HTML),
          popupOptions = popupOptions(maxWidth = 280),
          clusterOptions = markerClusterOptions()
        )
      
      if (nrow(df_plot) >= 2) {
        rng_lon <- range(df_plot$lon, na.rm = TRUE)
        rng_lat <- range(df_plot$lat, na.rm = TRUE)
        if (diff(rng_lon) > 0 && diff(rng_lat) > 0) {
          lp %>% fitBounds(rng_lon[1], rng_lat[1], rng_lon[2], rng_lat[2])
        } else {
          lp %>% setView(df_plot$lon[1], df_plot$lat[1], zoom = 10)
        }
      } else {
        lp %>% setView(df_plot$lon[1], df_plot$lat[1], zoom = 10)
      }
    })
  })
}
