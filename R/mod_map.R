# R/mod_map.R — observation map

# Clusters drawn in the app's colours, sized by how many points they hold.
CLUSTER_ICON_JS <- htmlwidgets::JS("
  function(cluster) {
    var n = cluster.getChildCount();
    var size = n < 10 ? 'sm' : n < 100 ? 'md' : 'lg';  // one hue; size encodes count
    return new L.DivIcon({
      html: '<div><span>' + n.toLocaleString() + '</span></div>',
      className: 'marker-cluster sx-cluster sx-cluster-' + size,
      iconSize: size === 'sm' ? new L.Point(32, 32) : size === 'md' ? new L.Point(40, 40) : new L.Point(50, 50)
    });
  }
")

mod_map_ui <- function(id) {
  ns <- NS(id)
  div(
    class = "map-wrap",
    leafletOutput(ns("map"), height = "100%"),
    uiOutput(ns("map_message"))
  )
}

mod_map_server <- function(id, occurrences) {
  moduleServer(id, function(input, output, session) {

    # Base map, rendered once. CARTO basemaps now need an API key, so this
    # uses Esri's keyless light gray canvas plus its label layer.
    output$map <- renderLeaflet({
      leaflet(options = leafletOptions(zoomControl = TRUE, worldCopyJump = TRUE)) |>
        addProviderTiles("Esri.WorldGrayCanvas") |>
        addTiles(
          urlTemplate = paste0(
            "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/",
            "World_Light_Gray_Reference/MapServer/tile/{z}/{y}/{x}"
          ),
          options = tileOptions(maxZoom = 16)
        ) |>
        setView(lng = 5.3, lat = 52.2, zoom = 7)  # the Netherlands, where most records are
    })

    # Points to draw (NULL when there is nothing to show).
    plot_data <- reactive({
      df <- occurrences()
      if (is.null(df) || !nrow(df)) return(NULL)
      df <- df[is.finite(df$longitudeDecimal) & is.finite(df$latitudeDecimal), , drop = FALSE]
      if (!nrow(df)) return(NULL)
      df
    })

    output$map_message <- renderUI({
      if (is.null(plot_data())) {
        div(class = "map-message", icon("map-location-dot"),
            "No mapped records for this species.")
      }
    })

    observeEvent(plot_data(), ignoreNULL = FALSE, {
      df <- plot_data()
      proxy <- leafletProxy("map", session = session) |>
        clearPopups() |>
        clearMarkers() |>
        clearMarkerClusters()
      if (is.null(df)) return()

      b <- focus_bounds(df$longitudeDecimal, df$latitudeDecimal)
      proxy |>
        addCircleMarkers(
          data = df,
          lng = ~longitudeDecimal, lat = ~latitudeDecimal, layerId = ~as.character(id),
          radius = 7, stroke = TRUE, color = "#ffffff", weight = 1.5,
          fillColor = "#0b7a75", fillOpacity = 0.85,
          clusterOptions = markerClusterOptions(
            iconCreateFunction = CLUSTER_ICON_JS,
            showCoverageOnHover = FALSE,
            spiderfyOnMaxZoom = TRUE,
            maxClusterRadius = 45
          )
        ) |>
        flyToBounds(b$lng1, b$lat1, b$lng2, b$lat2, options = list(duration = 0.8, maxZoom = 12))
    })

    # Build a popup only when its dot is clicked. Sending all of them up front
    # added about 2 MB to the first load of a common species.
    observeEvent(input$map_marker_click, {
      click <- input$map_marker_click
      df <- plot_data()
      row <- df[as.character(df$id) %in% click$id, , drop = FALSE]
      if (is.null(row) || !nrow(row)) return()
      leafletProxy("map", session = session) |>
        clearPopups() |>
        addPopups(
          lng = click$lng, lat = click$lat, popup = build_popups(row[1, , drop = FALSE]),
          options = popupOptions(maxWidth = 300, minWidth = 240, className = "sx-popup")
        )
    })
  })
}
