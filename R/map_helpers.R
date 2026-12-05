# Geographic space (leaflet) helpers

format_selected_popups <- function(selected_df, n_priority = 0L) {
  n_rows <- nrow(selected_df)
  if (n_rows == 0L) {
    return(character(0))
  }
  status <- classify_selected_sites(selected_df, n_priority)
  sprintf(
    paste0(
      "<b>Site ID:</b> %s<br/>",
      "<b>Row:</b> %d<br/>",
      "<b>Status:</b> %s<br/>",
      "<b>Block:</b> %s<br/>",
      "<b>Lat, Lon:</b> %.4f, %.4f"
    ),
    selected_df$site_id,
    seq_len(n_rows),
    status,
    selected_df$Block,
    selected_df$Latitude,
    selected_df$Longitude
  )
}

add_accessible_markers <- function(map, accessible_df) {
  if (nrow(accessible_df) == 0L) {
    return(map)
  }
  leaflet::addCircleMarkers(
    map,
    lng = accessible_df$Longitude,
    lat = accessible_df$Latitude,
    radius = 3,
    stroke = FALSE,
    fillColor = COLOR_ACCESSIBLE_MAP,
    fillOpacity = 0.45,
    group = GROUP_ACCESSIBLE
  )
}

add_selected_markers <- function(map, selected_df, n_priority = 0L) {
  if (nrow(selected_df) == 0L) {
    return(map)
  }
  status <- classify_selected_sites(selected_df, n_priority)
  is_priority <- status == "Priority/Sampled"
  fill_colors <- ifelse(is_priority, COLOR_PRIORITY, COLOR_PLANNED)
  radii <- ifelse(is_priority, 6.5, 5)
  popups <- format_selected_popups(selected_df, n_priority)

  leaflet::addCircleMarkers(
    map,
    lng = selected_df$Longitude,
    lat = selected_df$Latitude,
    layerId = selected_df$site_id,
    radius = radii,
    color = "#222222",
    weight = 1,
    opacity = 0.9,
    fillColor = fill_colors,
    fillOpacity = 0.9,
    popup = popups,
    group = GROUP_SELECTED
  )
}

build_base_map <- function(accessible_df,
                           selected_df = NULL,
                           n_priority = 0L) {
  map <- leaflet::leaflet(
    options = leaflet::leafletOptions(preferCanvas = TRUE)
  ) |>
    leaflet::addProviderTiles(
      "OpenStreetMap",
      group = "OpenStreetMap"
    ) |>
    leaflet::addProviderTiles(
      "Esri.WorldImagery",
      group = "Esri.WorldImagery"
    ) |>
    leaflet::fitBounds(
      lng1 = min(accessible_df$Longitude, na.rm = TRUE),
      lat1 = min(accessible_df$Latitude, na.rm = TRUE),
      lng2 = max(accessible_df$Longitude, na.rm = TRUE),
      lat2 = max(accessible_df$Latitude, na.rm = TRUE)
    ) |>
    leaflet::addLayersControl(
      baseGroups = c(
        "OpenStreetMap",
        "Esri.WorldImagery"
      ),
      options = leaflet::layersControlOptions(collapsed = TRUE)
    )

  if (!is.null(selected_df) && nrow(selected_df) > 0L) {
    map <- add_selected_markers(map, selected_df, n_priority = n_priority)
  }

  map
}
