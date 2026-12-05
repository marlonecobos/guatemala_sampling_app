# Geographic space (leaflet) helpers

format_selected_popups <- function(selected_df,
                                   n_priority = 0L,
                                   accessible_ids = NULL) {
  n_rows <- nrow(selected_df)
  if (n_rows == 0L) {
    return(character(0))
  }
  status <- classify_selected_sites(
    selected_df,
    n_priority = n_priority,
    accessible_ids = accessible_ids
  )
  sprintf(
    paste0(
      "<b>Site ID:</b> %s<br/>",
      "<b>Row:</b> %d<br/>",
      "<b>Status:</b> %s<br/>",
      "<b>Block:</b> %s<br/>",
      "<b>Lat, Lon:</b> %.4f, %.4f<br/>",
      "<b>PC1, PC2:</b> %s, %s"
    ),
    selected_df$site_id,
    seq_len(n_rows),
    status,
    selected_df$Block,
    selected_df$Latitude,
    selected_df$Longitude,
    sprintf("%.4f", selected_df$PC1),
    sprintf("%.4f", selected_df$PC2)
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

add_selected_markers <- function(map,
                                 selected_df,
                                 n_priority = 0L,
                                 accessible_ids = NULL) {
  if (nrow(selected_df) == 0L) {
    return(map)
  }
  status <- classify_selected_sites(
    selected_df,
    n_priority = n_priority,
    accessible_ids = accessible_ids
  )
  color_map <- c(
    "Priority/Sampled" = COLOR_PRIORITY,
    "Planned" = COLOR_PLANNED,
    "Uploaded" = COLOR_UPLOADED
  )
  radius_map <- c(
    "Priority/Sampled" = 6.5,
    "Planned" = 5,
    "Uploaded" = 5.5
  )
  rank_map <- c(
    "Planned" = 1L,
    "Uploaded" = 2L,
    "Priority/Sampled" = 3L
  )

  fill_colors <- unname(color_map[status])
  radii <- unname(radius_map[status])
  popups <- format_selected_popups(
    selected_df,
    n_priority = n_priority,
    accessible_ids = accessible_ids
  )
  ord <- order(unname(rank_map[status]))

  leaflet::addCircleMarkers(
    map,
    lng = selected_df$Longitude[ord],
    lat = selected_df$Latitude[ord],
    layerId = selected_df$site_id[ord],
    radius = radii[ord],
    color = "#222222",
    weight = 1,
    opacity = 0.9,
    fillColor = fill_colors[ord],
    fillOpacity = 0.9,
    popup = popups[ord],
    group = GROUP_SELECTED
  )
}

add_hover_marker <- function(map, point_row) {
  if (is.null(point_row) || nrow(point_row) == 0L) {
    return(map)
  }
  row <- point_row[1L, , drop = FALSE]
  leaflet::addCircleMarkers(
    map,
    lng = row$Longitude,
    lat = row$Latitude,
    radius = 7,
    color = "#000000",
    weight = 2,
    opacity = 1,
    fillColor = "#000000",
    fillOpacity = 0.9,
    group = GROUP_HOVER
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
    map <- add_selected_markers(
      map,
      selected_df,
      n_priority = n_priority,
      accessible_ids = accessible_df$site_id
    )
  }

  map
}
