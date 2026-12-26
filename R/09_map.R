# Mapa interaktywna (HU-09) i etykiety kierunków.

#' Przesuwa punkt (lat, lon) o zadaną odległość (km) w kierunku azymutu (stopnie 0-360)
offset_latlon <- function(lat, lon, bearing_deg, dist_km) {
  rad <- bearing_deg * pi / 180
  dlat <- (dist_km / 111.32) * cos(rad)
  dlon <- (dist_km / (111.32 * cos(lat * pi / 180))) * sin(rad)
  list(lat = lat + dlat, lon = lon + dlon)
}

#' Zamienia kąt w stopniach na skrót kierunku róży wiatrów (N, NE, E, ...)
deg_to_compass <- function(deg) {
  dirs <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
  idx <- (floor(((deg %% 360) + 22.5) / 45) %% 8) + 1
  dirs[idx]
}

# Metoda jest rejestrowana po załadowaniu skryptów widżetu. Leaflet zachowuje
# pozycję mapy, warstwy i ich ustawienia po każdej aktualizacji rankingu.
init_spot_map <- function() {
  leaflet::leaflet(options = leaflet::leafletOptions(
    minZoom = 3, maxZoom = 14, zoomSnap = 0.25, scrollWheelZoom = FALSE
  )) |>
    leaflet::setView(lng = 1, lat = 43, zoom = 3.5) |>
    htmlwidgets::onRender(
      "function () { LeafletWidget.methods.sgRefreshMap = window.sgRefreshMap; }"
    )
}

# Grupowanie bliskich spotów zależy od skali i rozmiaru mapy w przeglądarce.
# Przesyłamy tylko dane do znaczników i wskazówek dotyczących kierunków.
update_spot_map_proxy <- function(proxy, ranked_df, selected_spot_id = NULL, zoom_to_bounds = FALSE) {
  spots <- list()
  if (!is.null(ranked_df) && nrow(ranked_df)) {
    fields <- c(
      "spot_id", "name", "country", "lat", "lon", "topsis_score", "reject_reason",
      "wave_height", "wave_period", "wave_dir", "wind_speed", "wind_dir", "beach_azimuth"
    )
    spots <- lapply(seq_len(nrow(ranked_df)), function(i) {
      as.list(ranked_df[i, fields, drop = FALSE])
    })
  }
  leaflet::invokeMethod(proxy, NULL, "sgRefreshMap", spots, selected_spot_id, isTRUE(zoom_to_bounds))
}
