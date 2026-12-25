# R/01_api_open_meteo.R
# Klient Open-Meteo API (Marine 1-7 dni + Weather 1-14 dni) oraz hybrydowa estymacja fal dla dni 8-14 (HU-02)

#' Oblicza średnią kołową kątów w stopniach [0, 360)
circular_mean_deg <- function(deg) {
  deg <- deg[!is.na(deg)]
  if (length(deg) == 0) {
    return(NA_real_)
  }
  rad <- deg * pi / 180
  mean_rad <- atan2(mean(sin(rad)), mean(cos(rad)))
  (mean_rad * 180 / pi) %% 360
}

#' Bezpiecznie konwertuje listę JSON (mogącą zawierać NULL) na wektor liczbowy
json_list_to_numeric <- function(x) {
  if (is.null(x)) {
    return(numeric(0))
  }
  vapply(x, function(el) {
    if (is.null(el) || is.na(el)) NA_real_ else as.numeric(el)
  }, numeric(1))
}

#' Wykonuje zapytanie HTTP GET do Open-Meteo i zwraca sparsowaną listę JSON
fetch_open_meteo_json <- function(base_url, query_params, timeout_sec = 12) {
  resp <- httr2::request(base_url) |>
    httr2::req_url_query(!!!query_params) |>
    httr2::req_timeout(timeout_sec) |>
    httr2::req_retry(max_tries = 2) |>
    httr2::req_perform()

  parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)

  # Ujednolicenie: dla 1 spotu Open-Meteo zwraca obiekt z $hourly bezpośrednio,
  # a dla wielu spotów zwraca listę obiektów
  if (!is.null(parsed$hourly)) {
    parsed <- list(parsed)
  }
  parsed
}

#' Przetwarza odpowiedź godzinową Open-Meteo na dzienną ramkę (okno 06:00-20:00)
parse_open_meteo_hourly <- function(parsed_list, spots_df, var_names, dir_vars = character(0)) {
  if (length(parsed_list) != nrow(spots_df)) {
    stop("Liczba odpowiedzi z Open-Meteo nie zgadza się z liczbą spotów w spots_df.")
  }

  spot_tables <- lapply(seq_along(parsed_list), function(i) {
    hourly <- parsed_list[[i]]$hourly
    times_chr <- unlist(hourly$time)

    df <- tibble::tibble(
      spot_id = spots_df$spot_id[i],
      datetime = lubridate::ymd_hm(times_chr, quiet = TRUE)
    )

    for (v in var_names) {
      df[[v]] <- json_list_to_numeric(hourly[[v]])
    }

    df |>
      dplyr::filter(!is.na(.data$datetime)) |>
      dplyr::mutate(
        date = as.Date(.data$datetime),
        hour = lubridate::hour(.data$datetime)
      ) |>
      # Okno dzienne surfingu (06:00 - 20:00)
      dplyr::filter(.data$hour >= 6L, .data$hour <= 20L) |>
      dplyr::group_by(.data$spot_id, .data$date) |>
      dplyr::summarise(
        dplyr::across(
          dplyr::all_of(setdiff(var_names, dir_vars)),
          ~ if (all(is.na(.x))) NA_real_ else mean(.x, na.rm = TRUE)
        ),
        dplyr::across(
          dplyr::all_of(intersect(var_names, dir_vars)),
          ~ circular_mean_deg(.x)
        ),
        .groups = "drop"
      )
  })

  dplyr::bind_rows(spot_tables)
}

#' Hybrydowa estymacja parametrów falowych dla dni 8-14 na bazie prognozy wiatru i dnia 7
estimate_days_8_to_14 <- function(daily_df, spots_df) {
  spot_meta <- spots_df |>
    dplyr::select("spot_id", "region", "beach_azimuth")

  daily_df |>
    dplyr::left_join(spot_meta, by = "spot_id") |>
    dplyr::arrange(.data$spot_id, .data$date) |>
    dplyr::group_by(.data$spot_id) |>
    dplyr::mutate(
      day_index = dplyr::row_number(),
      has_marine = !is.na(.data$wave_height) & !is.na(.data$wave_period),
      # Kotwica z ostatniego pewnego dnia prognozy morskiej (zwykle dzień 7)
      anchor_idx = max(which(.data$has_marine), 1L),
      anchor_wh = .data$wave_height[.data$anchor_idx],
      anchor_wp = .data$wave_period[.data$anchor_idx],
      anchor_wd = .data$wave_dir[.data$anchor_idx],
      anchor_wt = .data$water_temp[.data$anchor_idx],
      # Sezonowa baza regionalna do wygaszania trendu
      base_wh = dplyr::if_else(.data$region == "Polska", 0.55, 1.15),
      base_wp = dplyr::if_else(.data$region == "Polska", 5.5, 9.5),
      # Składowa wiatru wiejącego w stronę wybrzeża (napędzająca lokalną falę wiatrową)
      wind_toward_beach = pmax(0, cos((.data$wind_dir - .data$beach_azimuth) * pi / 180)),
      wind_wave_est = 0.032 * .data$wind_speed * (0.45 + 0.55 * .data$wind_toward_beach),
      days_ahead = pmax(0, .data$day_index - .data$anchor_idx),
      decay_w = exp(-0.30 * .data$days_ahead),
      est_wh = pmax(
        0.15,
        0.50 * (.data$anchor_wh * .data$decay_w + .data$base_wh * (1 - .data$decay_w)) +
          0.50 * .data$wind_wave_est
      ),
      est_wp = pmax(
        3.5,
        .data$anchor_wp * .data$decay_w + .data$base_wp * (1 - .data$decay_w)
      ),
      est_wd = dplyr::if_else(
        !is.na(.data$anchor_wd),
        .data$anchor_wd,
        .data$beach_azimuth
      ),
      is_estimated = !.data$has_marine | .data$day_index > 7L,
      data_source = dplyr::if_else(.data$is_estimated, "hybrid_est", "marine_forecast"),
      wave_height = round(dplyr::if_else(.data$is_estimated, .data$est_wh, .data$wave_height), 2),
      wave_period = round(dplyr::if_else(.data$is_estimated, .data$est_wp, .data$wave_period), 1),
      wave_dir = round(dplyr::if_else(.data$is_estimated, .data$est_wd, .data$wave_dir), 0),
      water_temp = round(dplyr::if_else(is.na(.data$water_temp), .data$anchor_wt, .data$water_temp), 1),
      wind_speed = round(.data$wind_speed, 1),
      wind_dir = round(.data$wind_dir, 0),
      air_temp = round(.data$air_temp, 1)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(
      "spot_id", "date", "day_index",
      "wave_height", "wave_period", "wave_dir", "water_temp",
      "wind_speed", "wind_dir", "air_temp",
      "data_source", "is_estimated"
    )
}

#' Pobiera pełną 14-dniową prognozę (Marine 1-7 + Weather 1-14 + estymacja 8-14) jednym zapytaniem na moduł
fetch_open_meteo_forecast <- function(spots_df, timeout_sec = 12) {
  lats_param <- paste(spots_df$lat, collapse = ",")
  lons_param <- paste(spots_df$lon, collapse = ",")

  # 1. Moduł morski Open-Meteo (dni 1-7)
  marine_vars <- c("wave_height", "wave_period", "wave_direction", "sea_surface_temperature")
  marine_raw <- fetch_open_meteo_json(
    base_url = "https://marine-api.open-meteo.com/v1/marine",
    query_params = list(
      latitude = lats_param,
      longitude = lons_param,
      hourly = paste(marine_vars, collapse = ","),
      forecast_days = 7,
      timezone = "Europe/Warsaw"
    ),
    timeout_sec = timeout_sec
  )
  marine_daily <- parse_open_meteo_hourly(
    parsed_list = marine_raw,
    spots_df = spots_df,
    var_names = marine_vars,
    dir_vars = "wave_direction"
  ) |>
    dplyr::rename(
      wave_dir = "wave_direction",
      water_temp = "sea_surface_temperature"
    )

  # 2. Moduł pogodowy Open-Meteo (dni 1-14)
  weather_vars <- c("wind_speed_10m", "wind_direction_10m", "temperature_2m")
  weather_raw <- fetch_open_meteo_json(
    base_url = "https://api.open-meteo.com/v1/forecast",
    query_params = list(
      latitude = lats_param,
      longitude = lons_param,
      hourly = paste(weather_vars, collapse = ","),
      forecast_days = 14,
      wind_speed_unit = "kmh",
      timezone = "Europe/Warsaw"
    ),
    timeout_sec = timeout_sec
  )
  weather_daily <- parse_open_meteo_hourly(
    parsed_list = weather_raw,
    spots_df = spots_df,
    var_names = weather_vars,
    dir_vars = "wind_direction_10m"
  ) |>
    dplyr::rename(
      wind_speed = "wind_speed_10m",
      wind_dir = "wind_direction_10m",
      air_temp = "temperature_2m"
    )

  # 3. Połączenie i hybrydowa estymacja dni 8-14
  combined <- weather_daily |>
    dplyr::left_join(marine_daily, by = c("spot_id", "date"))

  estimate_days_8_to_14(combined, spots_df)
}
