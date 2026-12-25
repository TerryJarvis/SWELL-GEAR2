# R/02_cache_and_data.R
# Wczytywanie bazy spotów, buforowanie w pamięci sesji oraz tryb awaryjny offline (.rds) (HU-03)

#' Wczytuje bazę spotów surfingowych z pliku CSV
load_spots <- function(path = "data/spots.csv") {
  if (!file.exists(path)) {
    stop(sprintf("Nie znaleziono pliku bazy spotów: %s", path))
  }
  read.csv(path, encoding = "UTF-8", stringsAsFactors = FALSE)
}

#' Zapisuje prognozę do lokalnego pliku cache (.rds) wraz ze znacznikiem czasu
save_forecast_cache <- function(forecast_df, cache_path = "cache/forecast_cache.rds", timestamp = Sys.time()) {
  cache_dir <- dirname(cache_path)
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  }
  payload <- list(
    timestamp = timestamp,
    data = forecast_df
  )
  saveRDS(payload, file = cache_path)
  invisible(payload)
}

#' Wczytuje lokalny plik cache (.rds)
load_forecast_cache <- function(cache_path = "cache/forecast_cache.rds") {
  if (!file.exists(cache_path)) {
    return(NULL)
  }
  payload <- readRDS(cache_path)
  if (is.null(payload$data) || nrow(payload$data) == 0) {
    return(NULL)
  }
  payload
}

#' Pobiera prognozę z uwzględnieniem bufora sesji (TTL) oraz trybu awaryjnego offline (.rds)
get_forecast_with_cache <- function(
    spots_df,
    cache_path = "cache/forecast_cache.rds",
    session_cache = NULL,
    ttl_minutes = 60,
    force_refresh = FALSE,
    fetch_fn = fetch_open_meteo_forecast
) {
  # 1. Sprawdzenie bufora w pamięci sesji (eliminuje zbędne zapytania przy zmianie suwaków)
  if (!force_refresh && !is.null(session_cache) && !is.null(session_cache$data) && !is.null(session_cache$timestamp)) {
    age_mins <- as.numeric(difftime(Sys.time(), session_cache$timestamp, units = "mins"))
    if (!is.na(age_mins) && age_mins < ttl_minutes) {
      return(list(
        data = session_cache$data,
        timestamp = session_cache$timestamp,
        source_mode = if (isTRUE(session_cache$is_offline)) "offline_cache" else "session_cache",
        is_offline = isTRUE(session_cache$is_offline),
        error_msg = session_cache$error_msg
      ))
    }
  }

  # 2. Próba pobrania świeżych danych z Open-Meteo API
  api_result <- tryCatch(
    {
      df <- fetch_fn(spots_df)
      if (is.null(df) || nrow(df) == 0) {
        stop("Pusta odpowiedź z interfejsu Open-Meteo.")
      }
      now_ts <- Sys.time()
      save_forecast_cache(df, cache_path = cache_path, timestamp = now_ts)
      list(
        ok = TRUE,
        data = df,
        timestamp = now_ts,
        error_msg = NULL
      )
    },
    error = function(e) {
      list(
        ok = FALSE,
        error_msg = conditionMessage(e)
      )
    }
  )

  if (isTRUE(api_result$ok)) {
    return(list(
      data = api_result$data,
      timestamp = api_result$timestamp,
      source_mode = "live_api",
      is_offline = FALSE,
      error_msg = NULL
    ))
  }

  # 3. Tryb awaryjny offline: przełączenie na lokalny plik cache (.rds)
  cached <- load_forecast_cache(cache_path = cache_path)
  if (!is.null(cached)) {
    return(list(
      data = cached$data,
      timestamp = cached$timestamp,
      source_mode = "offline_cache",
      is_offline = TRUE,
      error_msg = api_result$error_msg
    ))
  }

  stop(sprintf(
    "Brak połączenia z Open-Meteo (%s) i brak lokalnego pliku pamięci podręcznej (%s).",
    api_result$error_msg,
    cache_path
  ))
}

#' Wczytuje zagregowaną bazę statystyk wieloletnich (Planer Sezonowy 1-12)
load_seasonal_stats <- function(path = "data/seasonal_stats.rds") {
  if (!file.exists(path)) {
    stop(sprintf("Nie znaleziono pliku statystyk wieloletnich: %s", path))
  }
  readRDS(path)
}

#' Zwraca dane z Planera Sezonowego dla wybranego miesiąca (1-12) w schemacie prognozy 1-14 dni
get_seasonal_conditions <- function(seasonal_df, month_num) {
  m <- as.integer(month_num)
  if (is.na(m) || m < 1L || m > 12L) {
    stop("Numer miesiąca musi mieścić się w przedziale 1–12.")
  }

  ref_year <- as.integer(format(Sys.Date(), "%Y"))
  ref_date <- as.Date(sprintf("%04d-%02d-15", ref_year, m))

  seasonal_df |>
    dplyr::filter(.data$month == m) |>
    dplyr::mutate(
      date = ref_date,
      day_index = m,
      data_source = "seasonal_5y",
      is_estimated = FALSE
    ) |>
    dplyr::select(
      "spot_id", "date", "day_index",
      "wave_height", "wave_period", "wave_dir", "water_temp",
      "wind_speed", "wind_dir", "air_temp",
      "data_source", "is_estimated"
    )
}

