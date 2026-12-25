# scripts/build_seasonal_stats.R
# Jednorazowy skrypt pobierający 5-letnie statystyki historyczne z Open-Meteo (HU-04)
# Zapisuje zagregowane mediany/rozkłady miesięczne (1-12) do data/seasonal_stats.rds

library(httr2)
library(jsonlite)
library(dplyr)
library(tidyr)
library(lubridate)

source("R/01_api_open_meteo.R", encoding = "UTF-8")
source("R/02_cache_and_data.R", encoding = "UTF-8")

spots <- load_spots("data/spots.csv")

end_date <- Sys.Date() - 7
start_date <- end_date - lubridate::years(5) + 1

cat(sprintf(
  "Pobieranie danych historycznych (%s do %s) dla %d spotów...\n",
  as.character(start_date), as.character(end_date), nrow(spots)
))

all_spot_stats <- vector("list", nrow(spots))

for (i in seq_len(nrow(spots))) {
  sp <- spots[i, ]
  cat(sprintf("[%d/%d] %s (%s)... ", i, nrow(spots), sp$spot_id, sp$name))

  # 1. Open-Meteo Marine Archive (fala, okres, kierunek fali + temp. wody)
  marine_resp <- httr2::request("https://marine-api.open-meteo.com/v1/marine") |>
    httr2::req_url_query(
      latitude = sp$lat,
      longitude = sp$lon,
      start_date = as.character(start_date),
      end_date = as.character(end_date),
      daily = "wave_height_max,wave_period_max,wave_direction_dominant",
      hourly = "sea_surface_temperature",
      timezone = "Europe/Warsaw"
    ) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()

  marine_json <- jsonlite::fromJSON(httr2::resp_body_string(marine_resp), simplifyVector = FALSE)

  marine_daily <- tibble::tibble(
    date = as.Date(unlist(marine_json$daily$time)),
    wave_height = json_list_to_numeric(marine_json$daily$wave_height_max),
    wave_period = json_list_to_numeric(marine_json$daily$wave_period_max),
    wave_dir = json_list_to_numeric(marine_json$daily$wave_direction_dominant)
  )

  sst_hourly <- tibble::tibble(
    date = as.Date(substr(unlist(marine_json$hourly$time), 1, 10)),
    water_temp = json_list_to_numeric(marine_json$hourly$sea_surface_temperature)
  ) |>
    dplyr::group_by(.data$date) |>
    dplyr::summarise(
      water_temp = if (all(is.na(.data$water_temp))) NA_real_ else mean(.data$water_temp, na.rm = TRUE),
      .groups = "drop"
    )

  # 2. Open-Meteo Historical Weather Archive (wiatr, temperatura powietrza)
  weather_resp <- httr2::request("https://archive-api.open-meteo.com/v1/archive") |>
    httr2::req_url_query(
      latitude = sp$lat,
      longitude = sp$lon,
      start_date = as.character(start_date),
      end_date = as.character(end_date),
      daily = "wind_speed_10m_mean,wind_direction_10m_dominant,temperature_2m_mean",
      wind_speed_unit = "kmh",
      timezone = "Europe/Warsaw"
    ) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()

  weather_json <- jsonlite::fromJSON(httr2::resp_body_string(weather_resp), simplifyVector = FALSE)

  weather_daily <- tibble::tibble(
    date = as.Date(unlist(weather_json$daily$time)),
    wind_speed = json_list_to_numeric(weather_json$daily$wind_speed_10m_mean),
    wind_dir = json_list_to_numeric(weather_json$daily$wind_direction_10m_dominant),
    air_temp = json_list_to_numeric(weather_json$daily$temperature_2m_mean)
  )

  # 3. Połączenie i agregacja miesięczna (1-12)
  spot_monthly <- weather_daily |>
    dplyr::left_join(marine_daily, by = "date") |>
    dplyr::left_join(sst_hourly, by = "date") |>
    dplyr::mutate(month = lubridate::month(.data$date)) |>
    dplyr::group_by(.data$month) |>
    dplyr::summarise(
      spot_id = sp$spot_id,
      wave_height = round(stats::median(.data$wave_height, na.rm = TRUE), 2),
      wave_height_p25 = round(stats::quantile(.data$wave_height, 0.25, na.rm = TRUE, names = FALSE), 2),
      wave_height_p75 = round(stats::quantile(.data$wave_height, 0.75, na.rm = TRUE, names = FALSE), 2),
      wave_period = round(stats::median(.data$wave_period, na.rm = TRUE), 1),
      wave_dir = round(circular_mean_deg(.data$wave_dir), 0),
      wind_speed = round(stats::median(.data$wind_speed, na.rm = TRUE), 1),
      wind_speed_p75 = round(stats::quantile(.data$wind_speed, 0.75, na.rm = TRUE, names = FALSE), 1),
      wind_dir = round(circular_mean_deg(.data$wind_dir), 0),
      air_temp = round(stats::median(.data$air_temp, na.rm = TRUE), 1),
      water_temp = round(stats::median(.data$water_temp, na.rm = TRUE), 1),
      .groups = "drop"
    ) |>
    # Zabezpieczenie: gdyby w starszych latach brakowało SST dla danego miesiąca, estymuj z temp. powietrza
    dplyr::mutate(
      water_temp = dplyr::if_else(
        is.na(.data$water_temp),
        round(pmax(2.0, .data$air_temp * 0.75 + 4.0), 1),
        .data$water_temp
      )
    ) |>
    dplyr::select(
      "spot_id", "month",
      "wave_height", "wave_height_p25", "wave_height_p75",
      "wave_period", "wave_dir", "water_temp",
      "wind_speed", "wind_speed_p75", "wind_dir", "air_temp"
    )

  all_spot_stats[[i]] <- spot_monthly
  cat("OK\n")
  Sys.sleep(0.2)
}

seasonal_stats <- dplyr::bind_rows(all_spot_stats) |>
  dplyr::arrange(.data$spot_id, .data$month)

saveRDS(seasonal_stats, "data/seasonal_stats.rds")
cat(sprintf(
  "\nZapisano data/seasonal_stats.rds: %d wierszy (%d spotów x 12 miesięcy), braki NA: %d\n",
  nrow(seasonal_stats), length(unique(seasonal_stats$spot_id)), sum(is.na(seasonal_stats))
))
