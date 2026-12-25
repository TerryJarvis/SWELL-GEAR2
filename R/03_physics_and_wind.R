# R/03_physics_and_wind.R
# Obliczenia fizyczne: energia fali, relacja wiatru do linii brzegowej oraz komfort termiczny (HU-01, HU-06, HU-08)

#' Oblicza wskaźnik energii fali (proporcjonalny do H^2 * T)
compute_wave_energy <- function(wave_height, wave_period) {
  round(pmax(0, wave_height)^2 * pmax(0, wave_period), 2)
}

#' Kategoryzuje energię fali na 4 klasy opisowe
classify_wave_energy <- function(wave_energy) {
  dplyr::case_when(
    is.na(wave_energy) ~ NA_character_,
    wave_energy < 2.0 ~ "Słaba",
    wave_energy < 10.0 ~ "Umiarkowana",
    wave_energy < 28.0 ~ "Mocna",
    TRUE ~ "Ekstremalna"
  )
}

#' Oblicza najmniejszą różnicę kątową [0, 180] między kierunkiem wiatru a kierunkiem idealnego offshore
#' Konwencja Open-Meteo: wind_dir to kierunek SKĄD wieje wiatr; beach_azimuth to kierunek, w który patrzy plaża w stronę morza.
#' Idealny wiatr od lądu (offshore) wieje z kierunku przeciwnego do beach_azimuth: (beach_azimuth + 180) %% 360.
compute_offshore_angle_diff <- function(wind_dir, beach_azimuth) {
  ideal_offshore_dir <- (beach_azimuth + 180) %% 360
  abs(((wind_dir - ideal_offshore_dir + 180) %% 360) - 180)
}

#' Klasyfikuje kierunek wiatru względem linii brzegowej
classify_wind_relation <- function(angle_diff_deg) {
  dplyr::case_when(
    is.na(angle_diff_deg) ~ NA_character_,
    angle_diff_deg <= 45 ~ "Od lądu (offshore)",
    angle_diff_deg <= 135 ~ "Boczny (cross-shore)",
    TRUE ~ "Od morza (onshore)"
  )
}

#' Oblicza cząstkową ocenę jakości wiatru [0, 1] na potrzeby TOPSIS
#' Uwzględnia zarówno kąt (offshore -> 1, onshore -> 0), jak i siłę wiatru (słaby wiatr < 10 km/h nie psuje fali).
compute_wind_quality_score <- function(angle_diff_deg, wind_speed) {
  alignment <- (1 + cos(angle_diff_deg * pi / 180)) / 2
  # Przy słabym wietrze (< 10 km/h) powierzchnia wody pozostaje gładka niezależnie od kierunku
  wind_impact <- pmin(1, pmax(0, (wind_speed - 6) / 24))
  raw_score <- (1 - wind_impact) * 0.85 + wind_impact * alignment
  # Bardzo silny wiatr (> 35 km/h) utrudnia wiosłowanie nawet przy offshore
  gust_penalty <- dplyr::if_else(wind_speed > 35, pmin(0.25, (wind_speed - 35) * 0.015), 0)
  round(pmin(1, pmax(0, raw_score - gust_penalty)), 4)
}

#' Oblicza odczuwalną temperaturę powietrza uwzględniającą chłód wiatru (wind chill)
compute_wind_chill <- function(air_temp, wind_speed) {
  dplyr::if_else(
    air_temp <= 15 & wind_speed >= 4.8,
    13.12 + 0.6215 * air_temp - 11.37 * (wind_speed^0.16) + 0.3965 * air_temp * (wind_speed^0.16),
    air_temp - 0.05 * wind_speed
  )
}

#' Oblicza efektywną temperaturę surfingową oraz wskaźnik komfortu termicznego [0, 1]
compute_thermal_metrics <- function(water_temp, air_temp, wind_speed, cold_sensitivity = "Standardowa") {
  sens_offset <- switch(
    as.character(cold_sensitivity),
    "Niska" = 1.5,
    "Wysoka" = -2.0,
    0.0
  )

  air_apparent <- compute_wind_chill(air_temp, wind_speed)
  effective_temp <- round(0.70 * water_temp + 0.30 * air_apparent + sens_offset, 1)

  # Mapowanie liniowe komfortu: 4°C -> 0.0, 22°C -> 1.0
  comfort_score <- round(pmin(1, pmax(0, (effective_temp - 4) / 18)), 4)

  list(
    air_apparent = round(air_apparent, 1),
    effective_temp = effective_temp,
    thermal_comfort_score = comfort_score
  )
}

#' Wzbogaca ramkę warunków (połączoną ze spots_data) o wszystkie zmienne fizyczne
enrich_conditions_physics <- function(conditions_df, cold_sensitivity = "Standardowa") {
  thermal <- compute_thermal_metrics(
    water_temp = conditions_df$water_temp,
    air_temp = conditions_df$air_temp,
    wind_speed = conditions_df$wind_speed,
    cold_sensitivity = cold_sensitivity
  )

  conditions_df |>
    dplyr::mutate(
      wave_energy = compute_wave_energy(.data$wave_height, .data$wave_period),
      wave_energy_cat = classify_wave_energy(.data$wave_energy),
      wind_angle_diff = round(compute_offshore_angle_diff(.data$wind_dir, .data$beach_azimuth), 1),
      wind_relation = classify_wind_relation(.data$wind_angle_diff),
      wind_quality_score = compute_wind_quality_score(.data$wind_angle_diff, .data$wind_speed),
      air_apparent_temp = thermal$air_apparent,
      effective_temp = thermal$effective_temp,
      thermal_comfort_score = thermal$thermal_comfort_score
    )
}
