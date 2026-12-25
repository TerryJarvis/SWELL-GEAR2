# R/05_gear_advisor.R
# Automatyczny dobór sprzętu: deska (litraż, kształt, stateczniki) oraz ochrona termiczna (HU-07, HU-08)

#' Dobiera optymalny litraż, typ deski i układ stateczników na podstawie wagi, poziomu i energii fali (HU-07)
recommend_board <- function(weight_kg, level, wave_energy, wave_height = NULL) {
  w <- as.numeric(weight_kg)
  e <- as.numeric(wave_energy)
  lvl <- as.character(level)

  # Bazowy współczynnik wyporności (L/kg) zależny od poziomu zaawansowania
  base_ratio <- switch(
    lvl,
    "Początkujący" = 0.90,
    "Średniozaawansowany" = 0.56,
    "Zaawansowany" = 0.39,
    0.56
  )

  # Korekta wyporności pod energię fali
  energy_factor <- dplyr::case_when(
    e < 2.0 ~ 1.12,
    e < 10.0 ~ if (lvl == "Zaawansowany") 1.04 else 1.00,
    e < 28.0 ~ if (lvl == "Początkujący") 1.00 else 0.96,
    TRUE ~ if (lvl == "Zaawansowany") 0.92 else 0.96
  )

  volume_l <- round(min(98, max(24, w * base_ratio * energy_factor)), 1)

  # Wybór kształtu deski z 4 klas ze specyfikacji (HU-07)
  board_type <- if (lvl == "Początkujący") {
    "Długa deska (Longboard / Minimalibu)"
  } else if (lvl == "Średniozaawansowany") {
    if (e < 3.0) {
      "Długa deska (Longboard / Minimalibu)"
    } else if (e < 9.0) {
      "Szeroka deska na mniejsze fale (Fish / Groveler)"
    } else if (e < 18.0) {
      "Deska pośrednia (Mid-length / Funboard)"
    } else {
      "Krótka deska wyczynowa (Shortboard)"
    }
  } else {
    if (e < 2.0) {
      "Długa deska (Longboard / Minimalibu)"
    } else if (e < 8.5) {
      "Szeroka deska na mniejsze fale (Fish / Groveler)"
    } else if (e < 13.5) {
      "Deska pośrednia (Mid-length / Funboard)"
    } else {
      "Krótka deska wyczynowa (Shortboard)"
    }
  }

  # Dobór układu stateczników pod kształt deski i energię fali
  fin_setup <- switch(
    board_type,
    "Długa deska (Longboard / Minimalibu)" = "Single Fin (lub 2+1)",
    "Deska pośrednia (Mid-length / Funboard)" = if (e >= 12.0) "Thruster (3 finy)" else "2+1 (lub Twin)",
    "Szeroka deska na mniejsze fale (Fish / Groveler)" = if (e < 6.0) "Twin Fin (2 finy)" else "Quad (4 finy)",
    "Krótka deska wyczynowa (Shortboard)" = if (e >= 28.0) "Quad (4 finy)" else "Thruster (3 finy)",
    "Thruster (3 finy)"
  )

  energy_desc <- if (e < 2.0) {
    "słabych falach"
  } else if (e < 10.0) {
    "umiarkowanej fali"
  } else if (e < 28.0) {
    "mocnym rozkołysie"
  } else {
    "bardzo wysokiej energii fali"
  }

  reason <- sprintf(
    "Dla wagi %.0f kg i poziomu %s przy %s (E = %.1f) optymalna wyporność to %.1f L.",
    w, tolower(lvl), energy_desc, e, volume_l
  )

  list(
    volume_l = volume_l,
    board_type = board_type,
    fin_setup = fin_setup,
    board_reason = reason
  )
}

#' Dobiera piankę neoprenową, akcesoria oraz twardość wosku (HU-08)
recommend_thermal_gear <- function(water_temp, air_temp, wind_speed, cold_sensitivity = "Standardowa", effective_temp = NULL) {
  wt <- as.numeric(water_temp)

  eff <- if (!is.null(effective_temp) && !is.na(effective_temp)) {
    as.numeric(effective_temp)
  } else {
    compute_thermal_metrics(wt, as.numeric(air_temp), as.numeric(wind_speed), cold_sensitivity)$effective_temp
  }

  wetsuit <- if (eff >= 23.5) {
    "Koszulka UV / rashguard (opcjonalnie pianka krótka 2 mm)"
  } else if (eff >= 20.5) {
    "Pianka krótka 2 mm (Shorty)"
  } else if (eff >= 17.5) {
    "Pianka długa 3/2 mm"
  } else if (eff >= 14.0) {
    "Pianka długa 4/3 mm"
  } else if (eff >= 10.0) {
    "Pianka długa 5/4 mm"
  } else {
    "Zimowa pianka 6/5 mm z kapturem"
  }

  accessories <- if (eff < 8.5) {
    "Buty neoprenowe 6–7 mm, rękawice 5 mm, zintegrowany kaptur"
  } else if (eff < 10.0) {
    "Buty neoprenowe 5 mm, rękawice 3–5 mm, kaptur"
  } else if (eff < 13.5) {
    "Buty neoprenowe 3–5 mm (opcjonalnie cienkie rękawice)"
  } else if (eff < 16.0) {
    "Opcjonalnie cienkie buty 2–3 mm przy chłodnym wietrze"
  } else {
    "Brak (akcesoria neoprenowe nie są wymagane)"
  }

  # Twardość wosku zależy bezpośrednio od temperatury wody
  wax <- if (wt >= 24.0) {
    "Tropical (> 24°C)"
  } else if (wt >= 19.0) {
    "Warm (19–24°C)"
  } else if (wt >= 14.0) {
    "Cool (14–19°C)"
  } else {
    "Cold (< 14°C) + Basecoat"
  }

  thermal_reason <- sprintf(
    "Woda %.1f°C, powietrze %.1f°C, wiatr %.0f km/h (odczuwalnie %.1f°C, wrażliwość: %s).",
    wt, as.numeric(air_temp), as.numeric(wind_speed), eff, tolower(cold_sensitivity)
  )

  list(
    effective_temp = eff,
    wetsuit = wetsuit,
    accessories = accessories,
    wax = wax,
    thermal_reason = thermal_reason
  )
}

#' Łączy dobór deski oraz ochrony termicznej dla pojedynczego spotu i profilu surfera
recommend_full_gear <- function(spot_row, profile) {
  board <- recommend_board(
    weight_kg = profile$weight_kg,
    level = profile$level,
    wave_energy = spot_row$wave_energy,
    wave_height = spot_row$wave_height
  )
  thermal <- recommend_thermal_gear(
    water_temp = spot_row$water_temp,
    air_temp = spot_row$air_temp,
    wind_speed = spot_row$wind_speed,
    cold_sensitivity = profile$cold_sensitivity,
    effective_temp = spot_row$effective_temp
  )
  c(board, thermal)
}

