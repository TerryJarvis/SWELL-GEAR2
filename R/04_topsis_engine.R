# R/04_topsis_engine.R
# Filtr bezpieczeństwa + wielokryterialny ranking TOPSIS (0-100%) (HU-06)

level_rank <- function(level) {
  unname(c("Początkujący" = 1L, "Średniozaawansowany" = 2L, "Zaawansowany" = 3L)[as.character(level)])
}

#' Docelowa energia fali (H^2 * T) dla danego poziomu surfera
target_wave_energy <- function(level) {
  unname(c("Początkujący" = 4, "Średniozaawansowany" = 10, "Zaawansowany" = 25)[as.character(level)])
}

#' Ocena dopasowania energii fali do poziomu surfera [0, 1] (krzywa dzwonowa w skali log)
compute_wave_match_score <- function(wave_energy, level) {
  target <- target_wave_energy(level)
  z <- log((wave_energy + 0.1) / target)
  round(exp(-(z^2) / (2 * 0.8^2)), 4)
}

#' Twardy filtr bezpieczeństwa: zwraca is_safe oraz powód odrzucenia
apply_safety_filter <- function(df, level) {
  lvl <- level_rank(level)
  max_height <- unname(c("Początkujący" = 1.5, "Średniozaawansowany" = 2.8, "Zaawansowany" = 6.0)[as.character(level)])
  max_energy <- unname(c("Początkujący" = 9, "Średniozaawansowany" = 22, "Zaawansowany" = 80)[as.character(level)])

  spot_rank <- level_rank(df$min_level)

  reason <- dplyr::case_when(
    spot_rank > lvl ~ sprintf("Spot wymaga poziomu: %s", df$min_level),
    df$wave_height > max_height ~ sprintf("Fala %.1f m przekracza bezpieczny limit (%.1f m) dla poziomu", df$wave_height, max_height),
    df$wave_energy > max_energy ~ "Energia fali zbyt wysoka dla poziomu",
    lvl == 1L & df$bottom_type != "piaszczyste" ~ "Dno skaliste/rafowe niebezpieczne dla początkującego",
    TRUE ~ NA_character_
  )

  df$is_safe <- is.na(reason)
  df$reject_reason <- reason
  df
}

#' Normalizuje wagi (suma = 1); przy sumie 0 zwraca wagi równe
normalize_weights <- function(w) {
  w <- as.numeric(w)
  w[is.na(w) | w < 0] <- 0
  if (sum(w) <= 0) rep(1 / length(w), length(w)) else w / sum(w)
}

#' Czysty algorytm TOPSIS na macierzy (wiersze = alternatywy, kolumny = kryteria typu "zysk"); zwraca wektor 0-100
topsis_scores <- function(mat, weights) {
  mat <- as.matrix(mat)
  n <- nrow(mat)
  if (n == 0) {
    return(numeric(0))
  }
  w <- normalize_weights(weights)

  if (n == 1) {
    # Jedna alternatywa: ocena jako ważona średnia kryteriów (brak punktu odniesienia)
    return(round(100 * sum(mat[1, ] * w), 1))
  }

  denom <- sqrt(colSums(mat^2))
  denom[denom == 0] <- 1
  v <- sweep(sweep(mat, 2, denom, "/"), 2, w, "*")

  a_pos <- apply(v, 2, max)
  a_neg <- apply(v, 2, min)
  d_pos <- sqrt(rowSums(sweep(v, 2, a_pos, "-")^2))
  d_neg <- sqrt(rowSums(sweep(v, 2, a_neg, "-")^2))

  total <- d_pos + d_neg
  ci <- ifelse(total == 0, 0, d_neg / total)
  round(100 * ci, 1)
}

#' Główna funkcja rankingowa
#' @param conditions_df ramka po enrich_conditions_physics() (z kolumnami spotu)
#' @param level poziom surfera
#' @param weights wektor 4 wag: wave, wind, crowd, temp
compute_topsis <- function(conditions_df, level, weights) {
  if (nrow(conditions_df) == 0) {
    return(conditions_df)
  }

  df <- conditions_df |>
    dplyr::mutate(
      score_wave = compute_wave_match_score(.data$wave_energy, level),
      score_wind = .data$wind_quality_score,
      score_crowd = round((10 - .data$crowd_level) / 9, 4),
      score_temp = .data$thermal_comfort_score
    )
  df <- apply_safety_filter(df, level)

  df$topsis_score <- NA_real_
  safe_idx <- which(df$is_safe)
  if (length(safe_idx) > 0) {
    mat <- as.matrix(df[safe_idx, c("score_wave", "score_wind", "score_crowd", "score_temp")])
    df$topsis_score[safe_idx] <- topsis_scores(mat, weights)
  }

  df |>
    dplyr::arrange(dplyr::desc(.data$is_safe), dplyr::desc(.data$topsis_score)) |>
    dplyr::mutate(rank = dplyr::if_else(.data$is_safe, dplyr::row_number(), NA_integer_))
}
