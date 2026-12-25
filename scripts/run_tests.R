# scripts/run_tests.R
# Kompleksowy zestaw testów brzegowych, obliczeniowych, wizualizacyjnych i trybu offline (Task 5.3)

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(DT)
  library(plotly)
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

for (f in sort(list.files("R", pattern = "\\.[rR]$", full.names = TRUE))) {
  source(f, encoding = "UTF-8")
}

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) {
    stop(paste("TEST FAILED:", msg), call. = FALSE)
  }
}

cat("=== SWELL-GEAR: Uruchamianie testów brzegowych i trybu offline ===\n")

spots <- load_spots("data/spots.csv")
seasonal <- load_seasonal_stats("data/seasonal_stats.rds")

# ---------------------------------------------------------------------------
# TEST 1: Tryb offline i pamięć podręczna sesji (HU-03)
# ---------------------------------------------------------------------------
fail_api <- function(...) stop("Brak połączenia z internetem (symulacja)")
offline_res <- get_forecast_with_cache(
  spots_df = spots,
  cache_path = "cache/forecast_cache.rds",
  session_cache = NULL,
  fetch_fn = fail_api
)
assert_true(isTRUE(offline_res$is_offline), "Tryb offline powinien ustawić is_offline = TRUE")
assert_true(identical(offline_res$source_mode, "offline_cache"), "Tryb offline powinien użyć offline_cache")
assert_true(nrow(offline_res$data) == nrow(spots) * 14L, "Cache offline powinien zawierać 14 dni dla każdego spotu")
assert_true(sum(is.na(offline_res$data)) == 0L, "Dane z cache offline nie powinny zawierać NA")

# Ponowne wywołanie z buforem sesji nie wywołuje API
sess_res <- get_forecast_with_cache(
  spots_df = spots,
  session_cache = offline_res,
  fetch_fn = fail_api
)
assert_true(nrow(sess_res$data) == nrow(offline_res$data), "Bufor sesji powinien zwrócić komplet danych")
cat("[OK] Test 1: Tryb offline i bufor sesji\n")

# ---------------------------------------------------------------------------
# TEST 2: Sztorm ekstremalny – 0 bezpiecznych spotów dla Początkującego (HU-06, HU-10, HU-12, HU-14)
# ---------------------------------------------------------------------------
d1 <- dplyr::inner_join(spots, dplyr::filter(offline_res$data, .data$day_index == 1L), by = "spot_id")
storm_df <- d1
storm_df$wave_height <- 6.5
storm_df$wave_period <- 15.0
storm_ranked <- storm_df |>
  enrich_conditions_physics("Standardowa") |>
  compute_topsis("Początkujący", c(8, 8, 5, 6))

assert_true(sum(storm_ranked$is_safe) == 0L, "W ekstremalnym sztormie 0 spotów powinno być bezpiecznych dla Początkującego")
assert_true(all(!is.na(storm_ranked$reject_reason)), "Każdy odrzucony spot musi mieć powód odrzucenia")

# Sprawdzenie czy DT, karta, radar i eksport nie wyrzucają błędów przy 0 bezpiecznych spotów
dt_storm <- build_ranking_dt(storm_ranked, storm_ranked$spot_id[1])
assert_true(inherits(dt_storm, "datatables"), "Tabela DT musi działać przy 0 bezpiecznych spotów")

radar_storm <- plotly::plotly_build(build_top3_radar_plot(storm_ranked))
assert_true(length(radar_storm$x$layout$annotations) == 1L, "Radar musi wyświetlać komunikat przy 0 bezpiecznych spotów")

prof_beg <- list(weight_kg = 70, level = "Początkujący", cold_sensitivity = "Standardowa", data_mode = "forecast", forecast_day = 1L, seasonal_month = 1L)
gear_storm <- recommend_full_gear(storm_ranked[1, ], prof_beg)
card_storm_html <- as.character(build_spot_card_ui(storm_ranked[1, ], gear_storm))
assert_true(grepl("Spot odrzucony", card_storm_html, fixed = TRUE), "Karta spotu musi pokazać odznakę odrzucenia")

tmp_html_storm <- tempfile(fileext = ".html")
tmp_csv_storm <- tempfile(fileext = ".csv")
write_session_html(tmp_html_storm, storm_ranked[1, ], gear_storm, prof_beg)
write_session_csv(tmp_csv_storm, storm_ranked[1, ], gear_storm, prof_beg)
assert_true(file.info(tmp_html_storm)$size > 1000 && file.info(tmp_csv_storm)$size > 200, "Eksport HTML/CSV musi działać dla spotu odrzuconego")
unlink(c(tmp_html_storm, tmp_csv_storm))
cat("[OK] Test 2: Ekstremalny sztorm (0 bezpiecznych spotów) bez błędów UI/eksportu\n")

# ---------------------------------------------------------------------------
# TEST 3: Flauta 0.0 m + wagi zerowe (brak dzielenia przez 0)
# ---------------------------------------------------------------------------
flat_df <- d1
flat_df$wave_height <- 0.0
flat_df$wave_period <- 0.0
flat_ranked <- flat_df |>
  enrich_conditions_physics("Standardowa") |>
  compute_topsis("Zaawansowany", c(0, 0, 0, 0))

assert_true(all(!is.nan(flat_ranked$topsis_score)), "Flauta + zerowe wagi nie mogą dawać NaN w TOPSIS")
assert_true(all(!is.na(flat_ranked$topsis_score)), "Wszystkie bezpieczne spoty powinny mieć wynik liczbowy")
gear_flat <- recommend_board(75, "Zaawansowany", 0.0)
assert_true(grepl("Długa deska", gear_flat$board_type), "Na flaucie system powinien zasugerować długą deskę")
cat("[OK] Test 3: Flauta 0.0 m i wagi zerowe\n")

# ---------------------------------------------------------------------------
# TEST 4: Skrajny chłód (zimowy Bałtyk) vs upał (Kanary latem) (HU-08)
# ---------------------------------------------------------------------------
winter_baltic <- recommend_thermal_gear(water_temp = 2.5, air_temp = -2.0, wind_speed = 40, cold_sensitivity = "Wysoka")
summer_canary <- recommend_thermal_gear(water_temp = 25.0, air_temp = 30.0, wind_speed = 8, cold_sensitivity = "Niska")

assert_true(grepl("6/5 mm", winter_baltic$wetsuit), "Zimowy Bałtyk musi rekomendować piankę 6/5 mm z kapturem")
assert_true(grepl("rękawice", winter_baltic$accessories), "Zimowy Bałtyk musi rekomendować rękawice")
assert_true(grepl("Cold", winter_baltic$wax), "Zimna woda musi rekomendować wosk Cold")
assert_true(grepl("UV|2 mm", summer_canary$wetsuit), "Upał musi rekomendować koszulkę UV / 2 mm")
assert_true(grepl("Tropical", summer_canary$wax), "Woda 25°C musi rekomendować wosk Tropical")
cat("[OK] Test 4: Skrajne warunki termiczne (zimowy Bałtyk vs upalne Kanary)\n")

# ---------------------------------------------------------------------------
# TEST 5: Planer Sezonowy (wszystkie 12 miesięcy × 3 regiony × 3 poziomy) (HU-04, HU-06)
# ---------------------------------------------------------------------------
for (m in 1:12) {
  cond_m <- dplyr::inner_join(spots, get_seasonal_conditions(seasonal, m), by = "spot_id")
  for (reg in c("Wszystkie", "Polska", "Europa")) {
    sub_df <- if (reg == "Wszystkie") cond_m else dplyr::filter(cond_m, .data$region == reg)
    for (lv in c("Początkujący", "Średniozaawansowany", "Zaawansowany")) {
      rk <- sub_df |>
        enrich_conditions_physics("Standardowa") |>
        compute_topsis(lv, c(8, 8, 5, 6))
      assert_true(nrow(rk) == nrow(sub_df), sprintf("Niespójna liczba wierszy dla m=%d, reg=%s, lv=%s", m, reg, lv))
    }
  }
}
cat("[OK] Test 5: Planer Sezonowy (12 miesięcy x 3 regiony x 3 poziomy = 108 kombinacji)\n")

# ---------------------------------------------------------------------------
# TEST 6: Wykres 14-dniowy + mapa + składnia app.R (HU-09, HU-11)
# ---------------------------------------------------------------------------
p14 <- plotly::plotly_build(build_forecast_14d_plot(offline_res$data, seasonal, spots[1, ], active_day = 5))
assert_true(length(p14$x$data) == 8L, "Wykres 14-dniowy powinien mieć 8 serii danych")
assert_true(length(p14$x$layout$shapes) == 3L, "Wykres 14-dniowy powinien mieć strefę dni 8-14 oraz linie podziału")

m_init <- init_spot_map()
assert_true(inherits(m_init, "leaflet"), "Mapa bazowa powinna być obiektem leaflet")
invisible(parse("app.R"))
cat("[OK] Test 6: Wykres 14-dniowy, mapa bazowa i składnia app.R\n")

cat("\n=== WSZYSTKIE TESTY ZAKOŃCZONE SUKCESEM (6/6) ===\n")
