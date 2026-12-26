# Uruchom z katalogu projektu. Weryfikacja stanu serwera bez dostępu do sieci.
source("app.R", encoding = "UTF-8")
get_forecast_with_cache <- function(...) stop("Test bez internetu")
inputs <- list(
  main_tabs = "tab_map_ranking", data_mode = "forecast", forecast_day = "1",
  seasonal_month = "1", region_filter = "Wszystkie", surfer_level = "Średniozaawansowany",
  cold_sensitivity = "Standardowa",
  preferences = list(surfer_weight = 75, w_wave = 8, w_wind = 8, w_crowd = 5, w_temp = 6)
)

testServer(server, {
  do.call(session$setInputs, inputs)
  stopifnot(isTRUE(forecast()$is_offline), nrow(ranked_spots()) == 20,
            selected() == ranked_spots()$spot_id[1], length(forecast_choices(forecast()$data)) == 14)
  session$setInputs(spot_pick = "PL_CHAL", forecast_day = "14")
  stopifnot(selected() == "PL_CHAL", bundle()$row$day_index == 14, bundle()$profile$is_offline)
  session$setInputs(spot_map_marker_click = list(id = "PL_LEBA"))
  stopifnot(selected() == "PL_LEBA")
  session$setInputs(analysis_pick = "ES_CONF")
  stopifnot(selected() == "ES_CONF", !bundle()$row$is_safe)
  session$setInputs(region_filter = "Polska")
  stopifnot(nrow(ranked_spots()) == 6, selected() == ranked_spots()$spot_id[1])
  session$setInputs(spot_pick = "ES_CONF")
  stopifnot(selected() != "ES_CONF")

  session$setInputs(data_mode = "seasonal", seasonal_month = "8", analysis_pick = "PL_USTK")
  b <- bundle()
  csv <- build_session_export_table(b$row, b$gear, b$profile)
  stopifnot(!b$profile$is_offline, csv$Data_sesji == "", csv$Miesiac_planera == 8,
            session_export_filename(b$row, b$profile, "html") == "SWELL-GEAR_Sezon_PL_USTK_08.html")
  session$setInputs(surfer_level = "Początkujący")
  b <- bundle()
  csv <- build_session_export_table(b$row, b$gear, b$profile)
  stopifnot(!b$row$is_safe, csv$Rekomendowana_deska == "", csv$Rekomendowana_pianka == "")
  session$setInputs(best_pick = TRUE)
  stopifnot(selected() == ranked_spots()$spot_id[1])
})

load_forecast_cache <- function(...) NULL
testServer(server, {
  do.call(session$setInputs, inputs)
  stopifnot(is.null(forecast()))
  session$setInputs(data_mode = "seasonal")
  stopifnot(nrow(ranked_spots()) == 20, !bundle()$profile$is_offline)
  chart <- build_forecast_14d_plot(NULL, seasonal_stats_data, bundle()$row, active_month = 1, dark = TRUE)
  traces <- plotly::plotly_build(chart)$x$data
  stopifnot(length(traces) == 3, all(vapply(traces, function(x) length(x$x) == 12, logical(1))))
})
cat("[OK] Wybór spotu, filtry, eksport, wykres roczny, praca bez sieci i bez kopii prognozy.\n")
