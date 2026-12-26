# R/07_export_report.R
# Generator karty planowanej sesji i eksport raportu do HTML oraz CSV (UTF-8 z BOM) (HU-14)

#' Tworzy jednowierszową tabelę podsumowującą sesję surfingową na potrzeby eksportu CSV
build_session_export_table <- function(spot_row, gear, profile) {
  mode_str <- if (identical(profile$data_mode, "seasonal")) {
    sprintf("Planer Sezonowy (miesiąc %d)", profile$seasonal_month)
  } else {
    sprintf("Prognoza 14-dniowa (dzień %d: %s)", profile$forecast_day, as.character(spot_row$date))
  }

  safety_str <- if (isTRUE(spot_row$is_safe)) {
    "Dopuszczony"
  } else {
    paste0("Odrzucony: ", spot_row$reject_reason)
  }

  data.frame(
    Data_sesji = as.character(spot_row$date),
    Tryb_analizy = mode_str,
    Spot_ID = spot_row$spot_id,
    Nazwa_spotu = spot_row$name,
    Kraj = spot_row$country,
    Region = spot_row$region,
    TOPSIS_procent = ifelse(is.na(spot_row$topsis_score), "", as.character(spot_row$topsis_score)),
    Miejsce_w_rankingu = ifelse(is.na(spot_row$rank), "", as.character(spot_row$rank)),
    Status_bezpieczenstwa = safety_str,
    Wysokosc_fali_m = spot_row$wave_height,
    Okres_fali_s = spot_row$wave_period,
    Kierunek_fali_deg = spot_row$wave_dir,
    Energia_fali = spot_row$wave_energy,
    Kategoria_energii = spot_row$wave_energy_cat,
    Predkosc_wiatru_kmh = spot_row$wind_speed,
    Kierunek_wiatru_deg = spot_row$wind_dir,
    Relacja_wiatru_do_brzegu = spot_row$wind_relation,
    Temp_wody_C = spot_row$water_temp,
    Temp_powietrza_C = spot_row$air_temp,
    Temp_odczuwalna_C = spot_row$effective_temp,
    Rodzaj_dna = spot_row$bottom_type,
    Optymalny_plyw = spot_row$optimal_tide,
    Opis_fali = spot_row$wave_description,
    Zagrozenia = spot_row$hazards,
    Waga_surfera_kg = profile$weight_kg,
    Poziom_surfera = profile$level,
    Wrazliwosc_na_zimno = profile$cold_sensitivity,
    Rekomendowana_deska = gear$board_type,
    Litraz_deski_L = gear$volume_l,
    Uklad_statecznikow = gear$fin_setup,
    Rekomendowana_pianka = gear$wetsuit,
    Akcesoria_termiczne = gear$accessories,
    Wosk = gear$wax,
    stringsAsFactors = FALSE
  )
}

#' Zapisuje kartę sesji do pliku CSV w kodowaniu UTF-8 z nagłówkiem BOM (poprawne polskie znaki w Excelu)
write_session_csv <- function(file_path, spot_row, gear, profile) {
  df <- build_session_export_table(spot_row, gear, profile)

  # Konwersja kolumn tekstowych do UTF-8
  for (col in names(df)) {
    if (is.character(df[[col]])) {
      df[[col]] <- enc2utf8(df[[col]])
    }
  }

  tmp_txt <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp_txt), add = TRUE)

  con <- file(tmp_txt, open = "wt", encoding = "UTF-8")
  utils::write.csv(df, file = con, row.names = FALSE)
  close(con)

  raw_lines <- paste(readLines(tmp_txt, encoding = "UTF-8", warn = FALSE), collapse = "\r\n")
  raw_bytes <- charToRaw(enc2utf8(paste0(raw_lines, "\r\n")))
  bom <- as.raw(c(0xEF, 0xBB, 0xBF))

  out_con <- file(file_path, open = "wb")
  on.exit(close(out_con), add = TRUE)
  writeBin(c(bom, raw_bytes), out_con)
  invisible(file_path)
}

#' Zapisuje samodzielną, estetyczną kartę planowanej sesji w formacie HTML5
write_session_html <- function(file_path, spot_row, gear, profile) {
  esc <- htmltools::htmlEscape

  mode_str <- if (identical(profile$data_mode, "seasonal")) {
    sprintf("Planer Sezonowy • Miesiąc %d (statystyki 5-letnie)", profile$seasonal_month)
  } else {
    sprintf(
      "Prognoza 14-dniowa • Dzień %d (%s)%s",
      profile$forecast_day,
      as.character(spot_row$date),
      if (isTRUE(spot_row$is_estimated)) " [estymacja hybrydowa]" else " [prognoza morska]"
    )
  }

  badge_html <- if (isTRUE(spot_row$is_safe)) {
    sprintf(
      "<div class='score-pill score-ok'><div class='score-val'>%.1f%%</div><div class='score-sub'>TOPSIS &bull; miejsce #%d</div></div>",
      spot_row$topsis_score, spot_row$rank
    )
  } else {
    sprintf(
      "<div class='score-pill score-warn'><div class='score-val'>&mdash;</div><div class='score-sub'>Spot odrzucony</div></div>"
    )
  }

  reject_banner <- if (!isTRUE(spot_row$is_safe)) {
    sprintf(
      "<div class='danger-box'><strong>Spot niebezpieczny dla Twojego profilu:</strong> %s</div>",
      esc(spot_row$reject_reason)
    )
  } else {
    ""
  }

  wind_cls <- switch(
    as.character(spot_row$wind_relation),
    "Od lądu (offshore)" = "kpi-good",
    "Boczny (cross-shore)" = "kpi-mid",
    "kpi-bad"
  )

  html_doc <- paste0(
    "<!DOCTYPE html>\n<html lang='pl'>\n<head>\n<meta charset='UTF-8'>\n",
    "<meta name='viewport' content='width=device-width, initial-scale=1.0'>\n",
    "<title>Karta Sesji SWELL-GEAR – ", esc(spot_row$name), "</title>\n",
    "<style>\n",
    ":root{--deep:#0F4C5C;--deep-d:#072430;--lagoon:#146373;--accent:#2A9D8F;--coral:#E76F51;--bg:#F5F2EA;--subtle:#F0ECE1;--border:#DCE6E9;--text:#0B3948;--muted:#52707A;}\n",
    "*{box-sizing:border-box;}\n",
    "body{font-family:'Plus Jakarta Sans','Segoe UI',system-ui,Arial,sans-serif;background:var(--bg);color:var(--text);margin:0;padding:24px;-webkit-print-color-adjust:exact;print-color-adjust:exact;}\n",
    ".sheet{max-width:880px;margin:0 auto;background:#fff;border-radius:16px;border:1px solid var(--border);overflow:hidden;box-shadow:0 8px 26px rgba(11,57,72,0.09);}\n",
    ".hdr{background:linear-gradient(115deg,var(--deep-d) 0%,var(--deep) 55%,var(--lagoon) 100%);color:#fff;padding:22px 26px;border-bottom:3px solid var(--accent);display:flex;justify-content:space-between;align-items:center;gap:16px;flex-wrap:wrap;}\n",
    ".hdr-kicker{font-size:11px;font-weight:700;text-transform:uppercase;letter-spacing:0.08em;color:#a7e3dc;margin-bottom:4px;}\n",
    ".hdr h1{margin:0 0 6px 0;font-size:22px;line-height:1.2;}\n",
    ".hdr .sub{font-size:13px;color:#d9eef2;}\n",
    ".score-pill{min-width:128px;text-align:center;padding:10px 14px;border-radius:12px;color:#fff;box-shadow:0 4px 12px rgba(0,0,0,0.18);}\n",
    ".score-ok{background:linear-gradient(135deg,#15803d,#2a9d8f);}\n",
    ".score-warn{background:linear-gradient(135deg,#b91c1c,#dc2626);}\n",
    ".score-val{font-family:'JetBrains Mono',Consolas,monospace;font-size:24px;font-weight:700;line-height:1.1;}\n",
    ".score-sub{font-size:11px;font-weight:600;opacity:0.92;margin-top:2px;}\n",
    ".content{padding:22px 26px;display:flex;flex-direction:column;gap:16px;}\n",
    ".danger-box{background:linear-gradient(135deg,#fef2f2,#fee2e2);border:1px solid #fca5a5;border-left:4px solid #dc2626;color:#7f1d1d;padding:11px 14px;border-radius:8px;font-size:13.5px;}\n",
    ".kpi-grid{display:grid;grid-template-columns:repeat(4,1fr);gap:12px;}\n",
    ".kpi{background:#f7fafb;border:1px solid var(--border);border-top:3px solid var(--accent);border-radius:10px;padding:10px 12px;}\n",
    ".kpi-good{border-top-color:#16a34a;background:#f0fdf4;}\n",
    ".kpi-mid{border-top-color:#d97706;background:#fffbeb;}\n",
    ".kpi-bad{border-top-color:#dc2626;background:#fef2f2;}\n",
    ".kpi-lbl{font-size:10.5px;font-weight:700;text-transform:uppercase;letter-spacing:0.06em;color:var(--muted);}\n",
    ".kpi-val{font-family:'JetBrains Mono',Consolas,monospace;font-size:18px;font-weight:700;color:var(--deep);margin:3px 0 2px 0;}\n",
    ".kpi-sub{font-size:11.5px;color:var(--muted);line-height:1.3;}\n",
    ".grid{display:grid;grid-template-columns:1fr 1fr;gap:16px;}\n",
    "@media(max-width:700px){.kpi-grid{grid-template-columns:1fr 1fr;}.grid{grid-template-columns:1fr;}}\n",
    ".box{background:#ffffff;border:1px solid var(--border);border-radius:10px;padding:14px 16px;}\n",
    ".box h2{margin:0 0 10px 0;font-size:12.5px;text-transform:uppercase;letter-spacing:0.06em;color:var(--deep);border-bottom:1px solid rgba(15,76,92,0.1);padding-bottom:6px;}\n",
    "table{width:100%;border-collapse:collapse;font-size:13px;}\n",
    "td{padding:6px 0;border-bottom:1px dashed rgba(15,76,92,0.12);vertical-align:top;}\n",
    "td:first-child{color:var(--muted);width:44%;}\n",
    "td:last-child{font-weight:600;text-align:right;color:var(--text);}\n",
    "tr:last-child td{border-bottom:none;}\n",
    ".chips{display:flex;flex-wrap:wrap;gap:8px;margin:8px 0;}\n",
    ".chip{background:#eef5f7;border:1px solid rgba(15,76,92,0.12);border-radius:999px;padding:3px 10px;font-size:12px;font-weight:600;color:var(--deep);}\n",
    ".warn{background:#fff7ed;border-left:4px solid #d97706;padding:10px 13px;border-radius:0 8px 8px 0;font-size:13px;color:#78350f;margin-top:10px;}\n",
    ".desc{font-size:13.2px;line-height:1.5;margin:6px 0;}\n",
    ".note{font-size:12px;color:var(--muted);font-style:italic;margin-top:8px;}\n",
    ".ftr{background:#f8fbfc;border-top:1px solid var(--border);padding:10px 26px;font-size:11.5px;color:var(--muted);display:flex;justify-content:space-between;}\n",
    "@media print{body{background:#fff;padding:0;}.sheet{box-shadow:none;border:none;}}\n",
    "</style>\n</head>\n<body>\n<div class='sheet'>\n",
    "<div class='hdr'>\n<div>",
    "<div class='hdr-kicker'>SWELL-GEAR &bull; Karta Planowanej Sesji Surfingowej</div>\n",
    "<h1>", esc(spot_row$name), " (", esc(spot_row$country), ")</h1>\n",
    "<div class='sub'>", esc(mode_str), "</div>\n",
    "</div>\n", badge_html, "\n</div>\n",
    "<div class='content'>\n",
    reject_banner, "\n",
    "<div class='kpi-grid'>\n",
    "<div class='kpi'><div class='kpi-lbl'>Fala i okres</div><div class='kpi-val'>", sprintf("%.2f m", spot_row$wave_height), "</div><div class='kpi-sub'>", sprintf("%.1f s &bull; %s &bull; E=%.1f", spot_row$wave_period, deg_to_compass(spot_row$wave_dir), spot_row$wave_energy), "</div></div>\n",
    "<div class='kpi ", wind_cls, "'><div class='kpi-lbl'>Wiatr</div><div class='kpi-val'>", sprintf("%.0f km/h", spot_row$wind_speed), "</div><div class='kpi-sub'>", sprintf("z %s &bull; %s", deg_to_compass(spot_row$wind_dir), esc(spot_row$wind_relation)), "</div></div>\n",
    "<div class='kpi'><div class='kpi-lbl'>Temperatura wody</div><div class='kpi-val'>", sprintf("%.1f &deg;C", spot_row$water_temp), "</div><div class='kpi-sub'>", sprintf("pow. %.1f&deg;C &bull; odczuw. %.1f&deg;C", spot_row$air_temp, spot_row$effective_temp), "</div></div>\n",
    "<div class='kpi'><div class='kpi-lbl'>Tłok i poziom</div><div class='kpi-val'>", sprintf("%d / 10", spot_row$crowd_level), "</div><div class='kpi-sub'>", esc(spot_row$min_level), "</div></div>\n",
    "</div>\n",
    "<div class='grid'>\n",
    "<div class='box'><h2>Deska i stateczniki</h2><table>",
    "<tr><td>Typ deski</td><td>", esc(gear$board_type), "</td></tr>",
    "<tr><td>Optymalny litraż</td><td>", sprintf("%.1f L", gear$volume_l), "</td></tr>",
    "<tr><td>Układ stateczników</td><td>", esc(gear$fin_setup), "</td></tr>",
    "</table><div class='note'>", esc(gear$board_reason), "</div></div>\n",
    "<div class='box'><h2>Pianka, akcesoria i wosk</h2><table>",
    "<tr><td>Pianka neoprenowa</td><td>", esc(gear$wetsuit), "</td></tr>",
    "<tr><td>Akcesoria termiczne</td><td>", esc(gear$accessories), "</td></tr>",
    "<tr><td>Wosk surfingowy</td><td>", esc(gear$wax), "</td></tr>",
    "</table><div class='note'>", esc(gear$thermal_reason), "</div></div>\n",
    "</div>\n",
    "<div class='box'><h2>Przewodnik po spocie i profil surfera</h2>",
    "<p class='desc'><strong>Charakterystyka fali:</strong> ", esc(spot_row$wave_description), "</p>",
    "<div class='chips'>",
    "<span class='chip'>Region: ", esc(spot_row$region), "</span>",
    "<span class='chip'>Dno: ", esc(spot_row$bottom_type), "</span>",
    "<span class='chip'>Optymalny pływ: ", esc(spot_row$optimal_tide), "</span>",
    "<span class='chip'>Profil: ", sprintf("%.0f kg", profile$weight_kg), " &bull; ", esc(profile$level), " &bull; zimno: ", esc(profile$cold_sensitivity), "</span>",
    "</div>",
    "<div class='warn'><strong>Lokalne zagrożenia:</strong> ", esc(spot_row$hazards), "</div>",
    "</div>\n</div>\n",
    "<div class='ftr'><span>Wygenerowano w aplikacji SWELL-GEAR (R Shiny)</span><span>",
    format(Sys.time(), "%Y-%m-%d %H:%M"), "</span></div>\n",
    "</div>\n</body>\n</html>\n"
  )

  out_con <- file(file_path, open = "wb")
  on.exit(close(out_con), add = TRUE)
  writeBin(charToRaw(enc2utf8(html_doc)), out_con)
  invisible(file_path)
}
