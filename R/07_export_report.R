# R/07_export_report.R
# Generator karty planowanej sesji i eksport raportu do HTML oraz CSV (UTF-8 z BOM) (HU-14)

# W planerze data wiersza jest technicznym kluczem miesiąca, a nie terminem sesji.
session_export_filename <- function(spot_row, profile, extension) {
  if (identical(profile$data_mode, "seasonal")) {
    return(sprintf("SWELL-GEAR_Sezon_%s_%02d.%s", spot_row$spot_id, profile$seasonal_month, extension))
  }
  sprintf("SWELL-GEAR_Sesja_%s_%s.%s", spot_row$spot_id, as.character(spot_row$date), extension)
}

session_period <- function(spot_row, profile) {
  if (identical(profile$data_mode, "seasonal")) {
    months_pl <- c(
      "Styczeń", "Luty", "Marzec", "Kwiecień", "Maj", "Czerwiec",
      "Lipiec", "Sierpień", "Wrzesień", "Październik", "Listopad", "Grudzień"
    )
    return(list(
      date = "", month = profile$seasonal_month, period = months_pl[as.integer(profile$seasonal_month)],
      mode = "Planer sezonowy · statystyki z 5 lat", offline = FALSE, timestamp = ""
    ))
  }

  date <- as.Date(spot_row$date)
  source <- if (isTRUE(spot_row$is_estimated)) "Szacowana wysokość i okres fali" else "Prognoza morska"
  timestamp <- if (inherits(profile$timestamp, "POSIXt") && !is.na(profile$timestamp)) {
    format(profile$timestamp, "%d.%m.%Y %H:%M", tz = "Europe/Warsaw")
  } else {
    ""
  }
  list(
    date = as.character(date), month = "", period = format(date, "%d.%m.%Y"),
    mode = sprintf("%s · dzień %d z 14", source, profile$forecast_day),
    offline = isTRUE(profile$is_offline), timestamp = timestamp
  )
}

#' Tworzy jednowierszową tabelę podsumowującą sesję surfingową na potrzeby eksportu CSV
build_session_export_table <- function(spot_row, gear, profile) {
  period <- session_period(spot_row, profile)
  admitted <- isTRUE(spot_row$is_safe)
  safety_str <- if (admitted) "Dopuszczony" else paste("Odrzucony –", spot_row$reject_reason)

  data.frame(
    Data_sesji = period$date,
    Tryb_analizy = paste(period$mode, period$period, sep = " · "),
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
    Rekomendowana_deska = if (admitted) gear$board_type else "",
    Litraz_deski_L = if (admitted) gear$volume_l else "",
    Uklad_statecznikow = if (admitted) gear$fin_setup else "",
    Rekomendowana_pianka = if (admitted) gear$wetsuit else "",
    Akcesoria_termiczne = if (admitted) gear$accessories else "",
    Wosk = if (admitted) gear$wax else "",
    Miesiac_planera = period$month,
    Prognoza_offline = if (!nzchar(period$date)) "" else if (period$offline) "Tak" else "Nie",
    Pobrano_prognoze_czas_polski = period$timestamp,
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

# Autonomiczna karta korzysta tylko z czcionek systemowych i stylów osadzonych w pliku.
session_card_css <- r"(
  :root {
    --ink: #102f41;
    --muted: #506975;
    --line: #d3e2e7;
    --teal: #007f79;
    --blue: #2377ce;
    --paper: #f2f6f7;
  }
  * { box-sizing: border-box; }
  body {
    margin: 0;
    padding: clamp(12px, 3vw, 36px);
    background: var(--paper);
    color: var(--ink);
    font: 15px/1.5 Manrope, 'Segoe UI', system-ui, sans-serif;
    font-variant-numeric: tabular-nums;
    overflow-wrap: anywhere;
  }
  main {
    max-width: 860px;
    margin: auto;
    border-radius: 20px;
    border: 1px solid var(--line);
    background: white;
    padding: 0 clamp(16px, 4vw, 40px);
    box-shadow: 0 8px 30px #102f410a;
  }
  h1, h2, p, dl, dd { margin: 0; }
  h1 { font-size: clamp(1.6em, 4vw, 2.2em); line-height: 1.15; letter-spacing: -.035em; }
  h2 { font-size: 1.18em; line-height: 1.25; letter-spacing: -.02em; margin-bottom: .65em; }
  header, footer, .brand, .title { display: flex; align-items: center; gap: .75em; }
  header, footer, .title { justify-content: space-between; }
  header { padding-block: 1em; border-bottom: 1px solid var(--line); }
  .brand { letter-spacing: .04em; font-weight: 800; }
  .brand svg { color: var(--teal); }
  button {
    background: white;
    border: 1px solid var(--line);
    border-radius: 10px;
    font: inherit;
    font-size: .9em;
    font-weight: 650;
    color: var(--ink);
    padding: .65em 1em;
    min-height: 44px;
    cursor: pointer;
  }
  button:hover { background: var(--paper); border-color: var(--teal); }
  button:focus-visible { outline: 3px solid var(--blue); outline-offset: 3px; }
  .title { padding-block: 1.4em; }
  .period { font-weight: 700; color: var(--teal); margin-bottom: .4em; }
  .sub { margin-top: .5em; color: var(--muted); font-size: .92em; }
  .score { text-align: right; flex: none; }
  .score strong { display: block; color: var(--teal); font-size: 2.2em; line-height: 1.15; }
  .score span, dt, footer { color: var(--muted); font-size: .9em; }
  .note {
    margin: 0 0 1.2em;
    border-left: 4px solid #ca611e;
    background: #fff5ea;
    color: #803907;
    border-radius: 0 10px 10px 0;
    padding: .8em 1em;
  }
  .note strong { display: block; }
  .rejected { color: #942a24; background: #fff2f0; border-color: #bf453d; }
  .metrics {
    display: grid;
    grid-template-columns: repeat(4, 1fr);
    gap: 1em;
    padding: 1.1em;
    background: var(--paper);
    border-radius: 12px;
    border: 1px solid var(--line);
  }
  .metrics strong { display: block; font-size: 1.45em; letter-spacing: -.025em; }
  .metrics span { font-size: .9em; color: var(--muted); display: block; }
  .spot { margin-block: 1.4em; }
  .spot dl, .gear { display: grid; column-gap: 1.5em; }
  .spot dl { grid-template-columns: repeat(3, 1fr); margin: .8em 0; row-gap: .5em; }
  .spot dd, .gear dd { font-weight: 600; }
  .gear { grid-template-columns: 1fr 1fr; margin-bottom: 1.4em; }
  .gear dl div {
    border-top: 1px solid var(--line);
    padding-block: .55em;
    display: grid;
    grid-template-columns: 30% 1fr;
    column-gap: .5em;
    align-items: baseline;
  }
  .gear dt { overflow-wrap: normal; }
  .profile { border-top: 1px solid var(--line); padding-block: 1.2em; }
  .profile h2 { margin-bottom: .3em; }
  footer { flex-wrap: wrap; border-top: 1px solid var(--line); padding-block: 1em; font-size: .8em; }
  @media screen and (max-width: 760px) {
    .metrics, .spot dl { grid-template-columns: 1fr 1fr; }
    .gear { grid-template-columns: 1fr; row-gap: 1em; }
  }
  @media screen and (max-width: 560px) {
    .title { flex-direction: column; align-items: stretch; }
    .score { text-align: left; display: flex; align-items: center; gap: .8em; }
    .score strong { font-size: 1.6em; }
    .metrics { padding: .85em; }
    .metrics strong { font-size: 1.25em; }
    .spot dl { grid-template-columns: 1fr; }
    .gear dl div { grid-template-columns: 35% 1fr; }
  }
  @media screen and (max-width: 380px) {
    .gear dl div { grid-template-columns: 1fr; }
    .brand { gap: .4em; font-size: .9em; }
    .metrics { gap: .75em; }
  }
  @page { size: A4; margin: 13mm; }
  @media print {
    body { font-size: 10pt; padding: 0; background: white; }
    button { display: none; }
    main { padding: 0; border: 0; box-shadow: none; }
    header, footer { padding-block: .65em; }
    .title, .profile { padding-block: 1em; }
    .title, .note, section, .gear, .metrics { break-inside: avoid; }
    .spot { margin-block: 1em; }
    .gear { margin-bottom: .65em; }
  }
)"

#' Zapisuje samodzielną kartę sesji w formacie HTML5
write_session_html <- function(file_path, spot_row, gear, profile) {
  t <- htmltools::tags
  period <- session_period(spot_row, profile)
  admitted <- isTRUE(spot_row$is_safe)
  seasonal <- identical(profile$data_mode, "seasonal")
  title <- if (seasonal) "Karta sezonowa" else "Karta sesji"
  exported <- format(Sys.time(), "%d.%m.%Y %H:%M", tz = "Europe/Warsaw")

  # Tekst z bazy spotów trafia do węzłów tekstowych, które htmltools automatycznie koduje.
  number <- function(x, unit = "", digits = 1) {
    if (!is.finite(x)) return("—")
    paste0(formatC(x, format = "f", digits = digits, decimal.mark = ","), unit)
  }
  metric <- function(term, value, detail) {
    t$div(t$dt(term), t$dd(t$strong(value), t$span(detail)))
  }
  field <- function(term, value) t$div(t$dt(term), t$dd(value))
  source_label <- if (nzchar(period$timestamp)) {
    paste("Open-Meteo · pobrano", period$timestamp)
  } else {
    "Open-Meteo"
  }

  page <- t$html(
    lang = "pl",
    t$head(
      t$meta(charset = "UTF-8"),
      t$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      t$title(paste(spot_row$name, period$period, "SWELL-GEAR", sep = " · ")),
      t$style(htmltools::HTML(session_card_css))
    ),
    t$body(
      t$main(
        t$header(
          t$div(
            class = "brand",
            htmltools::HTML("<svg aria-hidden='true' width='36' height='33' xmlns='http://www.w3.org/2000/svg' viewBox='0 0 48 44'>
<circle cx='34' cy='10' r='7' fill='#ffac64'/>
<path fill='#00847e' d='M1 30C15 29 9 2 28 3c-3 2-7 6-7 11 0 9 9 14 25 8-7 8-19 10-28 5-6 4-11 5-17 3Z'/>
<path fill='#10b3a5' d='M3 36c9-1 12-6 19-4 9 3 14 3 22-1-8 9-16 9-24 6-6-2-10 2-17-1Z'/>
</svg>"),
            "SWELL-GEAR"
          ),
          t$button(type = "button", onclick = "window.print()", "Drukuj kartę")
        ),
        t$div(
          class = "title",
          t$div(
            t$p(class = "period", paste(title, period$period, sep = " · ")),
            t$h1(spot_row$name),
            t$p(class = "sub", paste(spot_row$country, period$mode, sep = " · "))
          ),
          if (admitted) t$div(
            class = "score",
            t$strong(number(spot_row$topsis_score, "%")),
            t$span(paste0("TOPSIS · ", spot_row$rank, ". miejsce"))
          )
        ),
        if (!admitted) t$p(
          class = "note rejected",
          t$strong("Spot odrzucony dla Twojego profilu"),
          spot_row$reject_reason
        ),
        if (period$offline) t$p(
          class = "note",
          t$strong("Tryb offline · zapisana prognoza"),
          if (nzchar(period$timestamp)) paste("Prognozę pobrano", period$timestamp, "czasu polskiego. "),
          "Warunki mogły się zmienić. Odśwież prognozę przed wyjazdem."
        ),
        t$dl(
          class = "metrics",
          metric("Fala", number(spot_row$wave_height, " m", 2),
                 paste(number(spot_row$wave_period, " s"), deg_to_compass(spot_row$wave_dir), sep = " · ")),
          metric("Wiatr", number(spot_row$wind_speed, " km/h", 0),
                 paste(deg_to_compass(spot_row$wind_dir), spot_row$wind_relation, sep = " · ")),
          metric("Woda", number(spot_row$water_temp, "°C"),
                 paste("Powietrze", number(spot_row$air_temp, "°C"))),
          metric("Tłok", number(spot_row$crowd_level, "/10", 0), "Typowe obłożenie")
        ),
        t$section(
          class = "spot",
          t$h2("Warunki na spocie"),
          t$p(spot_row$wave_description),
          t$dl(
            field("Dno", spot_row$bottom_type),
            field("Optymalny pływ", spot_row$optimal_tide),
            field("Minimalny poziom", spot_row$min_level)
          ),
          t$p(class = "note", t$strong("Lokalne zagrożenia"), spot_row$hazards)
        ),
        if (admitted) t$div(
          class = "gear",
          t$section(
            t$h2("Deska i stateczniki"),
            t$dl(
              field("Typ deski", gear$board_type),
              field("Litraż", number(gear$volume_l, " L")),
              field("Stateczniki", gear$fin_setup)
            ),
            t$p(class = "sub", sprintf("%s energia fali (H² × T = %s).",
                                       spot_row$wave_energy_cat, number(spot_row$wave_energy)))
          ),
          t$section(
            t$h2("Pianka i akcesoria"),
            t$dl(
              field("Pianka", gear$wetsuit),
              field("Akcesoria", gear$accessories),
              field("Wosk", gear$wax)
            ),
            t$p(class = "sub", paste0("Piankę dobrano do temperatury odczuwalnej ",
                                      number(spot_row$effective_temp, "°C"), "."))
          )
        ),
        t$section(
          class = "profile",
          t$h2("Twój profil"),
          t$p(paste(profile$level, number(profile$weight_kg, " kg", 0),
                    paste(tolower(profile$cold_sensitivity), "wrażliwość na zimno"), sep = " · ")),
          t$p(class = "sub",
              if (seasonal) "Statystyki opisują typowe warunki w wybranym miesiącu. ",
              "Przed wejściem do wody sprawdź aktualną prognozę i lokalne ostrzeżenia.")
        ),
        t$footer(
          t$span(if (period$offline) "Open-Meteo · kopia offline" else source_label),
          t$span(paste("Kartę zapisano", exported, "czasu polskiego"))
        )
      )
    )
  )

  out_con <- file(file_path, open = "wb")
  on.exit(close(out_con), add = TRUE)
  # W przeciwieństwie do as.character() doRenderTags zachowuje osadzony <head>.
  html <- paste0("<!DOCTYPE html>\n", htmltools::doRenderTags(page), "\n")
  writeBin(charToRaw(enc2utf8(html)), out_con)
  invisible(file_path)
}
