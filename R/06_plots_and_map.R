# Karta spotu i ranking. Wykresy i mapa mają osobne moduły 08 i 09.
pl_num <- function(x, digits = 1L) {
  formatC(x, format = "f", digits = digits, decimal.mark = ",")
}

# Zachowujemy pełną nazwę w szczegółach, w widoku skróconym oddzielamy miejscowość od plaży.
spot_label <- function(name, country) {
  area <- ifelse(grepl(" – ", name), sub(" – .*", "", name), "")
  beach <- sub("^.* – ", "", name)
  title <- sub(" \\(.*", "", beach)
  extra <- ifelse(grepl(" \\(", beach), sub(".*\\((.*)\\)$", "\\1", beach), "")
  list(title = title, area = ifelse(nzchar(area), area, country),
       place = paste0(ifelse(nzchar(extra), paste0(extra, " · "), ""),
                      ifelse(nzchar(area), paste0(area, ", "), ""), country))
}

# Dane liczbowe pozostają w oddzielnych kolumnach, tak aby sortowanie w DT
# nie zależało od formatowania, przecinków dziesiętnych ani symboli jednostek.
build_ranking_dt <- function(ranked_df, selected_spot_id = NULL) {
  df <- ranked_df
  label <- spot_label(df$name, df$country)
  esc <- htmltools::htmlEscape
  hint <- ifelse(df$is_safe, "W rankingu", df$reject_reason)
  flag <- c(Polska = "pl", Hiszpania = "es", Portugalia = "pt", Francja = "fr")[df$country]
  score <- ifelse(df$is_safe, paste0(pl_num(df$topsis_score), "%"), "×")
  tone <- ifelse(!df$is_safe, "out", ifelse(df$topsis_score >= 75, "high",
                                            ifelse(df$topsis_score >= 55, "mid", "low")))
  tbl <- data.frame(
    rank = ifelse(df$is_safe, df$rank, 999L),
    spot = sprintf(paste0("<button type='button' class='spot-name' data-spot='%s' title='%s' aria-label='%s'>",
                          "<b>%s</b><small><span class='flag %s'></span>%s</small></button>"),
                   esc(df$spot_id, TRUE), esc(paste(df$name, hint, sep = " · "), TRUE),
                   esc(paste(df$name, df$country, hint, score, sep = ", "), TRUE),
                   esc(label$title), flag, esc(label$area)),
    wave = sprintf("<b>%s m</b><small>%s s</small>", pl_num(df$wave_height, 2), pl_num(df$wave_period)),
    wind = sprintf("<b>%s km/h</b><small>%s</small>", pl_num(df$wind_speed, 0), esc(sub(" \\(.*", "", df$wind_relation))),
    score = sprintf("<span class='score %s' title='%s'>%s</span>", tone, esc(hint, TRUE), score),
    wave_num = df$wave_height, wind_num = df$wind_speed, score_num = ifelse(df$is_safe, df$topsis_score, -1),
    content = esc(paste(df$name, df$country, iconv(df$name, to = "ASCII//TRANSLIT"))), id = df$spot_id,
    period = df$wave_period, water = df$water_temp, wind_type = esc(df$wind_relation),
    status = esc(hint), country = esc(df$country), stringsAsFactors = FALSE
  )
  DT::datatable(
    tbl, rownames = FALSE, selection = "none", escape = FALSE,
    colnames = c("#", "Spot", "Fala", "Wiatr", "Ocena", names(tbl)[6:10],
                 "Okres (s)", "Woda (°C)", "Wiatr a brzeg", "Status", "Kraj"),
    class = "sg-rank", callback = DT::JS("window.sgRanking(table);"),
    options = list(
      dom = "t", pageLength = 5L, autoWidth = FALSE, order = list(list(4, "desc")),
      columnDefs = list(
        list(targets = 0, render = DT::JS("function(n, t) {return t==='display' && n===999?'—':n;}")),
        list(targets = 2, orderData = 5L), list(targets = 3, orderData = 6L),
        list(targets = 4, orderData = 7L, orderSequence = list("desc", "asc")),
        list(targets = 5:14, visible = FALSE),
        list(targets = c(10, 11), render = DT::JS("function(n, t) { return t==='display'?Number(n).toFixed(1).replace('.', ','):n; }")),
        list(targets = c(0, 2:7, 9:14), searchable = FALSE)
      ),
      language = list(zeroRecords = "Brak wyników. Zmień nazwę lub kraj.",
                      aria = list(sortAscending = " – sortuj rosnąco", sortDescending = " – sortuj malejąco"))
    )
  )
}

build_spot_card_ui <- function(spot_row, gear) {
  s <- spot_row
  label <- spot_label(s$name, s$country)
  safe <- isTRUE(s$is_safe)
  metric <- function(glyph, name, value, units, note) {
    div(class = "metric", div(class = "metric-title", sg_icon(glyph), name),
        div(class = "measurement", value, tags$small(units)), div(class = "note", note))
  }
  div(class = "spot-overview", "data-id" = s$spot_id,
    div(class = "scenery",
      div(class = "spot-intro",
        if (safe) div(class = "rank-tag", sg_icon("trophy"), sprintf("Nr %d w rankingu", s$rank),
                      span(class = "tag-line"), paste0(pl_num(s$topsis_score), "% dopasowania"))
        else div(class = "rank-tag excluded", sg_icon("warn"), "Spot odrzucony"),
        tags$h1(class = if (nchar(label$title) > 12) "long-name", label$title),
        div(class = "location", sg_icon("pin"), label$place),
        if (!safe) div(class = "reason", s$reject_reason),
        div(class = "spot-actions",
            tags$button(type = "button", class = "light-button", "data-open" = "details",
                        "Szczegóły spotu", sg_icon("diagonal")),
            icon_button("export_menu", "download", "Pobierz kartę sesji", "data-open" = "session_files"))
      )
    ),
    div(class = "metrics",
        metric("wave", "Fala", pl_num(s$wave_height, 2), "m", paste("Z", deg_to_compass(s$wave_dir), "·", paste0(s$wave_dir, "°"))),
        metric("timer", "Okres fali", pl_num(s$wave_period), "s", paste(s$wave_energy_cat, "fala")),
        metric("wind", "Wiatr", pl_num(s$wind_speed, 0), "km/h",
               paste(sub(" \\(.*", "", s$wind_relation), "·", deg_to_compass(s$wind_dir))),
        metric("temp", "Woda", pl_num(s$water_temp), "°C", paste0("Powietrze ", pl_num(s$air_temp), "°C")))
  )
}

gear_summary <- function(s, gear, has_match) {
  if (!isTRUE(s$is_safe)) {
    return(div(class = "gear-empty", sg_icon("warn"), tags$h3("Brak rekomendacji sprzętu"),
               tags$p(s$reject_reason), tags$p(s$hazards),
               if (has_match) tags$button(type = "button", class = "primary", id = "back_best",
                                          "Pokaż najlepszy spot", sg_icon("arrow"))
               else tags$p("Sprawdź inny okres lub region.")))
  }
  board <- sub(".*\\((.*)\\)$", "\\1", gear$board_type)
  div(class = "gear-body",
    div(class = "kit-item",
        div(class = "gear-art board", render_board_svg(gear$board_type)),
        div(tags$small("Deska"), tags$h3(board, " · ", pl_num(gear$volume_l), " l"),
            tags$p(gear$fin_setup))),
    div(class = "kit-item",
        div(class = "gear-art suit", render_wetsuit_svg(gear$wetsuit)),
        div(tags$small("Ochrona termiczna"), tags$h3(gear$wetsuit),
            tags$p(if (startsWith(gear$accessories, "Brak")) "Bez dodatkowych akcesoriów" else gear$accessories))),
    div(class = "wax", "Wosk", tags$b(gear$wax)),
    div(class = "caution", sg_icon("warn"), div(tags$b("Lokalne zagrożenia"), tags$p(s$hazards)))
  )
}

spot_details <- function(s, gear, profile) {
  datum <- function(key, value) div(tags$dt(key), tags$dd(value))
  angle <- function(n) paste0(n, "° (", deg_to_compass(n), ")")
  period <- session_period(s, profile)
  tagList(
    tags$h2(id = "details_title", s$name),
    tags$p(class = "note", paste(s$country, period$period, period$mode, sep = " · ")),
    if (!isTRUE(s$is_safe)) div(class = "caution", sg_icon("warn"), tags$b(s$reject_reason)),
    tags$p(s$wave_description),
    div(class = "caution", sg_icon("warn"), div(tags$b("Lokalne zagrożenia"), tags$p(s$hazards))),
    tags$dl(class = "facts",
      datum("Dno", s$bottom_type), datum("Pływ", s$optimal_tide),
      datum("Tłok", paste0(s$crowd_level, "/10")), datum("Minimalny poziom", s$min_level)),
    tags$h3("Fale i wiatr"),
    div(class = "directions",
        render_compass_svg(s$beach_azimuth, s$wave_dir, s$wind_dir, s$wind_relation),
        div(div("Azymut plaży · ", angle(s$beach_azimuth)),
            div("Fala z ", angle(s$wave_dir), " · ", pl_num(s$wave_height, 2), " m · ", pl_num(s$wave_period), " s"),
            div("Wiatr z ", angle(s$wind_dir), " · ", pl_num(s$wind_speed), " km/h"),
            tags$b(s$wind_relation))),
    tags$p(sprintf("Energia fali %s (H² × T = %s). Temperatura wody %s°C, powietrza %s°C, odczuwalna na lądzie %s°C.",
                   tolower(s$wave_energy_cat), pl_num(s$wave_energy), pl_num(s$water_temp), pl_num(s$air_temp), pl_num(s$air_apparent_temp))),
    if (isTRUE(s$is_safe)) tagList(
      tags$h3("Sprzęt na sesję"),
      tags$b(gear$board_type), tags$p(sprintf("Przy masie %s kg i tej energii fali proponowany litraż wynosi %s l. Układ stateczników — %s.",
                                      profile$weight_kg, pl_num(gear$volume_l), gear$fin_setup)),
      tags$b(gear$wetsuit), tags$p(gear$accessories, ". Wosk ", gear$wax, "."),
      tags$p(class = "note", paste("Temperatura efektywna przy doborze pianki wynosi", paste0(pl_num(s$effective_temp), "°C.")))
    )
  )
}

render_wetsuit_svg <- function(text) {
  short <- grepl("krótka|UV", text)
  hood <- if (grepl("kaptur", text)) "<path d='M31 19Q28 0 40 2T49 19' fill='#235362'/>" else ""
  sleeve <- if (short) "L14 38 24 43" else "L5 65 13 68 27 38"
  legs <- if (short) "L27 80 38 80 40 64 42 80 53 80" else "L24 114 34 114 40 68 46 114 56 114"
  htmltools::HTML(sprintf(
    "<svg viewBox='0 0 80 120' aria-hidden='true'>%s
      <path d='M31 14L18 21%s 27 48 24 61 %s 56 61 53 48 53 38 %s 62 21 49 14Q40 22 31 14Z' fill='#113345'/>
      <path d='M18 21L31 14Q40 22 49 14L62 21L55 33 40 29 25 33Z' fill='#167c80'/>
      <path d='M32 14Q40 27 48 14M26 35L54 30M23 60L37 70M57 60L43 70' fill='none' stroke='#66c8bd' stroke-width='1.5'/>
    </svg>", hood, sleeve, legs, if (short) "56 43 66 38" else "67 68 75 65"))
}
#' Precyzyjny kompas SVG (strefa offshore, linia brzegowa, wektor fali i wiatru)
render_compass_svg <- function(beach_azimuth, wave_dir, wind_dir, wind_relation) {
  wind_color <- if (grepl("offshore", wind_relation, ignore.case = TRUE)) {
    "#16A34A"
  } else if (grepl("cross", wind_relation, ignore.case = TRUE)) {
    "#D97706"
  } else {
    "#E76F51"
  }
  offshore_center <- (as.numeric(beach_azimuth) + 180) %% 360

  htmltools::HTML(sprintf(
    "<svg viewBox='0 0 110 110' style='width:92px;height:92px;flex-shrink:0;'>
      <circle cx='55' cy='55' r='46' fill='var(--bg-input)' stroke='var(--border-color)' stroke-width='1.5'/>
      <g transform='rotate(%.0f, 55, 55)'>
        <path d='M 55 55 L 55 11 A 44 44 0 0 1 99 55 Z' fill='#16A34A' opacity='0.14'/>
      </g>
      <text x='55' y='18' text-anchor='middle' font-size='8' font-weight='700' fill='var(--text-muted)'>N</text>
      <text x='93' y='58' text-anchor='middle' font-size='8' font-weight='700' fill='var(--text-muted)'>E</text>
      <text x='55' y='98' text-anchor='middle' font-size='8' font-weight='700' fill='var(--text-muted)'>S</text>
      <text x='17' y='58' text-anchor='middle' font-size='8' font-weight='700' fill='var(--text-muted)'>W</text>
      <g transform='rotate(%.0f, 55, 55)'>
        <line x1='20' y1='55' x2='90' y2='55' stroke='#D97706' stroke-width='3' stroke-linecap='round' opacity='0.75'/>
      </g>
      <g transform='rotate(%.0f, 55, 55)'>
        <line x1='55' y1='16' x2='55' y2='48' stroke='var(--accent)' stroke-width='2.5' stroke-linecap='round'/>
        <polygon points='55,51 50.5,43 59.5,43' fill='var(--accent)'/>
      </g>
      <g transform='rotate(%.0f, 55, 55)'>
        <line x1='55' y1='20' x2='55' y2='46' stroke='%s' stroke-width='2.5' stroke-dasharray='3 2' stroke-linecap='round'/>
        <polygon points='55,49 51,42 59,42' fill='%s'/>
      </g>
      <circle cx='55' cy='55' r='3' fill='var(--text-main)'/>
    </svg>",
    offshore_center - 45,
    as.numeric(beach_azimuth),
    as.numeric(wave_dir),
    as.numeric(wind_dir),
    wind_color, wind_color
  ))
}

#' Sylwetka SVG deski surfingowej dopasowana do klasy (Longboard / Mid-length / Fish / Shortboard)
render_board_svg <- function(board_type) {
  bt <- tolower(as.character(board_type))
  spec <- if (grepl("długa|longboard", bt)) {
    list(
      path = "M 40 6 C 55 6, 60 38, 60 85 C 60 136, 55 170, 40 174 C 25 170, 20 136, 20 85 C 20 38, 25 6, 40 6 Z",
      fins = "<circle cx='40' cy='152' r='4' fill='#2A9D8F'/><rect x='38' y='142' width='4' height='20' rx='2' fill='var(--accent)'/>"
    )
  } else if (grepl("szeroka|fish|groveler", bt)) {
    list(
      path = "M 40 14 C 55 24, 62 58, 60 104 C 58 136, 54 154, 51 166 L 40 154 L 29 166 C 26 154, 22 136, 20 104 C 18 58, 25 24, 40 14 Z",
      fins = "<circle cx='29' cy='144' r='4' fill='#2A9D8F'/><circle cx='51' cy='144' r='4' fill='#2A9D8F'/>"
    )
  } else if (grepl("krótka|shortboard", bt)) {
    list(
      path = "M 40 8 C 49 26, 55 58, 54 98 C 53 132, 48 158, 40 168 C 32 158, 27 132, 26 98 C 25 58, 31 26, 40 8 Z",
      fins = "<circle cx='40' cy='154' r='3.5' fill='#2A9D8F'/><circle cx='31' cy='143' r='3.5' fill='#2A9D8F'/><circle cx='49' cy='143' r='3.5' fill='#2A9D8F'/>"
    )
  } else {
    list(
      path = "M 40 10 C 53 18, 58 48, 57 90 C 56 132, 50 162, 40 170 C 30 162, 24 132, 23 90 C 22 48, 27 18, 40 10 Z",
      fins = "<circle cx='40' cy='154' r='3.5' fill='#2A9D8F'/><circle cx='30' cy='143' r='3.5' fill='#2A9D8F'/><circle cx='50' cy='143' r='3.5' fill='#2A9D8F'/>"
    )
  }

  htmltools::HTML(sprintf(
    "<svg viewBox='0 0 80 180' style='width:54px;height:108px;flex-shrink:0;'>
      <path d='%s' fill='#ffde9e' stroke='#173f4c' stroke-width='2.2'/>
      <line x1='40' y1='10' x2='40' y2='168' stroke='#2A9D8F' stroke-width='1.3' stroke-dasharray='3 2' opacity='0.85'/>
      %s
    </svg>",
    spec$path, spec$fins
  ))
}
