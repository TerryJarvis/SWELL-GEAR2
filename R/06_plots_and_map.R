# R/06_plots_and_map.R
# Interaktywna mapa spotów (leaflet), tabela rankingowa (DT) oraz wykresy analityczne (plotly) (HU-09 – HU-12)

#' Przesuwa punkt (lat, lon) o zadaną odległość (km) w kierunku azymutu (stopnie 0-360)
offset_latlon <- function(lat, lon, bearing_deg, dist_km) {
  rad <- bearing_deg * pi / 180
  dlat <- (dist_km / 111.32) * cos(rad)
  dlon <- (dist_km / (111.32 * cos(lat * pi / 180))) * sin(rad)
  list(lat = lat + dlat, lon = lon + dlon)
}

#' Zamienia kąt w stopniach na skrót kierunku róży wiatrów (N, NE, E, ...)
deg_to_compass <- function(deg) {
  dirs <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
  idx <- (floor(((deg %% 360) + 22.5) / 45) %% 8) + 1
  dirs[idx]
}

#' Inicjalizuje bazową mapę leaflet (renderowaną raz, aktualizowaną przez leafletProxy)
init_spot_map <- function() {
  pal <- leaflet::colorNumeric(
    palette = c("#dc2626", "#f59e0b", "#16a34a"),
    domain = c(0, 100)
  )

  leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 3, maxZoom = 14)) |>
    leaflet::addTiles(
      options = leaflet::tileOptions(noWrap = TRUE)
    ) |>
    leaflet::setView(lng = 2.0, lat = 44.0, zoom = 4) |>
    leaflet::addLegend(
      position = "bottomright",
      pal = pal,
      values = c(0, 25, 50, 75, 100),
      title = "Wynik TOPSIS (%)",
      opacity = 0.9,
      labFormat = leaflet::labelFormat(suffix = "%")
    ) |>
    leaflet::addControl(
      html = paste0(
        "<div style='background:rgba(255,255,255,0.92);padding:6px 9px;border-radius:6px;",
        "border:1px solid #cbd5e1;font-size:11px;line-height:1.4;'>",
        "<strong>Kierunki (wybrany spot):</strong><br/>",
        "<span style='color:#0284c7;font-weight:700;'>&#9644;</span> Kierunek fali (swell)<br/>",
        "<span style='color:#d97706;font-weight:700;'>&#9644;</span> Kierunek wiatru<br/>",
        "<span style='color:#334155;font-weight:700;'>- -</span> Ekspozycja plaży<br/>",
        "<span style='color:#64748b;font-weight:700;'>&#9679;</span> Odrzucony (niebezpieczny)",
        "</div>"
      ),
      position = "bottomleft"
    )
}

#' Aktualizuje markery spotów i wektory kierunków na mapie poprzez leafletProxy
update_spot_map_proxy <- function(proxy, ranked_df, selected_spot_id = NULL, zoom_to_bounds = FALSE) {
  proxy <- proxy |>
    leaflet::clearMarkers() |>
    leaflet::clearShapes()

  if (is.null(ranked_df) || nrow(ranked_df) == 0) {
    return(proxy)
  }

  pal <- leaflet::colorNumeric(
    palette = c("#dc2626", "#f59e0b", "#16a34a"),
    domain = c(0, 100),
    na.color = "#64748b"
  )

  marker_colors <- ifelse(ranked_df$is_safe, pal(ranked_df$topsis_score), "#64748b")
  is_selected <- !is.null(selected_spot_id) & ranked_df$spot_id == selected_spot_id
  marker_radius <- ifelse(is_selected, 11, 8)
  stroke_color <- ifelse(is_selected, "#0f4c5c", "#ffffff")
  stroke_weight <- ifelse(is_selected, 3.5, 1.5)

  labels <- lapply(seq_len(nrow(ranked_df)), function(i) {
    row <- ranked_df[i, ]
    score_line <- if (isTRUE(row$is_safe)) {
      sprintf("<strong>TOPSIS: %.1f%%</strong> (miejsce #%d)", row$topsis_score, row$rank)
    } else {
      sprintf("<strong style='color:#b91c1c;'>Odrzucony:</strong> %s", row$reject_reason)
    }
    htmltools::HTML(sprintf(
      "<div style='font-size:12px;line-height:1.35;'><strong>%s</strong> (%s)<br/>%s<br/>Fala: %.2f m / %.1f s (%s)<br/>Wiatr: %.0f km/h (%s) &bull; Woda: %.1f&deg;C</div>",
      row$name, row$country, score_line,
      row$wave_height, row$wave_period, deg_to_compass(row$wave_dir),
      row$wind_speed, row$wind_relation, row$water_temp
    ))
  })

  proxy <- proxy |>
    leaflet::addCircleMarkers(
      data = ranked_df,
      lng = ~lon,
      lat = ~lat,
      layerId = ~spot_id,
      radius = marker_radius,
      color = stroke_color,
      weight = stroke_weight,
      fillColor = marker_colors,
      fillOpacity = 0.9,
      label = labels
    )

  # Wektory kierunków (fala, wiatr, linia brzegowa) dla aktualnie wybranego spotu
  sel_row <- if (!is.null(selected_spot_id) && any(ranked_df$spot_id == selected_spot_id)) {
    ranked_df[ranked_df$spot_id == selected_spot_id, , drop = FALSE][1, ]
  } else {
    ranked_df[1, , drop = FALSE]
  }

  # Skala długości wektorów dobrana do regionu (mniejsza dla Polski, większa dla Europy)
  vec_len_km <- if (identical(sel_row$region, "Polska")) 18 else 45

  # 1. Kierunek ekspozycji plaży (od brzegu w morze)
  p_beach <- offset_latlon(sel_row$lat, sel_row$lon, sel_row$beach_azimuth, vec_len_km * 0.75)
  # 2. Kierunek fali (skąd nadchodzi rozkołys -> linia od morza do spotu)
  p_wave <- offset_latlon(sel_row$lat, sel_row$lon, sel_row$wave_dir, vec_len_km)
  # 3. Kierunek wiatru (skąd wieje wiatr -> linia do spotu)
  p_wind <- offset_latlon(sel_row$lat, sel_row$lon, sel_row$wind_dir, vec_len_km * 0.9)

  proxy <- proxy |>
    leaflet::addPolylines(
      lng = c(sel_row$lon, p_beach$lon),
      lat = c(sel_row$lat, p_beach$lat),
      color = "#334155",
      weight = 2.5,
      dashArray = "6, 6",
      opacity = 0.85,
      label = sprintf("Ekspozycja plaży: %d° (%s)", round(sel_row$beach_azimuth), deg_to_compass(sel_row$beach_azimuth))
    ) |>
    leaflet::addPolylines(
      lng = c(sel_row$lon, p_wave$lon),
      lat = c(sel_row$lat, p_wave$lat),
      color = "#0284c7",
      weight = 3.5,
      opacity = 0.9,
      label = sprintf("Kierunek fali (skąd): %d° (%s)", round(sel_row$wave_dir), deg_to_compass(sel_row$wave_dir))
    ) |>
    leaflet::addPolylines(
      lng = c(sel_row$lon, p_wind$lon),
      lat = c(sel_row$lat, p_wind$lat),
      color = "#d97706",
      weight = 3,
      opacity = 0.9,
      label = sprintf("Kierunek wiatru (skąd): %d° (%s) – %s", round(sel_row$wind_dir), deg_to_compass(sel_row$wind_dir), sel_row$wind_relation)
    )

  if (isTRUE(zoom_to_bounds)) {
    lng_rng <- range(ranked_df$lon, na.rm = TRUE)
    lat_rng <- range(ranked_df$lat, na.rm = TRUE)
    pad_lng <- max(0.8, diff(lng_rng) * 0.12)
    pad_lat <- max(0.5, diff(lat_rng) * 0.12)
    proxy <- proxy |>
      leaflet::flyToBounds(
        lng1 = lng_rng[1] - pad_lng,
        lat1 = lat_rng[1] - pad_lat,
        lng2 = lng_rng[2] + pad_lng,
        lat2 = lat_rng[2] + pad_lat
      )
  }

  proxy
}

#' Buduje tabelę rankingową DT z wynikami TOPSIS (HU-10)
build_ranking_dt <- function(ranked_df, selected_spot_id = NULL) {
  tbl <- data.frame(
    `#` = ifelse(ranked_df$is_safe, as.character(ranked_df$rank), "—"),
    Spot = ranked_df$name,
    Kraj = ranked_df$country,
    `TOPSIS (%)` = ranked_df$topsis_score,
    `Fala (m)` = round(ranked_df$wave_height, 2),
    `Okres (s)` = round(ranked_df$wave_period, 1),
    `Wiatr (km/h)` = round(ranked_df$wind_speed, 0),
    `Wiatr vs brzeg` = ranked_df$wind_relation,
    `Woda (°C)` = round(ranked_df$water_temp, 1),
    Status = ifelse(ranked_df$is_safe, "Dopuszczony", paste0("Odrzucony: ", ranked_df$reject_reason)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  sel_idx <- if (!is.null(selected_spot_id)) which(ranked_df$spot_id == selected_spot_id)[1] else NA_integer_
  selection <- if (is.na(sel_idx)) "single" else list(mode = "single", selected = sel_idx)

  no_safe_caption <- if (!any(ranked_df$is_safe, na.rm = TRUE)) {
    htmltools::tags$caption(
      class = "sg-dt-caption-warn",
      "Brak spotów spełniających kryteria bezpieczeństwa dla wybranych ustawień — zmień dzień, region lub poziom zaawansowania."
    )
  } else {
    NULL
  }

  DT::datatable(
    tbl,
    rownames = FALSE,
    selection = selection,
    caption = no_safe_caption,
    class = "compact hover sg-dt",
    options = list(
      pageLength = 10,
      lengthMenu = c(5, 10, 20),
      order = list(),
      scrollX = TRUE,
      columnDefs = list(
        list(className = "dt-center", targets = c(0, 3, 4, 5, 6, 8)),
        list(
          targets = 3,
          render = DT::JS("function(d, type){ if (type !== 'display') return d; return (d === null || d === undefined) ? '—' : Number(d).toFixed(1) + '%'; }")
        )
      ),
      language = list(
        search = "Szukaj:",
        lengthMenu = "Pokaż _MENU_ wierszy",
        info = "Wiersze _START_–_END_ z _TOTAL_",
        paginate = list(previous = "Poprzednia", `next` = "Następna"),
        zeroRecords = "Brak spotów do wyświetlenia"
      )
    )
  ) |>
    DT::formatStyle(
      "TOPSIS (%)",
      background = DT::styleColorBar(c(0, 100), "rgba(42, 157, 143, 0.38)"),
      backgroundSize = "96% 64%",
      backgroundRepeat = "no-repeat",
      backgroundPosition = "center",
      fontWeight = "700",
      color = "#0f4c5c"
    ) |>
    DT::formatStyle(
      "Wiatr vs brzeg",
      color = DT::styleEqual(
        c("Od lądu (offshore)", "Boczny (cross-shore)", "Od morza (onshore)"),
        c("#15803d", "#b45309", "#b91c1c")
      ),
      fontWeight = "600"
    ) |>
    DT::formatStyle(
      "Status",
      color = DT::styleEqual("Dopuszczony", "#15803d", default = "#b91c1c"),
      fontWeight = "600"
    )
}

#' Pomocniczy pierścień radialny SVG dla wyniku TOPSIS (0-100%)
render_radial_gauge_svg <- function(score, is_safe, hex) {
  r <- 28
  circ <- 2 * pi * r
  pct <- if (isTRUE(is_safe) && !is.na(score)) max(0, min(100, as.numeric(score))) else 0
  offset <- circ - (pct / 100) * circ
  txt <- if (isTRUE(is_safe) && !is.na(score)) sprintf("%.0f%%", pct) else "N/D"
  htmltools::HTML(sprintf(
    "<svg viewBox='0 0 72 72' style='width:64px;height:64px;flex-shrink:0;'>
      <circle cx='36' cy='36' r='28' fill='none' stroke='var(--border-color)' stroke-width='6'/>
      <circle cx='36' cy='36' r='28' fill='none' stroke='%s' stroke-width='6'
        stroke-linecap='round' stroke-dasharray='%.2f' stroke-dashoffset='%.2f'
        transform='rotate(-90 36 36)'/>
      <text x='36' y='40' text-anchor='middle' font-family='JetBrains Mono, Consolas, monospace'
        font-size='13.5' font-weight='700' fill='var(--text-main)'>%s</text>
    </svg>",
    hex, circ, offset, txt
  ))
}

#' Animowany przekrój fali i wiatru SVG dopasowany do wysokości, okresu i kierunku wiatru
render_live_wave_svg <- function(wave_height, wave_period, wave_energy, wind_relation) {
  amp <- min(26, max(6, as.numeric(wave_height) * 9.5))
  speed <- sprintf("%.1fs", max(1.8, min(6.5, max(3, as.numeric(wave_period)) * 0.35)))
  y_base <- 56
  d_path <- sprintf(
    "M 0 %d Q 40 %.1f 80 %d T 160 %d T 240 %d T 320 %d T 400 %d T 480 %d L 480 95 L 0 95 Z",
    y_base, y_base - amp, y_base, y_base, y_base, y_base, y_base, y_base
  )

  wind_svg <- if (grepl("offshore", wind_relation, ignore.case = TRUE)) {
    "<g stroke='#16A34A' stroke-width='2' stroke-linecap='round'><line x1='215' y1='18' x2='145' y2='18'/><polyline points='153,13 145,18 153,23' fill='none'/><text x='180' y='11' text-anchor='middle' font-size='8.5' font-weight='700' fill='#16A34A' stroke='none'>OFFSHORE &rarr; wyg&#322;adza fal&#281;</text></g>"
  } else if (grepl("cross", wind_relation, ignore.case = TRUE)) {
    "<g stroke='#D97706' stroke-width='2' stroke-linecap='round'><line x1='145' y1='18' x2='215' y2='18' stroke-dasharray='4 3'/><text x='180' y='11' text-anchor='middle' font-size='8.5' font-weight='700' fill='#D97706' stroke='none'>CROSS-SHORE (boczny)</text></g>"
  } else {
    "<g stroke='#E76F51' stroke-width='2' stroke-linecap='round'><line x1='145' y1='18' x2='215' y2='18'/><polyline points='207,13 215,18 207,23' fill='none'/><text x='180' y='11' text-anchor='middle' font-size='8.5' font-weight='700' fill='#E76F51' stroke='none'>ONSHORE &larr; piana / chop</text></g>"
  }

  htmltools::HTML(sprintf(
    "<svg viewBox='0 0 280 90' style='width:100%%;height:94px;border-radius:12px;overflow:hidden;border:1px solid var(--border-color);background:linear-gradient(180deg, rgba(42,157,143,0.08) 0%%, rgba(15,76,92,0.2) 100%%);--wave-speed:%s;'>
      %s
      <g class='live-wave-anim' opacity='0.45'><path d='%s' fill='#2A9D8F' transform='translate(24, 5)'/></g>
      <g class='live-wave-anim'><path d='%s' fill='#0F4C5C'/></g>
      <text x='10' y='82' font-size='9' font-family='JetBrains Mono, Consolas, monospace' font-weight='700' fill='#FFFFFF' opacity='0.92'>H = %.2f m &bull; T = %.1f s &bull; E = %.1f</text>
    </svg>",
    speed, wind_svg, d_path, d_path,
    as.numeric(wave_height), as.numeric(wave_period), as.numeric(wave_energy)
  ))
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
        <line x1='55' y1='16' x2='55' y2='48' stroke='#0F4C5C' stroke-width='2.5' stroke-linecap='round'/>
        <polygon points='55,51 50.5,43 59.5,43' fill='#0F4C5C'/>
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
      fins = "<circle cx='40' cy='152' r='4' fill='#2A9D8F'/><rect x='38' y='142' width='4' height='20' rx='2' fill='#0F4C5C'/>"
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
      <path d='%s' fill='var(--bg-card)' stroke='var(--text-main)' stroke-width='2.2'/>
      <line x1='40' y1='10' x2='40' y2='168' stroke='#2A9D8F' stroke-width='1.3' stroke-dasharray='3 2' opacity='0.85'/>
      %s
    </svg>",
    spec$path, spec$fins
  ))
}

#' Sylwetka SVG pianki neoprenowej (shorty / długa / zimowa z kapturem)
render_wetsuit_svg <- function(wetsuit_txt) {
  wt <- tolower(as.character(wetsuit_txt))
  has_hood <- grepl("kaptur|6/5", wt)
  is_shorty <- grepl("2 mm|shorty|uv", wt)
  legs <- if (is_shorty) "52 80 L 42 80 L 40 68 L 38 80 L 28 80" else "54 102 L 43 102 L 40 70 L 37 102 L 26 102"
  hood_svg <- if (has_hood) "<circle cx='40' cy='15' r='10' fill='#0F4C5C' stroke='#2A9D8F' stroke-width='2'/>" else ""

  htmltools::HTML(sprintf(
    "<svg viewBox='0 0 80 110' style='width:62px;height:94px;flex-shrink:0;'>
      %s
      <path d='M 28 24 L 52 24 L 64 38 L 57 46 L 50 38 L 50 64 L %s L 30 64 L 30 38 L 23 46 L 16 38 Z'
        fill='#0F4C5C' stroke='#2A9D8F' stroke-width='1.8' stroke-linejoin='round'/>
      <line x1='40' y1='26' x2='40' y2='54' stroke='#5EEAD4' stroke-width='1.5' stroke-dasharray='2 2'/>
    </svg>",
    hood_svg, legs
  ))
}

#' Buduje nowoczesną wizytówkę spotu (Spot Hero Card) z przekrojem fali, kompasem i sprzętem SVG (HU-10)
build_spot_card_ui <- function(spot_row, gear) {
  is_safe <- isTRUE(spot_row$is_safe)

  score_hex <- if (!is_safe) {
    "#94A3B8"
  } else if (spot_row$topsis_score >= 75) {
    "#16A34A"
  } else if (spot_row$topsis_score >= 55) {
    "#D97706"
  } else {
    "#E76F51"
  }

  score_pill_cls <- if (!is_safe) {
    "sg-pill-muted"
  } else if (spot_row$topsis_score >= 75) {
    "sg-pill-ok"
  } else if (spot_row$topsis_score >= 55) {
    "sg-pill-mid"
  } else {
    "sg-pill-bad"
  }

  score_label <- if (!is_safe) {
    "Spot odrzucony"
  } else if (spot_row$topsis_score >= 75) {
    sprintf("Świetne warunki • #%d", spot_row$rank)
  } else if (spot_row$topsis_score >= 55) {
    sprintf("Dobre warunki • #%d", spot_row$rank)
  } else {
    sprintf("Słabsze warunki • #%d", spot_row$rank)
  }

  wind_pill_cls <- if (grepl("offshore", spot_row$wind_relation, ignore.case = TRUE)) {
    "sg-pill-ok"
  } else if (grepl("cross", spot_row$wind_relation, ignore.case = TRUE)) {
    "sg-pill-mid"
  } else {
    "sg-pill-bad"
  }

  est_badge <- if (isTRUE(spot_row$is_estimated)) {
    span(class = "sg-status-pill sg-pill-mid", "Estymacja D8–14")
  } else {
    NULL
  }

  danger_box <- if (!is_safe) {
    div(
      class = "sg-danger-box",
      div(class = "sg-danger-icon", shiny::icon("triangle-exclamation")),
      div(
        div(class = "sg-danger-title", "Spot niebezpieczny dla Twojego profilu (Spot odrzucony)"),
        div(class = "sg-danger-text", spot_row$reject_reason),
        div(class = "sg-danger-text", "Wybierz inny spot z rankingu, zmień dzień/region lub poziom zaawansowania.")
      )
    )
  } else {
    NULL
  }

  vol_pct <- max(0, min(100, round(((gear$volume_l - 24) / (100 - 24)) * 100)))
  acc_low <- tolower(as.character(gear$accessories))
  has_boots <- grepl("buty", acc_low) && !grepl("opcjonalnie", acc_low)
  has_gloves <- grepl("rękawice", acc_low)
  has_hood <- grepl("kaptur", acc_low) || grepl("kaptur", tolower(gear$wetsuit))

  wax_low <- tolower(as.character(gear$wax))
  wax_color <- if (grepl("tropical", wax_low)) {
    "#F59E0B"
  } else if (grepl("warm", wax_low)) {
    "#2A9D8F"
  } else if (grepl("cool", wax_low)) {
    "#38BDF8"
  } else {
    "#6366F1"
  }

  div(
    class = "sg-hero-wrap",
    # 1. Górny pasek: nazwa, region, bezpieczeństwo + Radial Gauge TOPSIS
    div(
      class = "sg-hero-top",
      div(
        div(
          class = "sg-hero-meta",
          span(class = "sg-hero-region", sprintf("%s • %s", spot_row$country, spot_row$region)),
          span(
            class = paste("sg-status-pill", if (is_safe) "sg-pill-ok" else "sg-pill-bad"),
            if (is_safe) "✓ Bezpieczny dla poziomu" else "✕ Odrzucony przez filtr"
          ),
          est_badge
        ),
        tags$h2(class = "sg-hero-title", spot_row$name)
      ),
      div(
        class = "sg-hero-gauge-wrap",
        div(
          class = "sg-gauge-label",
          div(class = "sg-gauge-kicker", "Ranking TOPSIS"),
          span(class = paste("sg-status-pill", score_pill_cls), score_label)
        ),
        render_radial_gauge_svg(spot_row$topsis_score, is_safe, score_hex)
      )
    ),
    danger_box,
    # 2. Żywa wizualizacja fali + kompas + 4 kafelki KPI
    div(
      class = "sg-hero-mid",
      div(
        class = "sg-visual-panel",
        div(
          class = "sg-visual-wave-col",
          div(class = "sg-visual-kicker", "Podgląd fali i wiatru na żywo"),
          render_live_wave_svg(spot_row$wave_height, spot_row$wave_period, spot_row$wave_energy, spot_row$wind_relation)
        ),
        div(
          class = "sg-visual-compass-col",
          render_compass_svg(spot_row$beach_azimuth, spot_row$wave_dir, spot_row$wind_dir, spot_row$wind_relation),
          span(class = "sg-compass-sub", sprintf("Plaża: %d° (%s)", round(spot_row$beach_azimuth), deg_to_compass(spot_row$beach_azimuth)))
        )
      ),
      div(
        class = "sg-kpi-grid",
        div(
          class = "sg-kpi",
          div(class = "sg-kpi-label", "Fala & Energia"),
          div(
            class = "sg-kpi-value",
            sprintf("%.2f m", spot_row$wave_height),
            " ",
            span(class = "sg-kpi-unit", sprintf("%.1f s", spot_row$wave_period))
          ),
          div(class = "sg-kpi-sub", sprintf("E = %.1f (%s)", spot_row$wave_energy, spot_row$wave_energy_cat))
        ),
        div(
          class = "sg-kpi",
          div(class = "sg-kpi-label", "Wiatr"),
          div(
            class = "sg-kpi-value",
            sprintf("%.0f km/h", spot_row$wind_speed),
            " ",
            span(class = "sg-kpi-unit", deg_to_compass(spot_row$wind_dir))
          ),
          span(class = paste("sg-status-pill", wind_pill_cls), spot_row$wind_relation)
        ),
        div(
          class = "sg-kpi",
          div(class = "sg-kpi-label", "Komfort term."),
          div(class = "sg-kpi-value", sprintf("%.1f°C", spot_row$water_temp)),
          div(class = "sg-kpi-sub", sprintf("Pow: %.1f° • Ef: %.1f°C", spot_row$air_temp, spot_row$effective_temp))
        ),
        div(
          class = "sg-kpi",
          div(class = "sg-kpi-label", "Dno & Pływ"),
          div(class = "sg-kpi-value", style = "font-size:0.92rem;font-family:var(--sg-font-display);", spot_row$bottom_type),
          div(class = "sg-kpi-sub", sprintf("%s • Tłok: %d/10", spot_row$optimal_tide, spot_row$crowd_level))
        )
      )
    ),
    # 3. Podkarty sprzętowe (Deska SVG + Pianka SVG)
    div(
      class = paste("sg-gear-grid", if (!is_safe) "sg-dimmed" else ""),
      div(
        class = "sg-gear-box",
        render_board_svg(gear$board_type),
        div(
          class = "sg-gear-info",
          div(
            class = "sg-gear-head",
            span(class = "sg-gear-kicker", "Deska i stateczniki"),
            span(class = "sg-gear-pill", sprintf("%.1f L", gear$volume_l))
          ),
          div(class = "sg-gear-main", gear$board_type),
          div(
            div(class = "sg-vol-scale", span("24 L"), span(sprintf("Litraż: %.1f L", gear$volume_l)), span("100 L")),
            div(class = "sg-vol-bar", div(class = "sg-vol-fill", style = sprintf("width:%d%%;", vol_pct)))
          ),
          div(class = "sg-gear-sub", tags$strong("Stateczniki: "), gear$fin_setup),
          div(class = "sg-gear-sub", gear$board_reason)
        )
      ),
      div(
        class = "sg-gear-box",
        render_wetsuit_svg(gear$wetsuit),
        div(
          class = "sg-gear-info",
          div(
            class = "sg-gear-head",
            span(class = "sg-gear-kicker", "Pianka, akcesoria i wosk"),
            span(class = "sg-gear-pill", gear$wetsuit)
          ),
          div(class = "sg-gear-main", gear$accessories),
          div(
            class = "sg-acc-row",
            span(class = paste("sg-acc-pill", if (has_boots) "active" else ""), "Buty neopr."),
            span(class = paste("sg-acc-pill", if (has_gloves) "active" else ""), "Rękawice"),
            span(class = paste("sg-acc-pill", if (has_hood) "active" else ""), "Kaptur")
          ),
          div(
            class = "sg-wax-chip",
            span(class = "sg-wax-dot", style = sprintf("background:%s;", wax_color)),
            span("Wosk: ", tags$strong(gear$wax))
          )
        )
      )
    ),
    # 4. Opis fali i pasek zagrożeń
    div(
      class = "sg-hazard-bar",
      shiny::icon("triangle-exclamation", style = "color:#E76F51;margin-top:2px;"),
      div(
        tags$strong("Charakterystyka i zagrożenia: "),
        spot_row$wave_description, " ",
        tags$strong("Uwaga: "), spot_row$hazards
      )
    )
  )
}

#' Buduje interaktywny 3-panelowy wykres prognozy 14-dniowej na tle normy 5-letniej (HU-11, UI.4)
build_forecast_14d_plot <- function(forecast_df, seasonal_df, spot_row, active_day = NULL) {
  ui_font <- "Plus Jakarta Sans, Segoe UI, system-ui, sans-serif"

  fc <- forecast_df |>
    dplyr::filter(.data$spot_id == spot_row$spot_id) |>
    dplyr::arrange(.data$day_index)

  if (nrow(fc) == 0) {
    return(
      plotly::plotly_empty(type = "scatter", mode = "markers") |>
        plotly::layout(
          title = list(text = "Brak danych prognozy dla wybranego spotu", font = list(family = ui_font, color = "#0f4c5c")),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        )
    )
  }

  ref_month <- lubridate::month(fc$date[1])
  hist_row <- seasonal_df |>
    dplyr::filter(.data$spot_id == spot_row$spot_id, .data$month == ref_month)

  hist_wh <- if (nrow(hist_row) > 0) hist_row$wave_height[1] else NA_real_
  hist_wp <- if (nrow(hist_row) > 0) hist_row$wave_period[1] else NA_real_
  hist_ws <- if (nrow(hist_row) > 0) hist_row$wind_speed[1] else NA_real_

  fc_1_7 <- dplyr::filter(fc, .data$day_index <= 7L)
  # Seria 8-14 zaczyna się od dnia 7, aby nie było wizualnej przerwy między seriami
  fc_7_14 <- dplyr::filter(fc, .data$day_index >= 7L)

  axis_grid <- "rgba(15, 76, 92, 0.08)"
  axis_zero <- "rgba(15, 76, 92, 0.14)"

  # 1. Panel górny: Wysokość fali (m)
  p_wave <- plotly::plot_ly() |>
    plotly::add_trace(
      data = fc_1_7,
      x = ~date, y = ~wave_height,
      type = "scatter", mode = "lines+markers",
      name = "Prognoza morska (dni 1–7)",
      line = list(color = "#0f4c5c", width = 3),
      marker = list(color = "#0f4c5c", size = 7, line = list(color = "#ffffff", width = 1.5)),
      hovertemplate = "Fala (dni 1–7): <b>%{y:.2f} m</b><extra></extra>"
    ) |>
    plotly::add_trace(
      data = fc_7_14,
      x = ~date, y = ~wave_height,
      type = "scatter", mode = "lines+markers",
      name = "Estymacja hybrydowa (dni 8–14)",
      line = list(color = "#2a9d8f", width = 2.6, dash = "dash"),
      marker = list(color = "#ffffff", size = 6.5, line = list(color = "#2a9d8f", width = 2)),
      hovertemplate = "Fala (estymacja 8–14): <b>%{y:.2f} m</b><extra></extra>"
    )

  if (!is.na(hist_wh)) {
    p_wave <- p_wave |>
      plotly::add_trace(
        x = range(fc$date), y = c(hist_wh, hist_wh),
        type = "scatter", mode = "lines",
        name = sprintf("Mediana sezonowa 5-letnia (%.2f m)", hist_wh),
        line = list(color = "#E76F51", width = 2, dash = "dot"),
        hovertemplate = sprintf("Mediana sezonowa fali: <b>%.2f m</b><extra></extra>", hist_wh)
      )
  }
  p_wave <- p_wave |>
    plotly::layout(
      yaxis = list(
        title = list(text = "Fala (m)", font = list(size = 11.5, color = "#0f4c5c")),
        rangemode = "tozero",
        gridcolor = axis_grid,
        zerolinecolor = axis_zero,
        tickfont = list(size = 10.5, color = "#475569")
      )
    )

  # 2. Panel środkowy: Okres rozkołysu (s)
  p_period <- plotly::plot_ly() |>
    plotly::add_trace(
      data = fc_1_7,
      x = ~date, y = ~wave_period,
      type = "scatter", mode = "lines+markers",
      name = "Okres 1–7 dni",
      line = list(color = "#1f6e7a", width = 2.5),
      marker = list(color = "#1f6e7a", size = 6, line = list(color = "#ffffff", width = 1.2)),
      showlegend = FALSE,
      hovertemplate = "Okres rozkołysu (1–7): <b>%{y:.1f} s</b><extra></extra>"
    ) |>
    plotly::add_trace(
      data = fc_7_14,
      x = ~date, y = ~wave_period,
      type = "scatter", mode = "lines+markers",
      name = "Okres 8–14 dni (estymacja)",
      line = list(color = "#2a9d8f", width = 2.2, dash = "dash"),
      marker = list(color = "#ffffff", size = 5.5, line = list(color = "#2a9d8f", width = 1.8)),
      showlegend = FALSE,
      hovertemplate = "Okres rozkołysu (estymacja): <b>%{y:.1f} s</b><extra></extra>"
    )

  if (!is.na(hist_wp)) {
    p_period <- p_period |>
      plotly::add_trace(
        x = range(fc$date), y = c(hist_wp, hist_wp),
        type = "scatter", mode = "lines",
        name = "Mediana sezonowa okresu",
        line = list(color = "#E76F51", width = 1.8, dash = "dot"),
        showlegend = FALSE,
        hovertemplate = sprintf("Mediana sezonowa okresu: <b>%.1f s</b><extra></extra>", hist_wp)
      )
  }
  p_period <- p_period |>
    plotly::layout(
      yaxis = list(
        title = list(text = "Okres (s)", font = list(size = 11.5, color = "#0f4c5c")),
        gridcolor = axis_grid,
        zerolinecolor = axis_zero,
        tickfont = list(size = 10.5, color = "#475569")
      )
    )

  # 3. Panel dolny: Siła wiatru (km/h)
  p_wind <- plotly::plot_ly() |>
    plotly::add_trace(
      data = fc,
      x = ~date, y = ~wind_speed,
      type = "bar",
      name = "Wiatr 1–14 dni (km/h)",
      marker = list(
        color = "rgba(217, 119, 6, 0.52)",
        line = list(color = "#d97706", width = 1.2)
      ),
      customdata = deg_to_compass(fc$wind_dir),
      hovertemplate = "Siła wiatru: <b>%{y:.1f} km/h</b> (z %{customdata})<extra></extra>"
    )

  if (!is.na(hist_ws)) {
    p_wind <- p_wind |>
      plotly::add_trace(
        x = range(fc$date), y = c(hist_ws, hist_ws),
        type = "scatter", mode = "lines",
        name = "Mediana sezonowa wiatru",
        line = list(color = "#E76F51", width = 1.8, dash = "dot"),
        showlegend = FALSE,
        hovertemplate = sprintf("Mediana sezonowa wiatru: <b>%.1f km/h</b><extra></extra>", hist_ws)
      )
  }
  p_wind <- p_wind |>
    plotly::layout(
      yaxis = list(
        title = list(text = "Wiatr (km/h)", font = list(size = 11.5, color = "#0f4c5c")),
        rangemode = "tozero",
        gridcolor = axis_grid,
        zerolinecolor = axis_zero,
        tickfont = list(size = 10.5, color = "#475569")
      )
    )

  # Granica między dniem 7 a dniem 8 (zacieniowana strefa estymacji hybrydowej)
  shapes_list <- list()
  annotations_list <- list()

  if (nrow(fc) >= 8L) {
    split_x <- as.character(fc$date[7])
    end_x <- as.character(max(fc$date))

    shapes_list[[1]] <- list(
      type = "rect",
      xref = "x", yref = "paper",
      x0 = split_x, x1 = end_x,
      y0 = 0, y1 = 1,
      fillcolor = "rgba(233, 196, 106, 0.16)",
      line = list(width = 0),
      layer = "below"
    )
    shapes_list[[2]] <- list(
      type = "line",
      xref = "x", yref = "paper",
      x0 = split_x, x1 = split_x,
      y0 = 0, y1 = 1,
      line = list(color = "rgba(15, 76, 92, 0.42)", width = 1.6, dash = "dash")
    )
    annotations_list[[1]] <- list(
      x = as.character(fc$date[4]), y = 1.045,
      xref = "x", yref = "paper",
      text = "<b>Dni 1–7:</b> Prognoza morska",
      showarrow = FALSE,
      bgcolor = "rgba(15, 76, 92, 0.07)",
      borderpad = 3,
      font = list(family = ui_font, size = 11, color = "#0f4c5c")
    )
    annotations_list[[2]] <- list(
      x = as.character(fc$date[11]), y = 1.045,
      xref = "x", yref = "paper",
      text = "<b>Dni 8–14:</b> Estymacja hybrydowa",
      showarrow = FALSE,
      bgcolor = "rgba(42, 157, 143, 0.13)",
      borderpad = 3,
      font = list(family = ui_font, size = 11, color = "#0f4c5c")
    )
  }

  # Podświetlenie wybranego dnia z suwaka (jeśli aktywny tryb prognozy)
  if (!is.null(active_day) && active_day %in% fc$day_index) {
    sel_date <- as.character(fc$date[fc$day_index == active_day][1])
    shapes_list[[length(shapes_list) + 1L]] <- list(
      type = "line",
      xref = "x", yref = "paper",
      x0 = sel_date, x1 = sel_date,
      y0 = 0, y1 = 1,
      line = list(color = "rgba(217, 119, 6, 0.55)", width = 2)
    )
  }

  fig <- plotly::subplot(
    p_wave, p_period, p_wind,
    nrows = 3, shareX = TRUE, titleY = TRUE,
    heights = c(0.42, 0.28, 0.30), margin = 0.045
  ) |>
    plotly::layout(
      font = list(family = ui_font, size = 12, color = "#1e293b"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      title = list(
        text = sprintf("<b>%s</b> <span style='font-size:12px;color:#64748b;font-weight:500;'>(%s)</span>", spot_row$name, spot_row$country),
        font = list(family = ui_font, size = 14, color = "#0f4c5c"),
        x = 0.01
      ),
      xaxis = list(
        title = "",
        tickformat = "%d.%m",
        hoverformat = "%d.%m.%Y",
        gridcolor = axis_grid,
        tickfont = list(size = 10.5, color = "#475569")
      ),
      hovermode = "x unified",
      hoverlabel = list(
        bgcolor = "#ffffff",
        bordercolor = "#cfe3e8",
        font = list(family = ui_font, size = 11.5, color = "#1e293b")
      ),
      legend = list(
        orientation = "h",
        x = 0.5,
        xanchor = "center",
        y = -0.11,
        yanchor = "top",
        bgcolor = "rgba(255,255,255,0)",
        font = list(family = ui_font, size = 11, color = "#334155")
      ),
      annotations = annotations_list,
      margin = list(t = 58, b = 68, l = 58, r = 20)
    ) |>
    plotly::config(displaylogo = FALSE)

  # plotly::subplot() nadpisuje layout$shapes pustą listą — jawne przypisanie zachowuje tło dni 8-14 i linie podziału
  fig$x$layout$shapes <- shapes_list
  fig
}

#' Buduje wieloosiowy wykres radarowy porównujący do 3 najlepszych bezpiecznych spotów (HU-12, UI.4)
build_top3_radar_plot <- function(ranked_df) {
  ui_font <- "Plus Jakarta Sans, Segoe UI, system-ui, sans-serif"
  safe_df <- ranked_df[isTRUE(ranked_df$is_safe) | (!is.na(ranked_df$is_safe) & ranked_df$is_safe), , drop = FALSE]

  if (nrow(safe_df) == 0) {
    return(
      plotly::plot_ly(type = "scatter", mode = "markers") |>
        plotly::layout(
          font = list(family = ui_font, color = "#1e293b"),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          xaxis = list(visible = FALSE, range = c(0, 1)),
          yaxis = list(visible = FALSE, range = c(0, 1)),
          annotations = list(
            list(
              x = 0.5, y = 0.5, xref = "paper", yref = "paper",
              text = paste0(
                "<b>Brak bezpiecznych spotów dla wybranych ustawień</b><br>",
                "<span style='font-size:12px;color:#64748b;'>Zmień dzień prognozy, region lub poziom zaawansowania.</span>"
              ),
              showarrow = FALSE,
              font = list(family = ui_font, size = 13, color = "#0f4c5c")
            )
          )
        ) |>
        plotly::config(displaylogo = FALSE)
    )
  }

  top_df <- utils::head(safe_df, 3)
  # Dwuwierszowe etykiety boczne zapobiegają ucinaniu polskich nazw na ekranach laptopów (1366x768)
  axes <- c("Jakość fali", "Wiatr<br>od lądu", "Mały tłok", "Komfort<br>termiczny")
  hover_axes <- c("Jakość fali", "Wiatr od lądu", "Mały tłok", "Komfort termiczny")
  theta_closed <- c(axes, axes[1])
  hover_axes_closed <- c(hover_axes, hover_axes[1])

  line_colors <- c("#0F4C5C", "#2A9D8F", "#E76F51")
  fill_colors <- c(
    "rgba(15, 76, 92, 0.20)",
    "rgba(42, 157, 143, 0.18)",
    "rgba(231, 111, 81, 0.16)"
  )

  p <- plotly::plot_ly()

  for (i in seq_len(nrow(top_df))) {
    row <- top_df[i, ]
    vals <- round(100 * c(row$score_wave, row$score_wind, row$score_crowd, row$score_temp), 1)
    r_closed <- c(vals, vals[1])
    trace_label <- sprintf("#%d %s (%.1f%%)", row$rank, row$name, row$topsis_score)

    p <- p |>
      plotly::add_trace(
        type = "scatterpolar",
        mode = "lines+markers",
        r = r_closed,
        theta = theta_closed,
        customdata = hover_axes_closed,
        name = trace_label,
        fill = "toself",
        fillcolor = fill_colors[i],
        line = list(color = line_colors[i], width = 2.7),
        marker = list(
          color = line_colors[i],
          size = 7,
          line = list(color = "#ffffff", width = 1.4)
        ),
        hovertemplate = paste0("<b>", trace_label, "</b><br>%{customdata}: <b>%{r:.1f}%</b><extra></extra>")
      )
  }

  p |>
    plotly::layout(
      font = list(family = ui_font, size = 12, color = "#1e293b"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      title = list(
        text = sprintf("<b>Porównanie Top %d bezpiecznych spotów</b> <span style='font-size:11.5px;color:#64748b;font-weight:500;'>(0–100%%)</span>", nrow(top_df)),
        font = list(family = ui_font, size = 13.5, color = "#0f4c5c"),
        x = 0.02
      ),
      polar = list(
        bgcolor = "rgba(247, 250, 251, 0.75)",
        domain = list(x = c(0.08, 0.92), y = c(0.14, 0.92)),
        radialaxis = list(
          visible = TRUE,
          range = c(0, 100),
          tickvals = c(25, 50, 75, 100),
          ticksuffix = "%",
          tickfont = list(family = ui_font, size = 10, color = "#64748b"),
          gridcolor = "rgba(15, 76, 92, 0.13)",
          linecolor = "rgba(15, 76, 92, 0.16)"
        ),
        angularaxis = list(
          tickfont = list(family = ui_font, size = 11.5, color = "#0f4c5c"),
          gridcolor = "rgba(15, 76, 92, 0.13)",
          linecolor = "rgba(15, 76, 92, 0.18)"
        )
      ),
      hoverlabel = list(
        bgcolor = "#ffffff",
        bordercolor = "#cfe3e8",
        font = list(family = ui_font, size = 11.5, color = "#1e293b")
      ),
      legend = list(
        orientation = "h",
        x = 0.5,
        xanchor = "center",
        y = -0.02,
        yanchor = "top",
        bgcolor = "rgba(255,255,255,0)",
        font = list(family = ui_font, size = 11, color = "#334155")
      ),
      margin = list(t = 54, b = 78, l = 58, r = 58)
    ) |>
    plotly::config(displaylogo = FALSE)
}


