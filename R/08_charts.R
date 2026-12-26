# Wspólne style wykresów Plotly. Kolory serii mają odpowiedniki na ciemnym tle.
chart_theme <- function(dark) {
  list(
    font = list(family = "Manrope, Segoe UI, sans-serif", size = 12,
                color = if (dark) "#eef8fc" else "#102f41"),
    panel = if (dark) "#142d3c" else "#ffffff",
    ink = if (dark) "#afc8d6" else "#4b6476",
    grid = if (dark) "#37505e" else "#deeaee",
    series = if (dark) c("#4cdac9", "#80baff", "#ffad75") else c("#007f79", "#2377ce", "#ca611e"),
    shade = if (dark) "rgba(151,187,209,0.07)" else "rgba(76,124,154,0.055)",
    highlight = if (dark) "rgba(76,218,201,0.17)" else "rgba(0,127,121,0.12)"
  )
}

chart_finish <- function(p, theme) {
  p |>
    plotly::layout(
      font = theme$font, separators = ", ",
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      hovermode = "closest", dragmode = FALSE,
      hoverlabel = list(bgcolor = theme$panel, bordercolor = theme$grid, font = theme$font, align = "left")
    ) |>
    plotly::config(responsive = TRUE, displayModeBar = FALSE, scrollZoom = FALSE)
}

chart_empty <- function(message, theme) {
  hidden_axis <- list(visible = FALSE, range = c(0, 1), fixedrange = TRUE)
  plotly::plot_ly(x = 0, y = 0, type = "scatter", mode = "markers", opacity = 0, hoverinfo = "skip") |>
    plotly::layout(
      margin = list(l = 0, r = 0, t = 0, b = 0),
      xaxis = hidden_axis, yaxis = hidden_axis,
      annotations = list(list(
        x = 0.5, y = 0.5, xref = "paper", yref = "paper",
        text = message, showarrow = FALSE, font = theme$font
      ))
    ) |>
    chart_finish(theme)
}

chart_number <- function(value, digits = 1L) {
  ifelse(is.finite(value), formatC(value, format = "f", digits = digits, decimal.mark = ","), "—")
}

#' Trzy panele ze wspólną osią czasu. W planerze zamiast prognozy pokazujemy
#' mediany za 12 miesięcy, bez potrzeby dostępu do serwera pogodowego.
build_forecast_14d_plot <- function(forecast_df, seasonal_df, spot_row, active_day = NULL,
                                    dark = FALSE, active_month = NULL) {
  theme <- chart_theme(dark)
  annual <- !is.null(active_month)
  history <- seasonal_df[seasonal_df$spot_id == spot_row$spot_id, , drop = FALSE]

  if (annual) {
    months <- c("Styczeń", "Luty", "Marzec", "Kwiecień", "Maj", "Czerwiec",
                "Lipiec", "Sierpień", "Wrzesień", "Październik", "Listopad", "Grudzień")
    values <- history[order(history$month), , drop = FALSE]
    x <- values$month
    labels <- months[x]
    ticks <- c("sty", "lut", "mar", "kwi", "maj", "cze", "lip", "sie", "wrz", "paź", "lis", "gru")
    selected <- as.integer(active_month)
    estimated <- rep(FALSE, length(x))
    caption <- "Mediany miesięczne z 5 lat"
  } else {
    values <- forecast_df[forecast_df$spot_id == spot_row$spot_id, , drop = FALSE]
    if (is.null(values) || !nrow(values)) {
      return(chart_empty("<b>Brak prognozy dla tego spotu</b><br>Odśwież dane lub wybierz planer.", theme))
    }
    values <- values[order(values$day_index), , drop = FALSE]
    x <- values$day_index
    dates <- values$date[1] + (1:14 - x[1])
    weekdays <- c("nd", "pn", "wt", "śr", "cz", "pt", "so")
    ticks <- paste0(weekdays[as.POSIXlt(dates)$wday + 1L], "<br>", format(dates, "%d"))
    labels <- format(values$date, "%d.%m.%Y")
    selected <- as.integer(active_day)
    estimated <- values$is_estimated | x > 7L
    # Przy zmianie miesiąca odniesienie też się zmienia, także na przełomie roku.
    reference <- history[match(as.integer(format(values$date, "%m")), history$month), , drop = FALSE]
    caption <- paste(format(range(values$date), "%d.%m.%Y"), collapse = " – ")
  }
  if (!length(x)) return(chart_empty("<b>Brak danych dla tego spotu</b>", theme))

  n <- length(ticks)
  selected_idx <- match(selected, x)
  has_selection <- length(selected_idx) == 1L && !is.na(selected_idx)
  if (has_selection) ticks[selected] <- paste0("<b>", ticks[selected], "</b>")

  # Wspólny opis przy dotknięciu dowolnej serii ułatwia porównanie dnia na telefonie.
  tip <- paste0(
    "<b>", labels, "</b><br>",
    if (annual) "Mediana z 5 lat" else ifelse(estimated, "Szacunek fal", "Prognoza morska"),
    "<br>Fala <b>", chart_number(values$wave_height, 2), " m</b>",
    " · <b>", chart_number(values$wave_period), " s</b>",
    "<br>Wiatr <b>", chart_number(values$wind_speed), " km/h</b> z ", deg_to_compass(values$wind_dir)
  )

  band <- function(start, end, color) {
    list(type = "rect", xref = "x", yref = "paper", x0 = start, x1 = end, y0 = 0, y1 = 1,
         layer = "below", line = list(width = 0), fillcolor = color)
  }
  shapes <- list()
  if (!annual) {
    shapes <- list(
      band(7.5, 14.5, theme$shade),
      list(type = "line", xref = "x", yref = "paper", x0 = 7.5, x1 = 7.5, y0 = 0, y1 = 1,
           layer = "below", line = list(width = 1, dash = "dash", color = theme$ink))
    )
  }
  if (has_selection) {
    shapes[[length(shapes) + 1L]] <- band(selected - 0.5, selected + 0.5, theme$highlight)
  }

  # Pozycje w dziedzinie wykresu pozostają spójne po zmianie szerokości ekranu.
  note <- function(text, x, y, anchor = "center", color = theme$ink, size = 11, shift = 0) {
    list(xref = "paper", yref = "paper", x = x, y = y, text = text, showarrow = FALSE,
         xanchor = anchor, yanchor = "bottom", yshift = shift, font = list(color = color, size = size))
  }
  annotations <- if (annual) {
    list(note(caption, 0.5, 1, shift = 26))
  } else {
    list(note("<b>Prognoza fal</b>", 0.25, 1, shift = 26),
         note("<b>Szacunek fal</b>", 0.75, 1, shift = 26))
  }

  p <- plotly::plot_ly(source = "conditions")
  metrics <- c("wave_height", "wave_period", "wind_speed")
  titles <- c("Wysokość fali", "Okres fali", "Wiatr")
  units <- c("m", "s", "km/h")
  domains <- list(c(0.73, 1), c(0.365, 0.60), c(0, 0.235))
  axes <- c("y", "y2", "y3")
  # API może zwrócić punkt szacowany także w pierwszym tygodniu.
  # Nowy odcinek zaczynamy przy zmianie źródła lub luce w kalendarzu.
  segment <- cumsum(c(TRUE, diff(estimated) != 0 | diff(x) != 1))
  pieces <- split(seq_along(x), segment)

  for (i in seq_along(metrics)) {
    metric <- metrics[i]
    unit <- units[i]
    color <- theme$series[i]
    axis <- axes[i]
    y <- values[[metric]]
    digits <- if (i == 1L) 2L else 1L
    top <- domains[[i]][2] + 0.005
    annotations[[length(annotations) + 1L]] <- note(
      paste0("<b>", titles[i], "</b> · ", unit), 0, top, "left", theme$font$color, 13
    )
    if (has_selection) {
      annotations[[length(annotations) + 1L]] <- note(
        paste0("<b>", chart_number(y[selected_idx], digits), " ", unit, "</b>"),
        1, top, "right", color, 14
      )
    }

    if (i == 3L) {
      # Wiatr pochodzi z prognozy pogody również w dniach 8–14.
      p <- plotly::add_trace(
        p, type = "bar", x = x, y = y, yaxis = axis, name = titles[i],
        width = 0.57, marker = list(color = color, opacity = 0.82), showlegend = FALSE,
        text = tip, textposition = "none", hovertemplate = "%{text}<extra></extra>"
      )
    } else {
      for (idx in pieces) {
        dashed <- estimated[idx[1]]
        prev <- idx[1] - 1L
        # Łączymy odcinki bez powtarzania znacznika poprzedniego dnia.
        join <- prev > 0L && x[idx[1]] == x[prev] + 1
        points <- c(if (join) prev, idx)
        p <- plotly::add_trace(
          p, type = "scatter", mode = "lines+markers", x = x[points], yaxis = axis,
          y = y[points], name = titles[i], showlegend = FALSE,
          line = list(color = color, width = if (dashed) 2.2 else 2.7, dash = if (dashed) "dash" else "solid"),
          marker = list(
            color = if (dashed) theme$panel else color, opacity = 1,
            size = c(if (join) 0, rep(if (dashed) 6 else 8, length(idx))),
            line = list(color = if (dashed) color else theme$panel, width = if (dashed) 2 else 1.5)
          ),
          text = tip[points], hovertemplate = "%{text}<extra></extra>"
        )
      }
    }
    if (!annual && any(is.finite(reference[[metric]]))) {
      ref <- reference[[metric]]
      p <- plotly::add_trace(
        p, type = "scatter", mode = "lines", x = x, y = ref, yaxis = axis,
        name = "Mediana z 5 lat", legendgroup = "history", showlegend = i == 1L,
        line = list(color = theme$ink, width = 1.8, dash = "dot", shape = "hvh"),
        text = paste0("<b>", labels, "</b><br>Mediana z 5 lat<br>", titles[i], " <b>",
                      chart_number(ref, digits), " ", unit, "</b>"),
        hovertemplate = "%{text}<extra></extra>"
      )
    }
  }

  y_axis <- function(domain, mode = "tozero") {
    list(domain = domain, title = "", fixedrange = TRUE, rangemode = mode,
         nticks = 4, tickfont = list(size = 10, color = theme$ink), gridcolor = theme$grid,
         zerolinecolor = theme$grid)
  }
  p |>
    plotly::layout(
      margin = list(t = 58, l = 34, r = 10, b = if (annual) 34 else 88),
      xaxis = list(
        title = if (annual) "" else list(text = caption, font = list(size = 11, color = theme$ink)),
        range = c(0.5, n + 0.5), anchor = "y3", fixedrange = TRUE, showgrid = FALSE,
        tickvals = seq_len(n), ticktext = ticks, tickangle = 0, tickfont = list(size = 10, color = theme$ink)
      ),
      yaxis = y_axis(domains[[1]]), yaxis2 = y_axis(domains[[2]], "normal"), yaxis3 = y_axis(domains[[3]]),
      showlegend = !annual,
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.16, yanchor = "top",
                    font = list(size = 11, color = theme$ink)),
      shapes = shapes, annotations = annotations
    ) |>
    chart_finish(theme)
}

#' Porównanie maksymalnie trzech spotów, które przeszły filtr.
build_top3_radar_plot <- function(ranked_df, dark = FALSE) {
  theme <- chart_theme(dark)
  top <- utils::head(ranked_df[ranked_df$is_safe %in% TRUE, , drop = FALSE], 3)
  if (!nrow(top)) {
    return(chart_empty("<b>Brak spotów do porównania</b><br>Żaden nie przeszedł filtra.<br>Wybierz inny termin lub region.", theme))
  }

  axes <- c("Dopasowanie fali", "Wiatr<br>od lądu", "Mały tłok", "Komfort<br>cieplny")
  closed <- c(1:4, 1)
  p <- plotly::plot_ly()
  for (i in seq_len(nrow(top))) {
    row <- top[i, ]
    values <- round(100 * c(row$score_wave, row$score_wind, row$score_crowd, row$score_temp), 1)
    short_name <- sub(" \\(.*$", "", row$name)
    if (nchar(short_name) > 24) short_name <- sub("^.* – ", "", short_name)
    label <- paste0(row$rank, ". ", short_name, " · ", chart_number(row$topsis_score), "%")
    color <- theme$series[i]
    p <- plotly::add_trace(
      p, type = "scatterpolar", mode = "lines+markers", name = label, showlegend = TRUE,
      theta = axes[closed], r = values[closed], fill = "toself",
      fillcolor = sprintf("rgba(%s,0.10)", paste(grDevices::col2rgb(color), collapse = ",")),
      line = list(color = color, width = 2.5),
      marker = list(color = color, size = 8, symbol = c("circle", "square", "diamond")[i],
                    line = list(color = theme$panel, width = 1.3)),
      text = paste0("<b>", short_name, "</b><br>", sub("<br>", " ", axes[closed]),
                    " ", chart_number(values[closed]), "%"),
      hovertemplate = "%{text}<extra></extra>"
    )
  }
  p |>
    plotly::layout(
      margin = list(t = 32, b = 106, l = 54, r = 54),
      polar = list(
        bgcolor = theme$panel,
        radialaxis = list(
          range = c(0, 100), angle = 45, tickvals = c(25, 50, 75, 100), ticktext = c("", "50%", "", "100%"),
          ticks = "", tickangle = 0, tickfont = list(size = 10, color = theme$ink),
          gridcolor = theme$grid, showline = FALSE
        ),
        angularaxis = list(
          rotation = 90, direction = "clockwise", ticks = "",
          tickfont = list(size = 11, color = theme$font$color),
          gridcolor = theme$grid, linecolor = theme$grid
        )
      ),
      showlegend = TRUE, legend = list(orientation = "v", x = 0.5, xanchor = "center",
                                      y = -0.09, yanchor = "top", font = list(size = 11))
    ) |>
    chart_finish(theme)
}
