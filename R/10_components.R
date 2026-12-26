# Wspólne ikony liniowe, pola formularza i panele nawigacji.
sg_icon <- function(key) {
  paths <- list(
    compass = "M22 12a10 10 0 1 1-20 0 10 10 0 0 1 20 0ZM16 8l-2.5 5.5L8 16l2.5-5.5Z",
    graph = "M3 3v17h18M6 14l5-6 4 4 6-7",
    book = "M12 6Q7 3 2 5v14q5-2 10 1 5-3 10-1V5q-5-2-10 1Zm0 0v14",
    moon = "M21 13A9 9 0 0 1 11 3a9 9 0 1 0 10 10Z",
    sun = "M17 12a5 5 0 1 1-10 0 5 5 0 0 1 10 0ZM12 2v2m0 16v2M2 12h2m16 0h2M5 5l1 1m12 12 1 1M5 19l1-1M18 6l1-1",
    refresh = "M20 5v5h-5m5 0A8 8 0 1 0 19 16",
    clock = "M22 12a10 10 0 1 1-20 0 10 10 0 0 1 20 0ZM12 6v6l4 2",
    calendar = "M5 5h14q2 0 2 2v12q0 2-2 2H5q-2 0-2-2V7q0-2 2-2ZM3 10h18M8 3v4m8-4v4",
    left = "M15 6l-6 6 6 6", right = "M9 6l6 6-6 6", down = "M6 9l6 6 6-6",
    pin = "M20 10c0 6-8 12-8 12S4 16 4 10a8 8 0 1 1 16 0Zm-5 0a3 3 0 1 0-6 0 3 3 0 1 0 6 0Z",
    filters = "M3 7h3m5 0h10M3 17h10m5 0h3M11 7a2.5 2.5 0 1 1-5 0 2.5 2.5 0 1 1 5 0Zm7 10a2.5 2.5 0 1 1-5 0 2.5 2.5 0 1 1 5 0Z",
    wave = "M2 6q2.5 2.5 5 0t5 0 5 0 5 0M2 12q2.5 2.5 5 0t5 0 5 0 5 0M2 18q2.5 2.5 5 0t5 0 5 0 5 0",
    wind = "M3 8h10a3 3 0 1 0-3-3M2 12h17a2.5 2.5 0 1 0-2.5-2.5M4 16h10a2.5 2.5 0 1 1-2.5 2.5",
    temp = "M13 13V5a3 3 0 0 0-6 0v8a5 5 0 1 0 6 0ZM10 10v7m7-12h3m-3 4h2m-2 4h3",
    timer = "M20 14a8 8 0 1 1-16 0 8 8 0 1 1 16 0ZM10 2h4m-2 4V2m6 6 2-2m-8 8 3-4",
    trophy = "M6 3h12v5c0 5-3 8-6 8s-6-3-6-8ZM6 5H2q0 7 5 7m11-7h4q0 7-5 7m-5 4v5m-4 0h8",
    diagonal = "M5 19 19 5M6 5h13v13", arrow = "M3 12h17M14 6l6 6-6 6",
    download = "M12 2v13m-5-5 5 5 5-5M4 15v4a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2v-4",
    search = "M17 10a7 7 0 1 1-14 0 7 7 0 1 1 14 0ZM15 15l6 6",
    map = "M9 3 2 6v15l7-3 6 3 7-3V3l-7 3Zm0 0v15m6 3V6",
    expand = "M4 9V4h5m6 0h5v5m0 6v5h-5m-6 0H4v-5",
    cross = "M5 5l14 14m0-14L5 19",
    info = "M22 12a10 10 0 1 1-20 0 10 10 0 1 1 20 0ZM12 11v5m0-9v.3",
    warn = "M10 4q2-3 4 0l8 14q1 3-2 3H4q-3 0-2-3ZM12 9v5m0 3v.2",
    board = "M2 21C1 11 14 1 22 2c1 9-10 21-19 20ZM4 20 20 4",
    list = "M4 6h1m4 0h12M4 12h1m4 0h12M4 18h1m4 0h12"
  )
  htmltools::HTML(sprintf(
    "<svg class='sg-icon i-%s' aria-hidden='true' width='20' height='20' viewBox='0 0 24 24' fill='none' stroke='currentColor' stroke-width='1.85' stroke-linecap='round' stroke-linejoin='round'><path d='%s'/></svg>",
    key, paths[[key]]
  ))
}

icon_button <- function(id, key, label, ...) {
  tags$button(id = id, type = "button", class = "icon-button", title = label,
              "aria-label" = label, sg_icon(key), ...)
}

picker <- function(id, label, choices, selected = NULL, glyph = NULL) {
  div(class = paste("picker", if (!is.null(glyph)) "has-glyph"),
      if (!is.null(glyph)) sg_icon(glyph),
      selectInput(id, label, choices, selected = selected, width = "100%", selectize = FALSE),
      sg_icon("down"))
}

profile_panel <- function() {
  control <- function(id, label, value, note, kg = FALSE) {
    div(class = "profile-range",
        tags$label("for" = id, label, tags$output("for" = id, if (kg) paste(value, "kg") else value)),
        tags$input(id = id, type = "range", min = if (kg) 40 else 1, max = if (kg) 120 else 10,
                   step = 1, value = value, "aria-describedby" = paste0(id, "_desc")),
        tags$small(id = paste0(id, "_desc"), note))
  }
  tags$dialog(id = "profile", class = "drawer", "aria-labelledby" = "profile_title",
    div(class = "drawer-top", tags$h2(id = "profile_title", "Profil i preferencje"),
        icon_button("close_profile", "cross", "Zamknij profil", "data-close" = "")),
    div(class = "drawer-body",
      tags$label("for" = "surfer_level", "Poziom zaawansowania"),
      picker("surfer_level", "Poziom zaawansowania",
             c("Początkujący", "Średniozaawansowany", "Zaawansowany"), "Średniozaawansowany"),
      tags$small("Poziom wpływa na dobór deski i wyklucza zbyt trudne spoty."),
      control("surfer_weight", "Masa ciała", 75, "Na tej podstawie dobieramy wyporność deski.", TRUE),
      tags$label("for" = "cold_sensitivity", "Wrażliwość na zimno"),
      picker("cold_sensitivity", "Wrażliwość na zimno", c("Niska", "Standardowa", "Wysoka"), "Standardowa"),
      tags$small("Uwzględniamy ją przy wyborze pianki i akcesoriów."),
      tags$hr(), tags$h3("Co jest dla Ciebie ważne?"),
      tags$p("Od 1 do 10. Wyższa waga oznacza większy wpływ na kolejność spotów."),
      control("w_wave", "Energia fali", 8, "Wysokość i okres fali dopasowane do Twojego poziomu."),
      control("w_wind", "Wiatr od lądu", 8, "Premiuje wiatr, który wygładza powierzchnię fali."),
      control("w_crowd", "Mały tłok", 5, "Więcej punktów dla mniej obleganych miejsc."),
      control("w_temp", "Komfort termiczny", 6, "Wyższa temperatura wody i powietrza odczuwalna na spocie.")
    ),
    div(class = "drawer-actions",
        tags$button(type = "button", id = "reset_profile", class = "link-button", "Przywróć domyślne"),
        tags$button(type = "button", class = "primary", "data-close" = "", "Pokaż wyniki", sg_icon("arrow"))))
}

toolbar <- function(month_choices) {
  div(class = "toolbar",
    div(class = "mode",
        radioButtons("data_mode", "Tryb danych", c("Prognoza" = "forecast", "Planer sezonowy" = "seasonal"),
                     selected = "forecast", inline = TRUE)),
    div(class = "period",
        icon_button("prev_period", "left", "Poprzedni okres"),
        conditionalPanel("input.data_mode === 'forecast'",
          picker("forecast_day", "Dzień prognozy", stats::setNames(1:14, paste("Dzień", 1:14)), "1", "calendar")),
        conditionalPanel("input.data_mode === 'seasonal'",
          picker("seasonal_month", "Miesiąc", month_choices, as.integer(format(Sys.Date(), "%m")), "calendar")),
        icon_button("next_period", "right", "Następny okres")),
    div(class = "region", picker("region_filter", "Region",
        c("Wszystkie regiony" = "Wszystkie", "Polska · Bałtyk" = "Polska", "Europa · Atlantyk" = "Europa"),
        "Wszystkie", "pin")),
    tags$button(class = "primary", type = "button", id = "edit_profile", "data-open" = "profile",
                sg_icon("filters"), "Mój profil"))
}
