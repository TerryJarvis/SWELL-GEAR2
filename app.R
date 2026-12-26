# SWELL-GEAR — planer surfingu
library(shiny)
library(bslib)
library(leaflet)
library(plotly)

for (module in sort(list.files("R", pattern = "\\.[rR]$", full.names = TRUE))) {
  source(module, local = TRUE, encoding = "UTF-8")
}

spots_data <- load_spots()
seasonal_stats_data <- load_seasonal_stats()
month_choices <- stats::setNames(1:12, c(
  "Styczeń", "Luty", "Marzec", "Kwiecień", "Maj", "Czerwiec",
  "Lipiec", "Sierpień", "Wrzesień", "Październik", "Listopad", "Grudzień"
))

# Nazwy dni pochodzą z dat prognozy, również przy pracy na starszej kopii.
forecast_choices <- function(data) {
  days <- unique(data[c("day_index", "date")])
  days <- days[order(days$day_index), ]
  today <- as.Date(Sys.time(), tz = "Europe/Warsaw")
  weekday <- c("Nd.", "Pon.", "Wt.", "Śr.", "Czw.", "Pt.", "Sob.")[as.POSIXlt(days$date)$wday + 1L]
  weekday[days$date == today] <- "Dziś"
  weekday[days$date == today + 1L] <- "Jutro"
  months <- c("sty", "lut", "mar", "kwi", "maj", "cze", "lip", "sie", "wrz", "paź", "lis", "gru")
  label <- paste0(weekday, ", ", as.integer(format(days$date, "%d")), " ",
                  months[as.integer(format(days$date, "%m"))])
  stats::setNames(days$day_index, label)
}

ui <- fluidPage(
  lang = "pl",
  title = "SWELL-GEAR · Prognoza surfingu",
  theme = bs_theme(version = 5, primary = "#007f79", fg = "#102f41", bg = "#ffffff"),
  tags$head(
    tags$link(rel = "icon", href = "mark.svg"),
    tags$link(rel = "preload", as = "font", href = "Manrope.ttf", type = "font/ttf", crossorigin = "anonymous"),
    tags$link(rel = "preload", as = "image", href = "swell.webp"),
    tags$link(rel = "stylesheet", href = "custom.css"),
    tags$link(rel = "stylesheet", href = "map.css"),
    tags$script(src = "ui_extras.js"), tags$script(src = "map.js")
  ),
  site_header(),
  tags$main(class = "frame",
    conditionalPanel("input.main_tabs !== 'tab_methodology'",
      toolbar(month_choices),
      uiOutput("notice", role = "status"),
      div(class = "loading", role = "status", "Pobieram warunki dla spotów…"),
      conditionalPanel("input.main_tabs === 'tab_map_ranking'", overview_page()),
      conditionalPanel("input.main_tabs === 'tab_analysis'", analysis_page())),
    conditionalPanel("input.main_tabs === 'tab_methodology'", guide_page()),
    tags$footer("SWELL-GEAR", span("Dane pogodowe · ",
      tags$a(href = "https://open-meteo.com/", target = "_blank", rel = "noopener", "Open-Meteo")))),
  profile_panel(), session_dialogs()
)

server <- function(input, output, session) {
  forecast <- reactiveVal(NULL)
  seasonal <- reactive(identical(input$data_mode, "seasonal"))
  refresh <- function(force) {
    previous <- forecast()
    result <- tryCatch(
      get_forecast_with_cache(spots_data, cache_path = "cache/forecast_latest.rds",
                              session_cache = previous, force_refresh = force),
      error = function(e) {
        if (is.null(previous)) previous <- tryCatch(load_forecast_cache(), error = function(e) NULL)
        if (is.null(previous)) return(NULL)
        previous$is_offline <- TRUE
        previous
      })
    forecast(result)
    if (!is.null(result)) {
      choices <- forecast_choices(result$data)
      chosen <- input$forecast_day
      if (is.null(chosen) || !chosen %in% choices) chosen <- choices[1]
      updateSelectInput(session, "forecast_day", choices = choices, selected = chosen)
    }
    session$sendCustomMessage("sgReady", list(available = !is.null(result), force = force))
    if (force) showNotification(
      if (is.null(result)) "Brak prognozy. Sprawdź połączenie z internetem."
      else if (result$is_offline) "Nie udało się odświeżyć prognozy. Pokazujemy zapisaną kopię."
      else "Prognoza została odświeżona.",
      type = if (is.null(result) || result$is_offline) "warning" else "message", duration = 4)
  }
  observeEvent(TRUE, refresh(FALSE), once = TRUE)
  observeEvent(input$refresh_forecast, refresh(TRUE))

  output$data_status_banner <- renderUI({
    st <- forecast()
    if (seasonal()) return(span(class = "status seasonal", "Mediany z 5 lat"))
    if (is.null(st)) return(span(class = "status offline", "Brak prognozy"))
    time <- format(st$timestamp, "%H:%M", tz = "Europe/Warsaw")
    span(class = paste("status", if (st$is_offline) "offline"),
         if (st$is_offline) "Offline" else "Aktualizacja", span(class = "stamp", paste0(" ", time)))
  })

  output$notice <- renderUI({
    if (seasonal() || !is.null(forecast())) {
      if (!any(ranked_spots()$is_safe)) {
        return(div(class = "notice", sg_icon("warn"),
          "Żaden spot nie spełnia wymagań Twojego profilu. Sprawdź inny okres lub region.",
          if (!seasonal() && isTRUE(forecast()$is_offline))
            paste("Kopia z", format(forecast()$timestamp, "%d.%m.%Y %H:%M", tz = "Europe/Warsaw"))))
      }
    }
    if (seasonal()) return(NULL)
    st <- forecast()
    if (is.null(st)) {
      return(div(class = "notice", sg_icon("warn"), "Brak prognozy i zapisanej kopii.",
          tags$button(type = "button", class = "link-button", "data-season" = "", "Otwórz planer sezonowy")))
    }
    if (isTRUE(st$is_offline)) {
      stamp <- format(st$timestamp, "%d.%m.%Y, %H:%M", tz = "Europe/Warsaw")
      return(div(class = "notice", sg_icon("info"), paste("Zapisana prognoza z", stamp),
                 if (as.integer(req(input$forecast_day)) > 7) "· Fale szacowane"))
    }
    if (as.integer(req(input$forecast_day)) > 7)
      div(class = "notice", sg_icon("info"), "Dni 8–14 · Fale szacowane na podstawie wiatru i ostatniej prognozy morskiej.")
  })

  profile <- reactive({
    req(input$surfer_level, input$cold_sensitivity, input$region_filter,
        input$data_mode, input$forecast_day, input$seasonal_month, input$preferences)
    pref <- input$preferences
    weights <- c(wave = pref$w_wave, wind = pref$w_wind, crowd = pref$w_crowd, temp = pref$w_temp)
    list(weight_kg = pref$surfer_weight, level = input$surfer_level,
         cold_sensitivity = input$cold_sensitivity, region = input$region_filter, data_mode = input$data_mode,
         forecast_day = as.integer(input$forecast_day), seasonal_month = as.integer(input$seasonal_month),
         weights_raw = weights)
  })

  ranked_spots <- reactive({
    prof <- profile()
    conditions <- if (seasonal()) {
      get_seasonal_conditions(seasonal_stats_data, prof$seasonal_month)
    } else {
      st <- req(forecast())
      dplyr::filter(st$data, .data$day_index == prof$forecast_day)
    }
    joined <- dplyr::inner_join(spots_data, conditions, by = "spot_id")
    if (prof$region != "Wszystkie") joined <- joined[joined$region == prof$region, , drop = FALSE]
    req(nrow(joined) > 0)
    joined |>
      enrich_conditions_physics(prof$cold_sensitivity) |>
      compute_topsis(prof$level, prof$weights_raw)
  })

  # Bez ręcznego wyboru pokaż lidera. Po wyborze zachowaj spot przy zmianie daty.
  # Identyfikator spotu pozostaje jednoznaczny po sortowaniu i filtrowaniu tabeli.
  pinned <- reactiveVal(NULL)
  selected <- reactive({
    df <- ranked_spots()
    id <- pinned()
    if (!is.null(id) && id %in% df$spot_id) id else df$spot_id[1]
  })
  choose <- function(id) {
    if (length(id) == 1L && id %in% ranked_spots()$spot_id) pinned(id)
  }
  observeEvent(input$spot_map_marker_click, choose(input$spot_map_marker_click$id))
  observeEvent(input$spot_pick, choose(input$spot_pick))
  observeEvent(input$best_pick, pinned(NULL))
  observeEvent(input$analysis_pick, choose(input$analysis_pick))

  observe({
    df <- ranked_spots()
    id <- selected()
    if (!is.null(pinned()) && !pinned() %in% df$spot_id) pinned(NULL)
    ids <- df[order(df$name), ]
    labels <- spot_label(ids$name, ids$country)
    choices <- stats::setNames(ids$spot_id, paste(labels$title, labels$area, sep = " · "))
    updateSelectInput(session, "analysis_spot_id", choices = choices, selected = id)
    session$sendCustomMessage("sgSelection", list(id = id, region = input$region_filter))
  })

  output$spot_map <- renderLeaflet(init_spot_map())
  map_region <- NULL
  observe({
    req(input$spot_map_zoom)
    df <- ranked_spots()
    region <- input$region_filter
    update_spot_map_proxy(leafletProxy("spot_map"), df, selected(), !identical(map_region, region))
    map_region <<- region
  })

  output$ranking_table <- DT::renderDT({
    build_ranking_dt(ranked_spots(), isolate(selected()))
  }, server = FALSE)
  output$spot_count <- renderUI({
    df <- ranked_spots()
    span(class = "count", title = "Liczba spotów spełniających kryteria profilu", sprintf("%s/%s", sum(df$is_safe), nrow(df)))
  })

  bundle <- reactive({
    df <- ranked_spots()
    s <- df[df$spot_id == selected(), , drop = FALSE]
    prof <- profile()
    st <- forecast()
    prof$is_offline <- !seasonal() && isTRUE(st$is_offline)
    prof$timestamp <- st$timestamp
    list(row = s, gear = recommend_full_gear(s, prof), profile = prof)
  })
  output$spot_card <- renderUI({
    b <- bundle()
    build_spot_card_ui(b$row, b$gear)
  })
  output$gear_card <- renderUI({
    b <- bundle()
    gear_summary(b$row, b$gear, any(ranked_spots()$is_safe))
  })
  output$details_content <- renderUI({
    b <- bundle()
    spot_details(b$row, b$gear, b$profile)
  })
  output$export_context <- renderUI({
    b <- bundle()
    period <- session_period(b$row, b$profile)
    div(tags$b(b$row$name), tags$p(paste(period$period, period$mode, sep = " · ")),
        if (period$offline) tags$p("Zapisana prognoza z ", period$timestamp),
        if (!b$row$is_safe) tags$p("Spot odrzucony. Karta nie zawiera rekomendacji sprzętu."))
  })

  output$forecast_14d_plot <- renderPlotly({
    prof <- profile()
    s <- spots_data[spots_data$spot_id == selected(), , drop = FALSE]
    build_forecast_14d_plot(forecast()$data, seasonal_stats_data, s,
      active_day = if (!seasonal()) prof$forecast_day,
      active_month = if (seasonal()) prof$seasonal_month,
      dark = identical(input$theme, "dark"))
  })
  output$top3_radar_plot <- renderPlotly({
    build_top3_radar_plot(ranked_spots(), dark = identical(input$theme, "dark"))
  })

  observeEvent(input$chart_period, {
    x <- input$chart_period
    req(input$main_tabs == "tab_analysis", x >= 1, x <= if (seasonal()) 12 else 14)
    updateSelectInput(session, if (seasonal()) "seasonal_month" else "forecast_day", selected = x)
  })

  export <- function(ext, writer) {
    force(ext)
    force(writer)
    downloadHandler(
      filename = function() {
        b <- bundle()
        session_export_filename(b$row, b$profile, ext)
      },
      content = function(file) {
        b <- bundle()
        writer(file, b$row, b$gear, b$profile)
      })
  }
  output$download_html <- export("html", write_session_html)
  output$download_csv <- export("csv", write_session_csv)
  for (id in c("download_html", "download_csv", "details_content", "export_context", "notice", "spot_count")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
}

shinyApp(ui = ui, server = server)
