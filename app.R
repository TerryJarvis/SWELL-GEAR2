# SWELL-GEAR – System Wspomagania Wyboru Spotu i Sprzętu Surfingowego
# Główny plik startowy aplikacji R Shiny (Task 1.1)

library(shiny)
library(bslib)
library(leaflet)
library(plotly)

# Jawne ładowanie modułów z folderu R/ z wymuszeniem UTF-8 (bezpieczne na Windows)
r_module_files <- sort(list.files("R", pattern = "\\.[rR]$", full.names = TRUE))
if (length(r_module_files) > 0) {
  lapply(r_module_files, source, encoding = "UTF-8")
}

# Wczytanie statycznej bazy spotów i statystyk wieloletnich przy starcie aplikacji
spots_data <- load_spots("data/spots.csv")
seasonal_stats_data <- load_seasonal_stats("data/seasonal_stats.rds")

month_choices <- stats::setNames(
  1:12,
  c(
    "Styczeń", "Luty", "Marzec", "Kwiecień", "Maj", "Czerwiec",
    "Lipiec", "Sierpień", "Wrzesień", "Październik", "Listopad", "Grudzień"
  )
)

# Pomocnicza etykieta z ikoną i dymkiem bslib::tooltip (HU-13)
label_with_tip <- function(text, tip) {
  tags$span(
    class = "sg-label-tip",
    tags$span(text),
    bslib::tooltip(
      shiny::icon("circle-info", class = "sg-tip-icon"),
      tip,
      placement = "right"
    )
  )
}

# Spójna paleta kolorów i typografia aplikacji (motyw Piaskowy / Ciemny Ocean)
swell_theme <- bs_theme(
  version = 5,
  bg = "#FFFFFF",
  fg = "#0B3948",
  primary = "#0F4C5C",
  secondary = "#2A9D8F",
  success = "#16A34A",
  info = "#0284C7",
  warning = "#D97706",
  danger = "#E76F51",
  base_font = font_collection(
    font_google("Plus Jakarta Sans", wght = c(400, 500, 600, 700), local = FALSE),
    "Segoe UI", "system-ui", "-apple-system", "sans-serif"
  ),
  heading_font = font_collection(
    font_google("Space Grotesk", wght = c(600, 700), local = FALSE),
    "Plus Jakarta Sans", "Segoe UI", "sans-serif"
  ),
  code_font = font_collection(
    font_google("JetBrains Mono", wght = c(400, 500, 600, 700), local = FALSE),
    "Consolas", "Monaco", "monospace"
  ),
  "body-bg" = "#F5F2EA",
  "card-bg" = "#FFFFFF",
  "card-border-color" = "#DCE6E9",
  "card-border-radius" = "1rem",
  "border-radius" = "0.65rem"
)

ui <- page_navbar(
  id = "main_tabs",
  title = div(
    class = "sg-brand-wrap",
    div(
      class = "sg-logo-box",
      htmltools::HTML(
        "<svg width='22' height='22' viewBox='0 0 24 24' fill='none' stroke='#FFFFFF' stroke-width='2.1' stroke-linecap='round' stroke-linejoin='round'>
          <path d='M2 15.5c2.6-2.5 5.2-2.5 7.8 0s5.2 2.5 7.8 0 3.2-2.2 4.4-.5'/>
          <path d='M2 10.5c3.2-4.2 6.8-5.2 10.3-3.1 1.9 1.1 2.2 3.3.7 4.3-1.2.8-2.6.1-2.8-1.1'/>
          <path d='M2 19.8c2.6-2 5.2-2 7.8 0s5.2 2 7.8 0 3.2-1.8 4.4-.4' opacity='0.6'/>
        </svg>"
      )
    ),
    div(
      div(
        class = "d-flex align-items-center",
        span(class = "sg-brand-title", "SWELL-GEAR"),
        span(class = "sg-version-pill d-none d-sm-inline-block", "v1.4")
      ),
      div(
        class = "sg-brand-subtitle d-none d-xl-block",
        "System wspomagania wyboru spotu i sprzętu surfingowego"
      )
    )
  ),
  theme = swell_theme,
  fillable = FALSE,
  navbar_options = navbar_options(collapsible = TRUE),

  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
    tags$script(src = "ui_extras.js")
  ),

  # Lewy panel boczny: 3 karty akordeonu + przycisk odświeżania
  sidebar = sidebar(
    width = 308,
    open = "desktop",
    class = "sg-sidebar",

    bslib::accordion(
      id = "sidebar_sections",
      open = c("sec_profile", "sec_mode", "sec_weights"),
      multiple = TRUE,
      class = "sg-sidebar-accordion",

      bslib::accordion_panel(
        title = "Profil surfera",
        value = "sec_profile",
        icon = shiny::icon("user"),
        sliderInput(
          inputId = "surfer_weight",
          label = label_with_tip(
            "Waga ciała (kg)",
            "Służy do obliczenia docelowego litrażu deski (L) na bazie współczynnika wyporności L/kg."
          ),
          min = 40,
          max = 120,
          value = 75,
          step = 1
        ),
        div(
          class = "sg-segmented sg-seg-navy",
          radioButtons(
            inputId = "surfer_level",
            label = label_with_tip(
              "Poziom zaawansowania",
              "Wpływa na filtr bezpieczeństwa (odrzuca m.in. płytkie rafy i zbyt duże fale dla początkujących) oraz dobór deski."
            ),
            choices = c(
              "Początk." = "Początkujący",
              "Średnioz." = "Średniozaawansowany",
              "Zaawans." = "Zaawansowany"
            ),
            selected = "Średniozaawansowany",
            inline = TRUE
          )
        ),
        selectInput(
          inputId = "cold_sensitivity",
          label = label_with_tip(
            "Wrażliwość na zimno",
            "Koryguje temperaturę odczuwalną przy doborze grubości pianki, butów i rękawic."
          ),
          choices = c(
            "Niska (+1.5°C komfortu)" = "Niska",
            "Standardowa (normalna)" = "Standardowa",
            "Wysoka (korekta -2.0°C)" = "Wysoka"
          ),
          selected = "Standardowa"
        )
      ),

      bslib::accordion_panel(
        title = "Tryb i okres",
        value = "sec_mode",
        icon = shiny::icon("calendar-days"),
        div(
          class = "sg-segmented sg-seg-teal",
          radioButtons(
            inputId = "data_mode",
            label = NULL,
            choices = c(
              "Prognoza 1–14d" = "forecast",
              "Planer 1–12m" = "seasonal"
            ),
            selected = "forecast",
            inline = TRUE
          )
        ),
        conditionalPanel(
          condition = "input.data_mode == 'forecast'",
          sliderInput(
            inputId = "forecast_day",
            label = "Wybrany dzień (1–14)",
            min = 1,
            max = 14,
            value = 1,
            step = 1
          ),
          div(
            class = "sg-day-hint",
            span("D1–7: Marine"),
            span(class = "sg-est-hint", "D8–14: Estymacja")
          )
        ),
        conditionalPanel(
          condition = "input.data_mode == 'seasonal'",
          selectInput(
            inputId = "seasonal_month",
            label = "Miesiąc (mediana 5 lat)",
            choices = month_choices,
            selected = as.integer(format(Sys.Date(), "%m"))
          )
        ),
        selectInput(
          inputId = "region_filter",
          label = "Region spotów",
          choices = c(
            "Wszystkie (Polska + Europa)" = "Wszystkie",
            "Polska — Bałtyk" = "Polska",
            "Europa — Atlantyk" = "Europa"
          ),
          selected = "Wszystkie"
        )
      ),

      bslib::accordion_panel(
        title = "Wagi TOPSIS (1–10)",
        value = "sec_weights",
        icon = shiny::icon("scale-balanced"),
        sliderInput(
          "w_wave",
          label_with_tip("Energia fali (H²·T)", "Waga dopasowania wysokości i okresu fali do Twojego poziomu."),
          min = 1, max = 10, value = 8, step = 1
        ),
        sliderInput(
          "w_wind",
          label_with_tip("Wiatr od lądu (offshore)", "Premiuje wiatr wiejący z lądu w stronę morza, który wygładza i porządkuje fale."),
          min = 1, max = 10, value = 8, step = 1
        ),
        sliderInput(
          "w_crowd",
          label_with_tip("Mały tłok", "Premiuje mniej zatłoczone spoty według skali obłożenia (1–10)."),
          min = 1, max = 10, value = 5, step = 1
        ),
        sliderInput(
          "w_temp",
          label_with_tip("Komfort termiczny", "Premiuje cieplejszą wodę i wyższą temperaturę odczuwalną powietrza."),
          min = 1, max = 10, value = 6, step = 1
        )
      )
    ),

    actionButton(
      inputId = "refresh_forecast",
      label = "Odśwież prognozę",
      icon = icon("rotate"),
      class = "btn-seafoam btn-sm w-100 mt-2 py-2"
    )
  ),

  nav_spacer(),

  # Zakładki nawigacji bezpośrednio w górnym pasku (Hero Navbar)
  nav_panel(
    title = "Mapa i Ranking",
    value = "tab_map_ranking",
    icon = shiny::icon("map"),
    # GÓRA: Czysta biała wizytówka spotu bezpośrednio na piaskowym tle
    card(
      class = "sg-hero-card mb-3",
      card_body(
        class = "sg-hero-card-body",
        uiOutput("spot_card")
      )
    ),
    # DÓŁ 50/50: Interaktywna mapa spotów + Tabela rankingowa DT z eksportem
    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        class = "sg-map-card",
        card_header(
          class = "sg-split-head",
          div(
            div(class = "sg-split-title", span(class = "sg-dot sg-dot-teal"), "Interaktywna mapa spotów"),
            div(class = "sg-split-sub", "Kliknij marker, aby zsynchronizować tabelę i kartę sprzętu")
          )
        ),
        card_body(
          padding = 0,
          class = "sg-map-body",
          leafletOutput("spot_map", height = "450px")
        )
      ),
      card(
        class = "sg-table-card",
        card_header(
          class = "sg-split-head",
          div(
            div(
              class = "sg-split-title",
              span(class = "sg-dot sg-dot-navy"),
              label_with_tip(
                "Ranking spotów (TOPSIS)",
                "Wynik 0–100% pokazuje bliskość do wirtualnego spotu idealnego A+ przy Twoich wagach kryteriów."
              )
            ),
            div(class = "sg-split-sub", "Dwukierunkowa synchronizacja z mapą • kliknij kolumnę, aby sortować")
          )
        ),
        card_body(
          class = "sg-table-body",
          DT::DTOutput("ranking_table")
        ),
        card_footer(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span(class = "small text-muted", "Eksport karty wybranego spotu:"),
          div(
            class = "d-flex gap-2 flex-wrap",
            downloadButton(
              outputId = "download_html",
              label = "Pobierz kartę HTML",
              class = "btn-primary btn-sm"
            ),
            downloadButton(
              outputId = "download_csv",
              label = "Eksportuj CSV",
              class = "btn-outline-secondary btn-sm"
            )
          )
        )
      )
    )
  ),

  nav_panel(
    title = "Analiza 14 dni & Radar",
    value = "tab_analysis",
    icon = shiny::icon("chart-line"),
    layout_columns(
      col_widths = c(8, 4),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span("Prognoza 14-dniowa na tle średniej wieloletniej"),
          div(
            style = "min-width: 240px;",
            selectInput(
              inputId = "analysis_spot_id",
              label = NULL,
              choices = stats::setNames(spots_data$spot_id, paste0(spots_data$name, " (", spots_data$country, ")")),
              width = "100%"
            )
          )
        ),
        card_body(
          plotlyOutput("forecast_14d_plot", height = "520px")
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Porównanie Top 3 spotów"),
        card_body(
          plotlyOutput("top3_radar_plot", height = "520px")
        )
      )
    )
  ),

  nav_panel(
    title = "Metodyka i Słownik",
    value = "tab_methodology",
    icon = shiny::icon("book-open"),
    layout_columns(
      col_widths = c(6, 6),
      div(
        class = "d-flex flex-column gap-3",
        card(
          card_header(
            class = "sg-card-head justify-content-between flex-wrap",
            div(class = "sg-card-head", shiny::icon("compass"), "Interaktywny symulator kąta wiatru"),
            span(id = "sgDemoWindBadge", class = "sg-status-pill sg-pill-ok", "Offshore (od lądu)")
          ),
          card_body(
            class = "sg-meth-body",
            tags$p(class = "small text-muted mb-2", "Przesuń suwak, aby zobaczyć klasyfikację wiatru względem plaży otwartej na Zachód (azymut 270°):"),
            div(
              class = "sg-wind-sim-wrap",
              htmltools::HTML("<svg id='sgDemoWindSvg' viewBox='0 0 180 180' style='width:154px;height:154px;flex-shrink:0;'></svg>"),
              div(
                class = "sg-wind-sim-controls",
                div(
                  class = "d-flex justify-content-between small fw-semibold",
                  span("Kierunek wiatru (skąd wieje):"),
                  span(id = "sgDemoWindDeg", class = "sg-mono", style = "color:var(--accent-seafoam);", "90° (E)")
                ),
                tags$input(id = "sgDemoWindSlider", type = "range", min = "0", max = "359", value = "90", class = "form-range"),
                div(id = "sgDemoWindDesc", class = "sg-wind-sim-desc")
              )
            )
          )
        ),
        card(
          card_header(class = "sg-card-head", shiny::icon("book-open"), "Słowniczek pojęć surfingowych"),
          card_body(
            class = "sg-meth-body",
            div(
              class = "sg-glossary-grid",
              div(
                class = "sg-glossary-tile",
                span(class = "sg-glossary-badge", style = "background:rgba(2,132,199,0.15);color:#0284C7;", "Swell / Rozkołys"),
                div("Długie, uporządkowane fale oceaniczne wygenerowane przez odległe niże — czystsze niż lokalna fala wiatrowa.")
              ),
              div(
                class = "sg-glossary-tile",
                span(class = "sg-glossary-badge", style = "background:rgba(42,157,143,0.15);color:#2A9D8F;", "Okres fali T [s]"),
                div("Czas między grzbietami fal. Im dłuższy okres (10–16 s), tym większa moc rozkołysu (", tags$code("E = H²·T"), ").")
              ),
              div(
                class = "sg-glossary-tile",
                span(class = "sg-glossary-badge", style = "background:rgba(217,119,6,0.16);color:#D97706;", "Azymut plaży"),
                div("Kierunek kompasowy (0°–359°), w który otwarta jest plaża (270° Portugalia, ~30° Półwysep Helski).")
              ),
              div(
                class = "sg-glossary-tile",
                span(class = "sg-glossary-badge", style = "background:rgba(231,111,81,0.16);color:#E76F51;", "Litraż deski [L]"),
                div("Objętość deski (24–98 L) decydująca o wyporności, wyliczana z wagi ciała, poziomu i energii fali.")
              )
            )
          )
        )
      ),
      div(
        class = "d-flex flex-column gap-3",
        card(
          card_header(class = "sg-card-head", shiny::icon("calculator"), "Silnik TOPSIS — 5 kroków obliczeniowych"),
          card_body(
            class = "sg-meth-body",
            div(
              class = "sg-step-list",
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "1"),
                div(
                  div(class = "sg-step-title", "Filtr bezpieczeństwa"),
                  div(class = "sg-step-desc", "Odrzuca spoty z dnem rafowym/skalistym lub falą przekraczającą limit dla poziomu surfera.")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "2"),
                div(
                  div(class = "sg-step-title", "Macierz 4 kryteriów"),
                  div(class = "sg-step-desc", "Dopasowanie energii fali (", tags$code("E = H²·T"), "), wskaźnik offshore, mały tłok i komfort termiczny.")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "3"),
                div(
                  div(class = "sg-step-title", "Normalizacja wektorowa"),
                  div(class = "sg-step-desc", "Sprowadzenie kryteriów do wspólnej skali: ", tags$code("r_ij = x_ij / √(Σx_ij²)"), ".")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "4"),
                div(
                  div(class = "sg-step-title", "Ważenie i punkty idealne"),
                  div(class = "sg-step-desc", tags$code("v_ij = w_j · r_ij"), " oraz wyznaczenie wzorca ", tags$code("A+"), " (max) i antywzorca ", tags$code("A-"), " (min).")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num final", "5"),
                div(
                  div(class = "sg-step-title", "Wynik końcowy (0–100%)"),
                  div(class = "sg-step-desc", "Odległości euklidesowe i indeks ", tags$code("C_i = D- / (D+ + D-) × 100%"), ".")
                )
              )
            )
          )
        ),
        card(
          card_header(class = "sg-card-head", shiny::icon("shirt"), "Progi doboru pianki, wosku i litrażu"),
          card_body(
            class = "sg-meth-body",
            tags$table(
              class = "table table-sm sg-ref-table mb-2",
              tags$thead(
                tags$tr(
                  tags$th("Temp. efektywna"),
                  tags$th("Pianka i akcesoria"),
                  tags$th("Wosk (z temp. wody)")
                )
              ),
              tags$tbody(
                tags$tr(tags$td(class = "sg-mono fw-bold", style = "color:#16A34A;", "≥ 20.5°C"), tags$td("Shorty 2 mm / Koszulka UV"), tags$td("Tropical / Warm")),
                tags$tr(tags$td(class = "sg-mono fw-bold", style = "color:#2A9D8F;", "17.5 – 20.4°C"), tags$td("Pianka długa 3/2 mm"), tags$td("Warm")),
                tags$tr(tags$td(class = "sg-mono fw-bold", style = "color:#0284C7;", "14.0 – 17.4°C"), tags$td("Pianka 4/3 mm (opcj. buty)"), tags$td("Cool")),
                tags$tr(tags$td(class = "sg-mono fw-bold", style = "color:#D97706;", "10.0 – 13.9°C"), tags$td("Pianka 5/4 mm + buty 3–5 mm"), tags$td("Cold")),
                tags$tr(tags$td(class = "sg-mono fw-bold", style = "color:#E76F51;", "< 10.0°C"), tags$td("Zimowa 6/5 mm + kaptur, buty, rękawice"), tags$td("Cold + Basecoat"))
              )
            ),
            div(
              class = "sg-ratio-grid",
              div(class = "sg-ratio-box", div(class = "text-muted", "Początkujący"), div(class = "sg-ratio-val", "0.90 × kg")),
              div(class = "sg-ratio-box", div(class = "text-muted", "Średniozaaw."), div(class = "sg-ratio-val", "0.56 × kg")),
              div(class = "sg-ratio-box", div(class = "text-muted", "Zaawansowany"), div(class = "sg-ratio-val", "0.39 × kg"))
            )
          )
        )
      )
    )
  ),

  nav_spacer(),

  nav_item(
    div(
      class = "sg-nav-actions",
      tags$button(
        id = "sgThemeToggleBtn",
        type = "button",
        class = "sg-theme-btn",
        title = "Przełącz motyw: Jasny Piaskowy / Ciemny Ocean",
        span(id = "sgThemeIcon", "☀️"),
        span(id = "sgThemeLabel", "Piaskowy")
      ),
      uiOutput("data_status_banner", inline = TRUE)
    )
  )
)

server <- function(input, output, session) {
  # Bufor prognozy w pamięci sesji (eliminuje zbędne zapytania przy zmianie suwaków)
  forecast_cache_state <- reactiveVal(NULL)

  # Pobranie prognozy przy starcie sesji (z automatycznym fallbackiem offline)
  observeEvent(TRUE, {
    res <- get_forecast_with_cache(
      spots_df = spots_data,
      cache_path = "cache/forecast_cache.rds",
      session_cache = forecast_cache_state(),
      ttl_minutes = 60,
      force_refresh = FALSE
    )
    forecast_cache_state(res)
  }, once = TRUE)

  # Ręczne odświeżenie prognozy z Open-Meteo
  observeEvent(input$refresh_forecast, {
    res <- get_forecast_with_cache(
      spots_df = spots_data,
      cache_path = "cache/forecast_cache.rds",
      session_cache = forecast_cache_state(),
      ttl_minutes = 60,
      force_refresh = TRUE
    )
    forecast_cache_state(res)
  })

  # Reaktywny obiekt profilu surfera i znormalizowanych wag kryteriów (Task 2.1)
  surfer_profile <- reactive({
    raw_w <- c(
      wave = as.numeric(input$w_wave),
      wind = as.numeric(input$w_wind),
      crowd = as.numeric(input$w_crowd),
      temp = as.numeric(input$w_temp)
    )
    sum_w <- sum(raw_w, na.rm = TRUE)
    norm_w <- if (is.na(sum_w) || sum_w <= 0) {
      c(wave = 0.25, wind = 0.25, crowd = 0.25, temp = 0.25)
    } else {
      raw_w / sum_w
    }

    list(
      weight_kg = as.numeric(input$surfer_weight),
      level = input$surfer_level,
      cold_sensitivity = input$cold_sensitivity,
      region = input$region_filter,
      data_mode = input$data_mode,
      forecast_day = as.integer(input$forecast_day),
      seasonal_month = as.integer(input$seasonal_month),
      weights_raw = raw_w,
      weights_norm = norm_w
    )
  })

  # Ujednolicona ramka warunków dla aktywnego dnia/miesiąca i wybranego regionu
  active_conditions <- reactive({
    prof <- surfer_profile()

    cond_df <- if (identical(prof$data_mode, "seasonal")) {
      get_seasonal_conditions(seasonal_stats_data, prof$seasonal_month)
    } else {
      st <- forecast_cache_state()
      req(st, st$data)
      dplyr::filter(st$data, .data$day_index == prof$forecast_day)
    }

    joined <- spots_data |>
      dplyr::inner_join(cond_df, by = "spot_id")

    if (!identical(prof$region, "Wszystkie")) {
      joined <- dplyr::filter(joined, .data$region == prof$region)
    }
    joined
  })

  # Ranking TOPSIS dla aktywnych warunków (Task 2.3)
  ranked_spots <- reactive({
    prof <- surfer_profile()
    cond <- active_conditions()
    req(nrow(cond) > 0)
    cond |>
      enrich_conditions_physics(prof$cold_sensitivity) |>
      compute_topsis(prof$level, prof$weights_raw)
  })

  # Wybrany spot (synchronizowany między mapą, tabelą i kartą spotu)
  selected_spot_id <- reactiveVal(NULL)

  # Domyślny wybór #1 z rankingu, gdy brak wyboru lub spot zniknął po zmianie regionu
  observe({
    df <- ranked_spots()
    req(nrow(df) > 0)
    cur <- selected_spot_id()
    if (is.null(cur) || !(cur %in% df$spot_id)) {
      selected_spot_id(df$spot_id[1])
    }
  })

  # Bazowa mapa leaflet (Task 3.1)
  output$spot_map <- renderLeaflet({
    init_spot_map()
  })

  # Aktualizacja markerów i wektorów kierunku po zmianie rankingu lub zaznaczonego spotu
  # req(input$spot_map_zoom) gwarantuje, że mapa zdążyła się już zamontować w przeglądarce
  observe({
    req(input$spot_map_zoom)
    df <- ranked_spots()
    sel <- selected_spot_id()
    req(nrow(df) > 0)
    update_spot_map_proxy(
      proxy = leafletProxy("spot_map"),
      ranked_df = df,
      selected_spot_id = sel,
      zoom_to_bounds = FALSE
    )
  })

  # Płynne przybliżenie widoku mapy po zmianie filtra regionu (Polska / Europa / Wszystkie)
  observeEvent(input$region_filter, {
    req(input$spot_map_zoom)
    df <- ranked_spots()
    req(nrow(df) > 0)
    update_spot_map_proxy(
      proxy = leafletProxy("spot_map"),
      ranked_df = df,
      selected_spot_id = selected_spot_id(),
      zoom_to_bounds = TRUE
    )
  }, ignoreInit = TRUE)

  # Kliknięcie pinezki na mapie wybiera spot w aplikacji
  observeEvent(input$spot_map_marker_click, {
    click <- input$spot_map_marker_click
    if (!is.null(click$id) && !identical(click$id, selected_spot_id())) {
      selected_spot_id(click$id)
    }
  })

  # Tabela rankingowa DT (Task 3.2); renderowana przy zmianie rankingu, zaznaczenie ustawia proxy
  output$ranking_table <- DT::renderDT({
    df <- ranked_spots()
    build_ranking_dt(df, isolate(selected_spot_id()))
  })

  # Kliknięcie wiersza w tabeli wybiera spot (synchronizacja tabela -> mapa/karta)
  observeEvent(input$ranking_table_rows_selected, {
    df <- ranked_spots()
    idx <- input$ranking_table_rows_selected
    if (length(idx) == 1 && idx <= nrow(df)) {
      new_id <- df$spot_id[idx]
      if (!identical(new_id, selected_spot_id())) {
        selected_spot_id(new_id)
      }
    }
  }, ignoreNULL = TRUE)

  # Zaznaczenie wiersza w tabeli po kliknięciu pinezki na mapie (mapa -> tabela)
  observeEvent(selected_spot_id(), {
    df <- ranked_spots()
    idx <- which(df$spot_id == selected_spot_id())
    cur <- input$ranking_table_rows_selected
    if (length(idx) == 1 && !identical(as.integer(cur), as.integer(idx))) {
      DT::selectRows(DT::dataTableProxy("ranking_table"), idx)
    }
  }, ignoreNULL = TRUE)

  # Dynamiczna karta wybranego spotu wraz z rekomendacją sprzętu
  output$spot_card <- renderUI({
    df <- ranked_spots()
    sel <- selected_spot_id()
    req(sel, nrow(df) > 0)
    row <- df[df$spot_id == sel, , drop = FALSE]
    req(nrow(row) == 1)
    gear <- recommend_full_gear(row[1, ], surfer_profile())
    build_spot_card_ui(row[1, ], gear)
  })

  # Synchronizacja listy wyboru spotu w zakładce Analiza z globalnym selected_spot_id
  observeEvent(selected_spot_id(), {
    sel <- selected_spot_id()
    df <- ranked_spots()
    choices <- stats::setNames(df$spot_id, paste0(df$name, " (", df$country, ")"))
    if (!is.null(sel) && sel %in% df$spot_id) {
      updateSelectInput(session, "analysis_spot_id", choices = choices, selected = sel)
    }
  }, ignoreNULL = TRUE)

  observeEvent(input$analysis_spot_id, {
    if (!is.null(input$analysis_spot_id) && !identical(input$analysis_spot_id, selected_spot_id())) {
      selected_spot_id(input$analysis_spot_id)
    }
  }, ignoreInit = TRUE)

  # Wykres prognozy 14-dniowej na tle średniej wieloletniej (Task 4.1)
  output$forecast_14d_plot <- renderPlotly({
    st <- forecast_cache_state()
    sel <- selected_spot_id()
    req(st, st$data, sel)
    spot_row <- spots_data[spots_data$spot_id == sel, , drop = FALSE]
    req(nrow(spot_row) == 1)
    prof <- surfer_profile()
    act_day <- if (identical(prof$data_mode, "forecast")) prof$forecast_day else NULL
    build_forecast_14d_plot(
      forecast_df = st$data,
      seasonal_df = seasonal_stats_data,
      spot_row = spot_row[1, ],
      active_day = act_day
    )
  })

  # Wykres radarowy porównujący 3 najlepsze bezpieczne spoty (Task 4.2)
  output$top3_radar_plot <- renderPlotly({
    df <- ranked_spots()
    req(nrow(df) > 0)
    build_top3_radar_plot(df)
  })

  # Eksport karty planowanej sesji do HTML oraz CSV (Task 5.2)
  current_session_bundle <- reactive({
    df <- ranked_spots()
    sel <- selected_spot_id()
    req(sel, nrow(df) > 0)
    row <- df[df$spot_id == sel, , drop = FALSE]
    req(nrow(row) == 1)
    prof <- surfer_profile()
    gear <- recommend_full_gear(row[1, ], prof)
    list(row = row[1, ], gear = gear, profile = prof)
  })

  output$download_html <- downloadHandler(
    filename = function() {
      b <- current_session_bundle()
      sprintf("SWELL-GEAR_Sesja_%s_%s.html", b$row$spot_id, as.character(b$row$date))
    },
    content = function(file) {
      b <- current_session_bundle()
      write_session_html(file, b$row, b$gear, b$profile)
    }
  )

  output$download_csv <- downloadHandler(
    filename = function() {
      b <- current_session_bundle()
      sprintf("SWELL-GEAR_Sesja_%s_%s.csv", b$row$spot_id, as.character(b$row$date))
    },
    content = function(file) {
      b <- current_session_bundle()
      write_session_csv(file, b$row, b$gear, b$profile)
    }
  )

  # Odznaka statusu w górnym pasku: Online / Offline (Cache)
  output$data_status_banner <- renderUI({
    st <- forecast_cache_state()
    if (is.null(st)) {
      return(span(class = "sg-nav-status sg-nav-loading", "Ładowanie..."))
    }
    ts_str <- format(st$timestamp, "%Y-%m-%d %H:%M")
    n_spots <- length(unique(st$data$spot_id))

    if (isTRUE(st$is_offline)) {
      span(
        class = "sg-nav-status sg-nav-offline alert-warning",
        title = sprintf("Tryb offline: dane z cache (%s) • %d spotów", ts_str, n_spots),
        span(class = "sg-nav-dot sg-dot-amber"),
        sprintf("Offline (%s)", format(st$timestamp, "%d.%m %H:%M"))
      )
    } else {
      span(
        class = "sg-nav-status sg-nav-online",
        title = sprintf("Open-Meteo aktualizacja: %s • %d spotów", ts_str, n_spots),
        span(class = "sg-nav-dot sg-dot-green"),
        "Online"
      )
    }
  })
}

shinyApp(ui = ui, server = server)
