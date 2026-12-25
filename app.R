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

# Spójna paleta kolorów i typografia aplikacji (morski styl bslib – Krok UI.1)
swell_theme <- bs_theme(
  version = 5,
  bg = "#ffffff",
  fg = "#1e293b",
  primary = "#0f4c5c",
  secondary = "#1f6e7a",
  success = "#2a9d8f",
  info = "#0284c7",
  warning = "#d97706",
  danger = "#dc2626",
  base_font = font_collection(
    font_google("Plus Jakarta Sans", wght = c(400, 500, 600, 700), local = FALSE),
    "Segoe UI", "system-ui", "-apple-system", "sans-serif"
  ),
  heading_font = font_collection(
    font_google("Plus Jakarta Sans", wght = c(600, 700), local = FALSE),
    "Segoe UI", "system-ui", "-apple-system", "sans-serif"
  ),
  code_font = font_collection(
    font_google("JetBrains Mono", wght = c(400, 500, 600), local = FALSE),
    "Consolas", "Monaco", "monospace"
  ),
  "body-bg" = "#edf3f6",
  "card-bg" = "#ffffff",
  "card-border-color" = "rgba(15, 76, 92, 0.11)",
  "card-border-radius" = "0.85rem",
  "card-cap-bg" = "#f8fbfc",
  "border-radius" = "0.65rem"
)

ui <- page_sidebar(
  title = div(
    class = "d-flex align-items-center flex-wrap",
    span(class = "sg-brand-title", "SWELL-GEAR"),
    span(
      class = "sg-brand-subtitle d-none d-md-inline",
      "System Wspomagania Wyboru Spotu i Sprzętu Surfingowego"
    )
  ),
  theme = swell_theme,
  fillable = TRUE,

  # Dołączenie stylów z www/custom.css
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
  ),

  # Panel boczny: 3 zwarte sekcje (Profil, Tryb i okres, Wagi TOPSIS) – Krok UI.2
  sidebar = sidebar(
    width = 325,
    open = "desktop",
    class = "sg-sidebar",

    bslib::accordion(
      id = "sidebar_sections",
      open = c("sec_profile", "sec_mode", "sec_weights"),
      multiple = TRUE,
      class = "sg-sidebar-accordion",

      bslib::accordion_panel(
        title = "1. Profil surfera",
        value = "sec_profile",
        icon = shiny::icon("user-gear"),
        sliderInput(
          inputId = "surfer_weight",
          label = label_with_tip(
            "Waga ciała (kg):",
            "Służy do obliczenia docelowego litrażu deski (L) na bazie współczynnika wyporności L/kg."
          ),
          min = 40,
          max = 120,
          value = 75,
          step = 1
        ),
        selectInput(
          inputId = "surfer_level",
          label = label_with_tip(
            "Poziom zaawansowania:",
            "Wpływa na filtr bezpieczeństwa (odrzuca m.in. płytkie rafy i zbyt duże fale dla początkujących) oraz dobór deski."
          ),
          choices = c("Początkujący", "Średniozaawansowany", "Zaawansowany"),
          selected = "Średniozaawansowany"
        ),
        selectInput(
          inputId = "cold_sensitivity",
          label = label_with_tip(
            "Wrażliwość na zimno:",
            "Koryguje temperaturę odczuwalną przy doborze grubości pianki, butów i rękawic."
          ),
          choices = c("Niska", "Standardowa", "Wysoka"),
          selected = "Standardowa"
        )
      ),

      bslib::accordion_panel(
        title = "2. Tryb i okres",
        value = "sec_mode",
        icon = shiny::icon("calendar-days"),
        radioButtons(
          inputId = "data_mode",
          label = NULL,
          choices = c(
            "Prognoza 1–14 dni" = "forecast",
            "Planer Sezonowy (1–12)" = "seasonal"
          ),
          selected = "forecast"
        ),
        conditionalPanel(
          condition = "input.data_mode == 'forecast'",
          sliderInput(
            inputId = "forecast_day",
            label = "Dzień prognozy (1–14):",
            min = 1,
            max = 14,
            value = 1,
            step = 1
          )
        ),
        conditionalPanel(
          condition = "input.data_mode == 'seasonal'",
          selectInput(
            inputId = "seasonal_month",
            label = "Miesiąc wyjazdu:",
            choices = month_choices,
            selected = as.integer(format(Sys.Date(), "%m"))
          )
        ),
        selectInput(
          inputId = "region_filter",
          label = "Region:",
          choices = c("Wszystkie" = "Wszystkie", "Polska" = "Polska", "Europa" = "Europa"),
          selected = "Wszystkie"
        ),
        div(
          class = "sg-sidebar-status-wrap",
          uiOutput("data_status_banner"),
          actionButton(
            inputId = "refresh_forecast",
            label = "Odśwież prognozę",
            icon = icon("rotate"),
            class = "btn-outline-primary btn-sm w-100 mt-1"
          )
        )
      ),

      bslib::accordion_panel(
        title = "3. Wagi kryteriów TOPSIS",
        value = "sec_weights",
        icon = shiny::icon("sliders"),
        sliderInput(
          "w_wave",
          label_with_tip("Energia fali (1–10):", "Waga dopasowania wysokości i okresu fali do Twojego poziomu."),
          min = 1, max = 10, value = 8, step = 1
        ),
        sliderInput(
          "w_wind",
          label_with_tip("Wiatr od lądu (1–10):", "Premiuje wiatr wiejący z lądu w stronę morza, który wygładza i porządkuje fale."),
          min = 1, max = 10, value = 8, step = 1
        ),
        sliderInput(
          "w_crowd",
          label_with_tip("Mały tłok (1–10):", "Premiuje mniej zatłoczone spoty według skali obłożenia (1–10)."),
          min = 1, max = 10, value = 5, step = 1
        ),
        sliderInput(
          "w_temp",
          label_with_tip("Komfort termiczny (1–10):", "Premiuje cieplejszą wodę i wyższą temperaturę odczuwalną powietrza."),
          min = 1, max = 10, value = 6, step = 1
        )
      )
    )
  ),

  # Główny obszar roboczy z zakładkami docelowymi
  navset_card_underline(
    id = "main_tabs",
    title = "Panel decyzyjny",

    nav_panel(
      title = "Mapa i Ranking",
      value = "tab_map_ranking",
      layout_columns(
        col_widths = c(7, 5),
        card(
          full_screen = TRUE,
          class = "sg-map-card",
          card_header(
            class = "sg-card-head",
            shiny::icon("map-location-dot"),
            "Interaktywna mapa spotów (Polska / Europa)"
          ),
          card_body(
            padding = 0,
            class = "sg-map-body",
            leafletOutput("spot_map", height = "460px")
          )
        ),
        card(
          class = "sg-spot-panel",
          card_header(
            class = "sg-card-head",
            shiny::icon("clipboard-list"),
            label_with_tip(
              "Karta wybranego spotu i dobór sprzętu",
              "Litraż deski, układ stateczników, pianka, akcesoria i wosk wyliczane automatycznie dla klikniętego spotu."
            )
          ),
          card_body(
            class = "sg-spot-body",
            uiOutput("spot_card")
          ),
          card_footer(
            class = "d-flex gap-2 flex-wrap",
            downloadButton(
              outputId = "download_html",
              label = "Pobierz kartę HTML",
              class = "btn-primary btn-sm flex-fill"
            ),
            downloadButton(
              outputId = "download_csv",
              label = "Pobierz raport CSV",
              class = "btn-outline-primary btn-sm flex-fill"
            )
          )
        )
      ),
      card(
        class = "sg-table-card",
        card_header(
          class = "sg-card-head",
          shiny::icon("ranking-star"),
          label_with_tip(
            "Ranking spotów (metoda TOPSIS)",
            "Wynik 0–100% pokazuje bliskość do wirtualnego spotu idealnego A+ przy Twoich wagach kryteriów."
          )
        ),
        card_body(
          class = "sg-table-body",
          DT::DTOutput("ranking_table")
        )
      )
    ),

    nav_panel(
      title = "Analiza 14 dni & Radar Top 3",
      value = "tab_analysis",
      layout_columns(
        col_widths = c(7, 5),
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
      title = "Metodyka i Słowniczek",
      value = "tab_methodology",
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(class = "sg-card-head", shiny::icon("book-open"), "Słowniczek pojęć surfingowych"),
          card_body(
            class = "sg-meth-body",
            div(
              class = "sg-glossary-item",
              div(class = "sg-glossary-term", "Rozkołys (Swell) i okres fali (T)"),
              div(
                class = "sg-glossary-desc",
                "Fale wygenerowane daleko na otwartym akwenie, docierające do brzegu w równych seriach. ",
                "Dłuższy okres (np. 10–15 s na oceanie vs 5–6 s na Bałtyku) oznacza większą energię i czystszą ścianę fali."
              )
            ),
            div(
              class = "sg-glossary-item",
              div(class = "sg-glossary-term", "Klasyfikacja wiatru względem linii brzegowej"),
              div(
                class = "sg-wind-badges",
                span(class = "sg-wind-pill sg-pill-good", "Od lądu (offshore) ≤ 45° — najczystsza fala"),
                span(class = "sg-wind-pill sg-pill-mid", "Boczny (cross-shore) 45°–135° — wzdłuż plaży"),
                span(class = "sg-wind-pill sg-pill-bad", "Od morza (onshore) > 135° — wzburza falę")
              )
            ),
            div(
              class = "sg-glossary-item",
              div(class = "sg-glossary-term", "Azymut ekspozycji plaży (0–359°)"),
              div(
                class = "sg-glossary-desc",
                "Kierunek geograficzny, w który „patrzy” plaża w stronę otwartej wody (np. 270° = zachód, 30° = północny wschód). ",
                "Pozwala wyliczyć idealny kierunek offshore: ", tags$code("(beach_azimuth + 180) mod 360"), "."
              )
            ),
            div(
              class = "sg-glossary-item",
              div(class = "sg-glossary-term", "Litraż deski (L), rodzaj dna i pływ"),
              div(
                class = "sg-glossary-desc",
                "Litraż określa wyporność i łatwość łapania fal. Dno piaszczyste jest najbezpieczniejsze do nauki; ",
                "skały i rafa wymagają większego doświadczenia. Na oceanie wysokość pływu zmienia głębokość nad łachami, a na Bałtyku pływy są pomijalne."
              )
            )
          )
        ),
        card(
          card_header(class = "sg-card-head", shiny::icon("calculator"), "Algorytm TOPSIS i fizyka fali (5 kroków)"),
          card_body(
            class = "sg-meth-body",
            div(
              class = "sg-formula-row",
              span(class = "sg-formula-pill", "Energia fali: ", tags$code("E = H² × T")),
              span(class = "sg-formula-pill", "Komfort: ", tags$code("0.70·Twody + 0.30·Todcz"))
            ),
            div(
              class = "sg-step-list",
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "1"),
                div(
                  div(class = "sg-step-title", "Twardy filtr bezpieczeństwa"),
                  div(class = "sg-step-desc", "Automatyczne odrzucenie spotów z rafą/skałami lub zbyt wysoką falą/energią dla wybranego poziomu surfera.")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "2"),
                div(
                  div(class = "sg-step-title", "Macierz 4 kryteriów"),
                  div(class = "sg-step-desc", "Dopasowanie energii fali do poziomu, jakość kierunku wiatru, mały tłok (10 − tłok) oraz komfort termiczny.")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "3"),
                div(
                  div(class = "sg-step-title", "Normalizacja wektorowa"),
                  div(class = "sg-step-desc", "Sprowadzenie kryteriów do wspólnej skali: ", tags$code("r_ij = x_ij / √(Σ x_ij²)"), ".")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "4"),
                div(
                  div(class = "sg-step-title", "Ważenie i punkty odniesienia"),
                  div(class = "sg-step-desc", "Przemnożenie przez wagi użytkownika (1–10) i wyznaczenie rozwiązania idealnego ", tags$code("A+"), " oraz anty-idealnego ", tags$code("A-"), ".")
                )
              ),
              div(
                class = "sg-step-item",
                span(class = "sg-step-num", "5"),
                div(
                  div(class = "sg-step-title", "Odległości euklidesowe i wynik 0–100%"),
                  div(class = "sg-step-desc", "Końcowy ranking: ", tags$code("C_i = D_i- / (D_i+ + D_i-) × 100%"), ".")
                )
              )
            )
          )
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(class = "sg-card-head", shiny::icon("water"), "Zasady doboru deski i stateczników"),
          card_body(
            class = "sg-meth-body",
            tags$p(
              class = "small text-muted mb-2",
              "Bazowy litraż wyznaczany jest jako ", tags$code("waga [kg] × współczynnik poziomu"),
              " (Początkujący: 0.90, Średniozaawansowany: 0.56, Zaawansowany: 0.39 L/kg) z korektą pod energię fali (zakres 24–98 L)."
            ),
            tags$table(
              class = "table table-sm sg-ref-table mb-0",
              tags$thead(
                tags$tr(
                  tags$th("Klasa deski"),
                  tags$th("Kiedy rekomendowana"),
                  tags$th("Stateczniki")
                )
              ),
              tags$tbody(
                tags$tr(
                  tags$td(tags$strong("Długa deska"), br(), tags$span(class = "text-muted", "Longboard / Minimalibu")),
                  tags$td("Początkujący lub bardzo małe fale (E < 3.0)"),
                  tags$td("Single Fin / 2+1")
                ),
                tags$tr(
                  tags$td(tags$strong("Szeroka deska"), br(), tags$span(class = "text-muted", "Fish / Groveler")),
                  tags$td("Mniejsze i średnie fale (E < 8.5–9.0)"),
                  tags$td("Twin / Quad")
                ),
                tags$tr(
                  tags$td(tags$strong("Deska pośrednia"), br(), tags$span(class = "text-muted", "Mid-length / Funboard")),
                  tags$td("Umiarkowany i mocny rozkołys (E < 13.5–18)"),
                  tags$td("2+1 / Thruster")
                ),
                tags$tr(
                  tags$td(tags$strong("Krótka wyczynowa"), br(), tags$span(class = "text-muted", "Shortboard")),
                  tags$td("Mocne fale dla wyższych poziomów"),
                  tags$td("Thruster / Quad")
                )
              )
            )
          )
        ),
        card(
          card_header(class = "sg-card-head", shiny::icon("shirt"), "Ochrona termiczna i źródła danych"),
          card_body(
            class = "sg-meth-body",
            tags$table(
              class = "table table-sm sg-ref-table mb-2",
              tags$thead(
                tags$tr(
                  tags$th("Temp. odczuwalna"),
                  tags$th("Pianka"),
                  tags$th("Akcesoria")
                )
              ),
              tags$tbody(
                tags$tr(tags$td("< 10.0°C"), tags$td("Zimowa 6/5 mm z kapturem"), tags$td("Buty 5–7 mm, rękawice, kaptur")),
                tags$tr(tags$td("10.0 – 13.9°C"), tags$td("Pianka 5/4 mm"), tags$td("Buty 3–5 mm (opcj. rękawice)")),
                tags$tr(tags$td("14.0 – 17.9°C"), tags$td("Pianka 4/3 mm"), tags$td("Opcj. cienkie buty 2–3 mm")),
                tags$tr(tags$td("18.0 – 20.4°C"), tags$td("Pianka 3/2 mm"), tags$td("Brak")),
                tags$tr(tags$td("≥ 20.5°C"), tags$td("Shorty 2 mm / UV"), tags$td("Brak"))
              )
            ),
            div(
              class = "sg-data-note",
              shiny::icon("database"),
              span(
                tags$strong("Wosk: "), "dobierany osobno wg temperatury wody (Cold < 14°C, Cool 14–19°C, Warm 19–24°C, Tropical > 24°C). ",
                tags$strong("Dane: "), "Open-Meteo (Marine 1–7 dni, Weather 1–14 dni + estymacja hybrydowa 8–14 dni), bufor offline oraz Planer Sezonowy z 5-letnich median."
              )
            )
          )
        )
      )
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

  # Baner statusu: dane na żywo / bufor sesji / tryb offline
  output$data_status_banner <- renderUI({
    st <- forecast_cache_state()
    if (is.null(st)) {
      return(div(class = "alert alert-secondary py-2 px-3 small mb-0", "Ładowanie prognozy..."))
    }
    ts_str <- format(st$timestamp, "%Y-%m-%d %H:%M")
    n_spots <- length(unique(st$data$spot_id))

    if (isTRUE(st$is_offline)) {
      div(
        class = "alert alert-warning py-2 px-3 small mb-0",
        strong("Tryb offline"),
        br(),
        sprintf("Dane z pamięci lokalnej (%s) • %d spotów", ts_str, n_spots)
      )
    } else {
      mode_label <- if (identical(st$source_mode, "live_api")) "Dane na żywo (Open-Meteo)" else "Bufor sesji"
      div(
        class = "alert alert-success py-2 px-3 small mb-0",
        strong(mode_label),
        br(),
        sprintf("Aktualizacja: %s • %d spotów", ts_str, n_spots)
      )
    }
  })
}

shinyApp(ui = ui, server = server)
