site_header <- function() {
  tags$header(class = "topbar",
    div(class = "frame header-row",
      div(class = "wordmark", tags$img(src = "mark.svg", alt = ""), span("SWELL", tags$b("-GEAR"))),
      tags$nav("aria-label" = "Główne widoki",
        radioButtons("main_tabs", "Widok", inline = TRUE, selected = "tab_map_ranking",
          choiceNames = list(
            span(sg_icon("compass"), "Przegląd"),
            span(sg_icon("graph"), "Analiza"),
            span(sg_icon("book"), "Poradnik")),
          choiceValues = list("tab_map_ranking", "tab_analysis", "tab_methodology"))),
      div(class = "tools",
        uiOutput("data_status_banner", inline = TRUE, role = "status"),
        actionButton("refresh_forecast", NULL, icon = sg_icon("refresh"),
                     "aria-label" = "Odśwież prognozę", title = "Odśwież prognozę", class = "icon-button"),
        span(class = "divider"),
        tags$button(type = "button", class = "icon-button", id = "sgThemeToggleBtn",
                    title = "Zmień motyw", "aria-label" = "Tryb ciemny", "aria-pressed" = "false",
                    sg_icon("moon"), sg_icon("sun")))))
}

overview_page <- function() {
  div(class = "dashboard",
    tags$section(class = "panel overview", "aria-label" = "Wybrany spot",
      uiOutput("spot_card", "aria-live" = "polite")),
    tags$section(class = "panel leaderboard",
      div(class = "panel-top",
          tags$h2("Ranking spotów", uiOutput("spot_count", inline = TRUE)),
          div(class = "search-tools",
              div(class = "search-bar", sg_icon("search"),
                  tags$input(id = "search", type = "search", placeholder = "Szukaj", "aria-label" = "Szukaj spotu lub kraju")),
              icon_button("expand_ranking", "expand", "Porównaj wszystkie parametry", "aria-pressed" = "false"))),
      DT::DTOutput("ranking_table"),
      div(class = "rank-controls",
          span(id = "rank_range", role = "status"),
          div(class = "pager", icon_button("prev_page", "left", "Poprzednia strona"),
              span(id = "rank_pages"), icon_button("next_page", "right", "Następna strona")))),
    tags$section(class = "panel map-panel", id = "map_panel",
      div(class = "panel-top", tags$h2(sg_icon("map"), "Mapa spotów"),
          icon_button("expand_map", "expand", "Powiększ mapę", "aria-pressed" = "false")),
      leafletOutput("spot_map", height = "428px")),
    tags$section(class = "panel gear-panel",
      div(class = "panel-top", tags$h2(sg_icon("board"), "Twój sprzęt"),
          tags$button(type = "button", class = "link-button", "data-open" = "session_files",
                      sg_icon("download"), "Karta sesji")),
      uiOutput("gear_card"))
  )
}

analysis_page <- function() {
  div(class = "dashboard graph-layout",
    tags$section(class = "panel",
      div(class = "panel-top", tags$h2(sg_icon("graph"),
        conditionalPanel("input.data_mode === 'forecast'", "Prognoza na 14 dni"),
        conditionalPanel("input.data_mode === 'seasonal'", "Warunki w ciągu roku")),
        picker("analysis_spot_id", "Spot do analizy", character(0))),
      tags$p(class = "note", "Wybierz punkt na wykresie, aby zmienić okres w całym przeglądzie."),
      plotlyOutput("forecast_14d_plot", height = "520px")),
    tags$section(class = "panel",
      div(class = "panel-top", tags$h2(sg_icon("trophy"), "Najlepsze spoty")),
      tags$p(class = "note", "Porównanie maksymalnie trzech spotów. Im dalej od środka, tym lepszy wynik."),
      plotlyOutput("top3_radar_plot", height = "460px")))
}

guide_page <- function() {
  term <- function(name, description) tagList(tags$dt(name), tags$dd(description))
  div(class = "guide",
    tags$section(class = "panel",
      tags$h2(sg_icon("trophy"), "Jak czytać ranking?"),
      tags$p("Wynik pokazuje, jak dobrze spot odpowiada Twoim preferencjom na tle pozostałych miejsc w wybranym regionie. Zmiana regionu może zmienić oceny."),
      tags$ol(
        tags$li(tags$b("Poziom. "), "Wykluczamy spoty przekraczające limity wysokości i energii fali lub wymagające wyższego poziomu. Dla początkujących wykluczamy też rafy i skały."),
        tags$li(tags$b("Cztery kryteria. "), "Oceniamy dopasowanie energii fali do poziomu, wiatr, tłok i komfort termiczny."),
        tags$li(tags$b("Normalizacja. "), "Dzielimy każdą wartość przez pierwiastek z sumy kwadratów wartości w danym kryterium."),
        tags$li(tags$b("Wagi. "), "Wyniki mnożymy przez wagi z profilu. Z najlepszych i najgorszych wartości tworzymy dwa wzorce."),
        tags$li(tags$b("Ocena TOPSIS. "), "Mierzymy odległości od najlepszego (D+) i najgorszego (D−) wzorca. Wynik to D− / (D+ + D−) × 100%. Gdy pozostaje jeden spot, podajemy średnią ważoną.")),
      div(class = "caution", sg_icon("warn"), "Nawet wysoka ocena nie gwarantuje bezpieczeństwa. Sprawdź aktualne warunki i ostrzeżenia na miejscu.")),
    tags$section(class = "panel",
      tags$h2(sg_icon("wind"), "Kierunek wiatru"),
      tags$p("Sprawdź, jak zmienia się wiatr względem plaży otwartej na zachód (270°)."),
      div(class = "simulator",
        HTML("<svg id='sgDemoWindSvg' viewBox='0 0 180 180' aria-hidden='true'></svg>"),
        div(tags$b(id = "sgDemoWindBadge"),
            tags$label("for" = "sgDemoWindSlider", "Wiatr z kierunku ", span(id = "sgDemoWindDeg")),
            tags$input(type = "range", id = "sgDemoWindSlider", min = "0", max = "359", value = "90"),
            div(id = "sgDemoWindDesc"))),
      tags$h3("Jak powstaje prognoza?"),
      tags$p("Uśredniamy dane Open-Meteo z godzin 6–20 czasu polskiego. Przez pierwsze 7 dni korzystamy z prognozy morskiej. Dla dni 8–14 szacujemy fale na podstawie wiatru i ostatnich dostępnych danych morskich."),
      tags$p("Planer sezonowy pokazuje typowe warunki dla miesiąca na podstawie median z pięciu lat. Przydaje się przy planowaniu wyjazdu z wyprzedzeniem.")),
    tags$section(class = "panel",
      tags$h2(sg_icon("book"), "Słownik surfera"),
      tags$dl(
        term("Swell, czyli rozkołys", "Fale, które powstały daleko od brzegu i dotarły do spotu."),
        term("Okres i energia fali", "Okres T to czas między grzbietami fal. Wskaźnik energii H² × T rośnie wraz z wysokością H i okresem."),
        term("Azymut plaży", "Kierunek od brzegu w stronę morza mierzony od północy zgodnie z ruchem wskazówek zegara."),
        term("Dno i pływ", "Dno może być piaszczyste, skaliste lub rafowe. Poziom wody zmienia się z przypływem i odpływem. Optymalny pływ opisuje spot, nie wskazuje aktualnej godziny przypływu."),
        term("Litraż", "Objętość deski wpływa na wyporność. Za punkt wyjścia przyjmujemy 0,90, 0,56 lub 0,39 l/kg, odpowiednio dla poziomu początkującego, średniego i zaawansowanego. Wynik korygujemy o energię fali."))),
    tags$section(class = "panel",
      tags$h2(sg_icon("temp"), "Dobór pianki i wosku"),
      tags$p("Temperatura efektywna uwzględnia temperaturę wody (70%), odczuwalną temperaturę powietrza (30%) oraz wrażliwość na zimno."),
      tags$table(tags$thead(tags$tr(tags$th("Temp. efektywna"), tags$th("Ochrona"))),
        tags$tbody(lapply(list(c("≥ 23,5°C", "Koszulka UV"), c("20,5–23,4°C", "Krótka pianka 2 mm"),
          c("17,5–20,4°C", "Długa pianka 3/2 mm"), c("14–17,4°C", "Długa pianka 4/3 mm"),
          c("10–13,9°C", "Długa pianka 5/4 mm"), c("< 10°C", "Pianka 6/5 mm z kapturem")),
          function(x) tags$tr(tags$td(x[1]), tags$td(x[2]))))),
      tags$p("Wosk dobieramy do temperatury samej wody. Poniżej 14°C stosujemy Cold z bazą. Od 14°C wybieramy Cool, od 19°C Warm, a od 24°C Tropical.")))
}

session_dialogs <- function() {
  tagList(
    tags$dialog(id = "details", "aria-labelledby" = "details_title",
      icon_button("close_details", "cross", "Zamknij szczegóły", "data-close" = ""),
      uiOutput("details_content"),
      div(class = "dialog-actions",
          tags$button(type = "button", class = "link-button", "data-analysis" = "", "Analiza", sg_icon("arrow")),
          tags$button(type = "button", class = "primary", "data-open" = "session_files", sg_icon("download"), "Pobierz kartę"))),
    tags$dialog(id = "session_files", "aria-labelledby" = "exports_title",
      icon_button("close_exports", "cross", "Zamknij pobieranie", "data-close" = ""),
      tags$h2(id = "exports_title", "Karta sesji"),
      uiOutput("export_context"),
      downloadButton("download_html", label = "Pobierz kartę HTML", class = "primary"),
      downloadButton("download_csv", label = "Pobierz dane CSV", class = "secondary")))
}
