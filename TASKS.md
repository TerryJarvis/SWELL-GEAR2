# SWELL-GEAR — Plan wykonania aplikacji i lista tasków

**Projekt:** SWELL-GEAR – System Wspomagania Wyboru Spotu i Sprzętu Surfingowego  
**Technologia:** R Shiny (`bslib`, `leaflet`, `plotly`, `DT`, `httr2`, `jsonlite`, `dplyr`, `tidyr`, `lubridate`)  
**Termin oddania (wg specyfikacji):** 14 stycznia 2026  

---

## Mapa zależności i architektura projektu

```text
SWELL-GEAR/
├── app.R                        # Główny plik startowy Shiny (UI + Server + ładowanie modułów)
├── R/
│   ├── 01_api_open_meteo.R      # Pobieranie prognozy z Open-Meteo (httr2, jsonlite)
│   ├── 02_cache_and_data.R      # Cache sesji, tryb offline (.rds), wczytanie spotów i statystyk
│   ├── 03_physics_and_wind.R    # Energia fali, kąt wiatru vs azymut plaży, chłód wiatru
│   ├── 04_topsis_engine.R       # Filtr bezpieczeństwa + algorytm rankingowy TOPSIS (0–100%)
│   ├── 05_gear_advisor.R        # Dobór deski (litraż, typ, stateczniki) i ochrony termicznej
│   ├── 06_plots_and_map.R       # Renderowanie mapy (leaflet) i wykresów (plotly)
│   └── 07_export_report.R       # Generator karty sesji (HTML / CSV)
├── data/
│   ├── spots.csv                # Baza spotów Polska + Europa (HU-01)
│   └── seasonal_stats.rds       # Statystyki wieloletnie 5 lat dla miesięcy 1–12 (HU-04)
├── cache/
│   └── forecast_cache.rds       # Lokalna pamięć podręczna ostatniej prognozy (HU-03)
├── scripts/
│   └── build_seasonal_stats.R   # Skrypt przygotowujący dane historyczne (offline)
└── www/
    └── custom.css               # Dodatkowe style pod motyw bslib
```

---

## Faza 1: Fundamenty projektu i warstwa danych (Priorytet: Wysoki)

### - [x] Task 1.1: Inicjalizacja projektu R Shiny i szkieletu UI
- **Powiązane HU:** Baza pod całą aplikację (`HU-05`, `HU-09`–`HU-14`)
- **Pakiety:** `shiny`, `bslib`
- **Pliki:** `app.R`, `www/custom.css`, struktura folderów `R/`, `data/`, `cache/`, `scripts/`
- **Zakres prac:**
  - Utworzenie struktury katalogów oraz pliku `app.R` ładującego skrypty z folderu `R/`.
  - Zbudowanie responsywnego układu `bslib::page_sidebar()` z zakładkami (`navset_card_tab` lub `page_navbar`): **Mapa i Ranking**, **Analiza 14 dni & Radar Top 3**, **Metodyka i Słowniczek**.
  - Zdefiniowanie spójnej palety kolorów (morski styl dopasowany do specyfikacji, np. granat/turkus).
- **Kryterium ukończenia (DoD):** Aplikacja uruchamia się bez błędów przez `shiny::runApp()`, wyświetla panel boczny i puste zakładki docelowe.

### - [x] Task 1.2: Przygotowanie bazy spotów surfingowych (`spots.csv`)
- **Powiązane HU:** `HU-01` (Priorytet: Wysoki)
- **Pakiety:** `dplyr`, `readr` / `utils::read.csv`
- **Pliki:** `data/spots.csv`
- **Zakres prac:**
  - Zebranie ok. 15–25 popularnych spotów w Polsce (m.in. Półwysep Helski: Chałupy, Władysławowo, Kuźnica, Jastarnia, Jurata, Łeba/Ustka) oraz w Europie (Portugalia: Peniche, Ericeira, Nazaré/Sagres; Francja: Biarritz, Hossegor; Wyspy Kanaryjskie: Famara, El Confital, Las Américas).
  - Zdefiniowanie kolumn: `spot_id`, `name`, `region` (`Polska` / `Europa`), `country`, `lat`, `lon` (**współrzędne na wodzie**, aby Marine API nie zwracało pustych wartości `NA`), `beach_azimuth` (kąt ekspozycji plaży w stronę morza `0–359°`), `bottom_type` (`piaszczyste` / `skaliste` / `rafa`), `min_level` (`Początkujący` / `Średniozaawansowany` / `Zaawansowany`), `optimal_tide`, `crowd_level` (1–10), `wave_description`, `hazards`.
- **Kryterium ukończenia (DoD):** Plik `spots.csv` zawiera kompletne rekordy bez braków `NA`, a współrzędne testowo zwracają dane morskie z Open-Meteo.

### - [x] Task 1.3: Klient Open-Meteo API oraz hybrydowa estymacja dni 8–14
- **Powiązane HU:** `HU-02` (Priorytet: Wysoki)
- **Pakiety:** `httr2`, `jsonlite`, `dplyr`, `tidyr`, `lubridate`
- **Pliki:** `R/01_api_open_meteo.R`
- **Zakres prac:**
  - Napisanie funkcji wykonującej jedno zapytanie zbiorcze (wektor `latitude` i `longitude` wszystkich spotów naraz) do:
    - **Open-Meteo Marine API** (dni 1–7): wysokość fali, okres rozkołysu, kierunek fali, temperatura powierzchni wody (`sea_surface_temperature`).
    - **Open-Meteo Weather Forecast API** (dni 1–14): prędkość i kierunek wiatru na 10 m, temperatura powietrza.
  - Przekształcenie odpowiedzi JSON (`jsonlite`) do ujednoliconej ramki dziennej (agregacja godzinowa na dzienne okna dzienne surfingu, np. 06:00–20:00, za pomocą `lubridate` i `dplyr`).
  - Implementacja hybrydowej estymacji parametrów falowych dla dni 8–14 (wykorzystującej prognozowany wiatr z dni 8–14, kierunek względem otwartego akwenu oraz wygaszanie do statystyk/trendu z dnia 7) z oznaczeniem flagą `is_estimated = TRUE`.
- **Kryterium ukończenia (DoD):** Jedno wywołanie funkcji zwraca kompletną ramkę 14-dniową dla wszystkich spotów z kolumną `data_source` (`marine_forecast` dla 1–7, `hybrid_est` dla 8–14).

### - [x] Task 1.4: Buforowanie sesji i tryb awaryjny pamięci podręcznej offline
- **Powiązane HU:** `HU-03` (Priorytet: Wysoki)
- **Pakiety:** `shiny`, `lubridate`
- **Pliki:** `R/02_cache_and_data.R`, `cache/forecast_cache.rds`
- **Zakres prac:**
  - Buforowanie pobranej ramki w pamięci sesji (`reactiveVal` / środowisko aplikacji z czasem ważności TTL, np. 1 godzina), aby ruchy suwaków nie wysyłały zapytań do sieci.
  - Automatyczny zapis każdej poprawnej odpowiedzi API do pliku `cache/forecast_cache.rds` wraz ze znacznikiem czasu pobrania.
  - Obsługa błędów sieciowych (`tryCatch` + timeout w `httr2`): przy braku internetu lub błędzie HTTP automatyczne wczytanie `cache/forecast_cache.rds` i wyświetlenie komunikatu w UI (np. odznaka „Tryb offline – dane z dnia ...”).
- **Kryterium ukończenia (DoD):** Po odłączeniu internetu aplikacja uruchamia się poprawnie z pliku lokalnego i informuje użytkownika o dacie zapisu bufora.

### - [x] Task 1.5: Baza statystyk wieloletnich (Planer Sezonowy 1–12)
- **Powiązane HU:** `HU-04` (Priorytet: Wysoki)
- **Pakiety:** `httr2`, `jsonlite`, `dplyr`, `tidyr`, `lubridate`
- **Pliki:** `scripts/build_seasonal_stats.R`, `data/seasonal_stats.rds`, `R/02_cache_and_data.R`
- **Zakres prac:**
  - Napisanie skryptu jednorazowego pobierającego dane archiwalne z ostatnich 5 lat (Open-Meteo Marine / Historical Weather API) dla każdego spotu z `spots.csv`.
  - Agregacja miesięczna (`1–12`): mediana i percentyle wysokości fali, okresu rozkołysu, prędkości wiatru, dominującego kierunku wiatru (średnia kołowa), temperatury wody i powietrza.
  - Zapis gotowej tabeli do `data/seasonal_stats.rds` oraz dodanie funkcji zwracającej dane w tym samym schemacie kolumn co prognoza 1–14 dni.
- **Kryterium ukończenia (DoD):** Przełączenie w tryb Planera Sezonowego dla dowolnego miesiąca `1–12` dostarcza komplet metryk w identycznym formacie jak prognoza na żywo.

---

## Faza 2: Profil użytkownika, fizyka surfingu, TOPSIS i sprzęt (Priorytet: Wysoki / Średni)

### - [x] Task 2.1: Konfiguracja profilu surfera i wag kryteriów w panelu bocznym
- **Powiązane HU:** `HU-05` (Priorytet: Wysoki)
- **Pakiety:** `shiny`, `bslib`
- **Pliki:** `app.R` (sekcja `sidebar`)
- **Zakres prac:**
  - Kontrolki profilu: waga surfera w kg (`numericInput` / `sliderInput`, np. 40–120 kg), poziom zaawansowania (`Początkujący`, `Średniozaawansowany`, `Zaawansowany`), wrażliwość na zimno (`Niska`, `Standardowa`, `Wysoka`).
  - Przełącznik trybu danych: `Prognoza 1–14 dni` (z suwakiem wyboru konkretnego dnia) vs `Planer Sezonowy` (z wyborem miesiąca `1–12`).
  - Filtr regionu (`Wszystkie` / `Polska` / `Europa`) oraz 4 suwaki wag kryteriów w skali `1–10`: *Energia fali*, *Wiatr od lądu*, *Mały tłok*, *Komfort termiczny*.
- **Kryterium ukończenia (DoD):** Zmiana dowolnej kontrolki natychmiast aktualizuje reaktywny obiekt profilu i wag bez wywołań sieciowych.

### - [x] Task 2.2: Moduł obliczeń fizycznych (energia fali, relacja wiatru do brzegu, chłód)
- **Powiązane HU:** `HU-01`, `HU-06`, `HU-08` (Priorytet: Wysoki)
- **Pakiety:** `dplyr`
- **Pliki:** `R/03_physics_and_wind.R`
- **Zakres prac:**
  - Obliczanie wskaźnika energii fali (proporcjonalnego do $H^2 \cdot T$, gdzie $H$ to wysokość fali, a $T$ to okres rozkołysu) oraz jego kategoryzacji (słaba / umiarkowana / mocna / ekstremalna).
  - Obliczanie różnicy kątowej pomiędzy kierunkiem wiatru a azymutem ekspozycji plaży (`beach_azimuth`) z klasyfikacją:
    - **Od lądu (offshore)** – wiatr wiejący z lądu w stronę morza (czyste fale),
    - **Boczny (cross-shore)** – wiatr równoległy do linii brzegowej,
    - **Od morza (onshore)** – wiatr wiejący w stronę plaży (fale wzburzone).
  - Obliczanie komfortu termicznego uwzględniającego temperaturę wody, powietrza, efekt chłodzenia wiatrem (*wind chill*) oraz współczynnik wrażliwości na zimno.
- **Kryterium ukończenia (DoD):** Funkcje poprawnie klasyfikują wiatr dla skrajnych kątów (`0°/360°`) i generują wartości liczbowe gotowe dla TOPSIS.

### - [x] Task 2.3: Wielokryterialny silnik rankingowy TOPSIS i filtr bezpieczeństwa
- **Powiązane HU:** `HU-06` (Priorytet: Wysoki)
- **Pakiety:** `dplyr`, `tidyr`
- **Pliki:** `R/04_topsis_engine.R`
- **Zakres prac:**
  - Implementacja twardego filtra bezpieczeństwa przed lub w trakcie rankingu: automatyczne odrzucanie/oznaczanie spotów niebezpiecznych dla wybranego poziomu (np. dno rafowe/skaliste lub zbyt wysoka energia fali dla `Początkującego`).
  - Funkcja `compute_topsis()` realizująca:
    1. Utworzenie macierzy decyzyjnej (4 kryteria: dopasowanie energii fali do poziomu, jakość kierunku wiatru, niski tłok, komfort termiczny),
    2. Normalizację wektorową kryteriów,
    3. Przemnożenie przez znormalizowane wagi użytkownika (z suwaków 1–10),
    4. Wyznaczenie rozwiązania idealnego ($A^+$) i anty-idealnego ($A^-$),
    5. Obliczenie odległości euklidesowych $D^+$, $D^-$ oraz wyniku końcowego $C_i \in [0, 1]$ przeliczonego na **0–100%**.
  - Zwrócenie zarówno wyniku końcowego, jak i znormalizowanych wartości cząstkowych (na potrzeby wykresu radarowego) oraz powodu ewentualnego odrzucenia.
- **Kryterium ukończenia (DoD):** Ranking poprawnie szereguje spoty, reaguje na zmiany wag i bezpiecznie obsługuje sytuację brzegową (np. gdy 0 lub 1 spot przejdzie filtr bezpieczeństwa).

### - [x] Task 2.4: Automatyczny dobór litrażu, typu deski i stateczników
- **Powiązane HU:** `HU-07` (Priorytet: Wysoki)
- **Pakiety:** `dplyr`
- **Pliki:** `R/05_gear_advisor.R`
- **Zakres prac:**
  - Wyznaczanie docelowego litrażu (w litrach) na podstawie wagi użytkownika (kg), poziomu zaawansowania (współczynnik wyporności $\text{L/kg}$) oraz korekty pod energię fali.
  - Wybór optymalnego kształtu deski z 4 klas ze specyfikacji:
    1. *Długa deska* (Longboard / Minimalibu),
    2. *Deska pośrednia* (Mid-length / Funboard),
    3. *Szeroka deska na mniejsze fale* (Fish / Groveler),
    4. *Krótka deska wyczynowa* (Shortboard).
  - Dobór układu stateczników (np. *Single Fin*, *Twin*, *Thruster*, *Quad*) oraz zwięzłe uzasadnienie tekstowe rekomendacji.
- **Kryterium ukończenia (DoD):** Dla każdej kombinacji wagi, poziomu i warunków fali funkcja zwraca spójny litraż, typ deski i układ stateczników.

### - [x] Task 2.5: Rekomendator ochrony termicznej (pianka, akcesoria, wosk)
- **Powiązane HU:** `HU-08` (Priorytet: Średni)
- **Pakiety:** `dplyr`
- **Pliki:** `R/05_gear_advisor.R`
- **Zakres prac:**
  - Logika doboru grubości pianki neoprenowej w pełnym zakresie: od *pianki krótkiej 2 mm* i *3/2 mm* przez *4/3 mm* i *5/4 mm* aż po *zimową piankę 6/5 mm z kapturem* (z uwzględnieniem temperatury wody, powietrza, odczuwalnego chłodu wiatru i wrażliwości użytkownika).
  - Rekomendacja akcesoriów: *buty neoprenowe* (grubość), *rękawice*, *kaptur*.
  - Rekomendacja twardości wosku na podstawie temperatury wody (*Cold*, *Cool*, *Warm*, *Tropical*).
- **Kryterium ukończenia (DoD):** System rozróżnia warunki zimnego Bałtyku od ciepłych wód Wysp Kanaryjskich/Portugalii i proponuje odpowiedni komplet termiczny.

---

## Faza 3: Interaktywna mapa, tabela rankingowa i karta spotu (Priorytet: Wysoki)

### - [x] Task 3.1: Interaktywna mapa spotów z filtrem regionu i wektorami kierunku
- **Powiązane HU:** `HU-09` (Priorytet: Wysoki)
- **Pakiety:** `leaflet`, `shiny`
- **Pliki:** `R/06_plots_and_map.R`, `app.R`
- **Zakres prac:**
  - Renderowanie mapy `leaflet` z pinezkami spotów pokolorowanymi według wyniku rankingu TOPSIS (np. skala czerwony–żółty–zielony + odrzucone na szaro).
  - Automatyczne centrowanie i przybliżanie widoku mapy po zmianie filtra regionu (`Polska` vs `Europa`) z wykorzystaniem `leafletProxy()` i `fitBounds()` / `flyToBounds()`.
  - Wizualizacja kierunku fali, kierunku wiatru oraz orientacji linii brzegowej (np. wektory kierunkowe na mapie lub czytelna kompasowa róża kierunków / strzałki w warstwie wybranego spotu).
- **Kryterium ukończenia (DoD):** Mapa płynnie przybliża wybrany region, kolory pinezek odpowiadają wynikom TOPSIS, a kliknięcie markera wybiera dany spot w aplikacji.

### - [x] Task 3.2: Tabela rankingowa `DT` i dynamiczna karta opisu spotu
- **Powiązane HU:** `HU-10` (Priorytet: Wysoki)
- **Pakiety:** `DT`, `bslib`, `shiny`
- **Pliki:** `R/06_plots_and_map.R`, `app.R`
- **Zakres prac:**
  - Posortowana tabela `DT::datatable()` z wynikiem TOPSIS (%), wysokością i okresem fali, siłą i klasyfikacją wiatru, temperaturą wody oraz statusem bezpieczeństwa.
  - Synchronizacja zaznaczenia: kliknięcie w tabeli zaznacza spot na mapie (i odwrotnie – kliknięcie na mapie ustawia aktywny spot w karcie i tabeli).
  - Dynamiczna karta wybranego spotu (`bslib::card()`): opis charakterystyki fali, rodzaj dna, optymalny pływ, lokalne zagrożenia, szczegóły wiatru/energii oraz pełna rekomendacja sprzętu (`Task 2.4` i `2.5`).
- **Kryterium ukończenia (DoD):** Dwukierunkowa synchronizacja mapa $\leftrightarrow$ tabela działa płynnie, a karta spotu zawsze pokazuje aktualny kontekst i sprzęt dla klikniętej lokalizacji.

---

## Faza 4: Wizualizacje analityczne (`plotly`) (Priorytet: Średni)

### - [x] Task 4.1: Wykres prognozy 14-dniowej na tle średniej wieloletniej
- **Powiązane HU:** `HU-11` (Priorytet: Średni)
- **Pakiety:** `plotly`, `dplyr`, `lubridate`
- **Pliki:** `R/06_plots_and_map.R`, `app.R`
- **Zakres prac:**
  - Wykres interaktywny `plotly` dla aktualnie wybranego spotu prezentujący przebieg: wysokości fali (m), okresu rozkołysu (s) oraz siły wiatru (węzły lub km/h) przez 14 dni.
  - Wyraźne wizualne rozgraniczenie strefy **dni 1–7** (dane morskie Open-Meteo, linia ciągła) od strefy **dni 8–14** (estymacja hybrydowa, np. linia przerywana + zacieniowane tło i pionowa linia podziału).
  - Naniesienie poziomej linii referencyjnej ze średnią/medianą wieloletnią dla bieżącego miesiąca (z `seasonal_stats.rds`).
- **Kryterium ukończenia (DoD):** Wykres wyraźnie odróżnia prognozę od estymacji 8–14 dni, pokazuje linię średniej wieloletniej i posiada czytelne dymki po najechaniu kursorem.

### - [x] Task 4.2: Wykres radarowy porównujący 3 najlepsze spoty
- **Powiązane HU:** `HU-12` (Priorytet: Średni)
- **Pakiety:** `plotly`, `dplyr`
- **Pliki:** `R/06_plots_and_map.R`, `app.R`
- **Zakres prac:**
  - Wykres typu `scatterpolar` w `plotly` nakładający na siebie profile 3 najwyżej ocenionych (dopuszczonych) spotów z rankingu.
  - Cztery osie odpowiadające kryteriom decyzyjnym w ujednoliconej skali `0–100%`: *Jakość / energia fali*, *Wiatr od lądu*, *Mały tłok*, *Komfort termiczny*.
  - Obsługa przypadku, gdy dostępnych jest mniej niż 3 bezpieczne spoty (wyświetlenie tylu, ile przeszło filtr, lub jasny komunikat).
- **Kryterium ukończenia (DoD):** Wykres radarowy dynamicznie aktualizuje się po zmianie suwaków wag, poziomu surfera lub dnia prognozy.

---

## Faza 5: Dokumentacja w aplikacji, eksport i testy (Priorytet: Niski / Jakościowy)

### - [x] Task 5.1: Zakładka „Metodyka i słowniczek pojęć” oraz podpowiedzi UI
- **Powiązane HU:** `HU-13` (Priorytet: Niski)
- **Pakiety:** `bslib`, `shiny`
- **Pliki:** `app.R`
- **Zakres prac:**
  - Dedykowana zakładka zawierająca:
    - Słowniczek pojęć surfingowych (rozkołys/swell, wiatr od lądu/offshore, azymut plaży, litraż deski, rodzaje dna i pływów),
    - Przejrzysty opis wzorów: energia fali, klasyfikacja kąta wiatru oraz kroki algorytmu TOPSIS.
  - Dodanie dymków pomocniczych (`bslib::tooltip()` / `bslib::popover()`) przy suwakach wag, parametrach deski i kolumnach rankingu.
- **Kryterium ukończenia (DoD):** Osoba nietechniczna lub nieznająca surfingu rozumie pojęcia i sposób liczenia oceny na podstawie samej aplikacji.

### - [x] Task 5.2: Generator karty sesji i eksport raportu (HTML / CSV)
- **Powiązane HU:** `HU-14` (Priorytet: Niski)
- **Pakiety:** `shiny`, `htmltools` (lub `rmarkdown`), `utils`
- **Pliki:** `R/07_export_report.R`, `app.R`
- **Zakres prac:**
  - Przyciski `downloadButton` połączone z `downloadHandler` dla aktualnie wybranego spotu i dnia/miesiąca.
  - Eksport **CSV**: zbiór z parametrami spotu, prognozą pogody/falową, oceną TOPSIS i wybranym sprzętem (kodowanie UTF-8 przyjazne dla polskich znaków i Excela).
  - Eksport **HTML**: estetyczna, samodzielna karta wyjazdowa (nazwa spotu, opis fali, zagrożenia, prognoza na dzień sesji, rekomendowana deska + pianka + wosk + akcesoria).
- **Kryterium ukończenia (DoD):** Oba pliki pobierają się z przeglądarki bez błędów, zawierają polskie znaki i odzwierciedlają aktualnie wybrany spot oraz profil surfera.

### - [x] Task 5.3: Testy brzegowe, stabilizacja i weryfikacja prezentacji offline
- **Powiązane HU:** Jakość całości (`HU-01`–`HU-14`)
- **Pakiety:** `testthat` (opcjonalnie do logiki `R/03`–`R/05`)
- **Zakres prac:**
  - Przetestowanie scenariuszy skrajnych: brak internetu (wymuszony tryb offline), bardzo wysokie fale (wszystkie spoty odrzucone dla Początkującego), flauta (`0.0 m`), ekstremalny chłód (zimowy Bałtyk) vs upał (Kanary latem).
  - Weryfikacja responsywności UI i wydajności przy przełączaniu zakładek i dni.
- **Kryterium ukończenia (DoD):** Żaden ze scenariuszy brzegowych nie powoduje błędu Shiny (`red error`), a przejście z trybu online na offline działa bezawaryjnie.
