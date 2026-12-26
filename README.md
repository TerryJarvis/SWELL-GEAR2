# SWELL-GEAR

Aplikacja R Shiny porównuje 20 spotów surfingowych w Polsce i nad Atlantykiem. Pozwala dobrać sprzęt do profilu, sprawdzić prognozę na 14 dni i porównać warunki w kolejnych miesiącach.

## Uruchomienie

Przetestowano z R 4.6.2 na Windows. Otwórz R w głównym katalogu projektu. Przy pierwszym uruchomieniu zainstaluj brakujące zależności.

```r
packages <- c(
  "shiny", "bslib", "leaflet", "plotly", "DT", "httr2", "jsonlite",
  "dplyr", "tidyr", "lubridate", "htmltools", "htmlwidgets", "tibble"
)
install.packages(setdiff(packages, rownames(installed.packages())),
                 repos = "https://cloud.r-project.org")
shiny::runApp(".", host = "127.0.0.1", launch.browser = TRUE)
```

Na Windows można też otworzyć **uruchom_aplikacje.cmd**. Skrypt szuka programu Rscript w PATH i typowych katalogach instalacji. Dla niestandardowej instalacji ustaw zmienną środowiskową `SWELL_RSCRIPT` na pełną ścieżkę do Rscript.exe. Shiny sam wybiera wolny port. Zakończ pracę skrótem Ctrl+C w oknie serwera.

## Jak korzystać

- **Przegląd** pokazuje lidera rankingu. Po ręcznym wyborze na mapie, w tabeli lub w analizie aplikacja zachowuje wybrany spot przy zmianie daty. Po zmianie regionu wraca do lidera, jeśli dotychczasowy spot znalazł się poza filtrem.
- **Mój profil** zmienia poziom, wagę, wrażliwość na zimno i znaczenie czterech kryteriów. Wynik TOPSIS jest względny i zależy od regionu. Znak × oznacza wykluczenie. Ocenę warunków na miejscu trzeba przeprowadzić niezależnie od wyniku rankingu.
- **Ranking** pozwala szukać także bez polskich znaków. Ikona powiększenia otwiera dodatkowe kolumny. Escape zamyka powiększony widok i okna dialogowe.
- **Analiza** pokazuje prognozę albo roczny przebieg median w trybie sezonowym. Kliknięcie punktu zmienia wybrany dzień lub miesiąc.
- **Karta sesji** pozwala pobrać samodzielny dokument HTML do druku albo dane CSV. Dla wykluczonego spotu eksport podaje powód i pomija rekomendacje sprzętu.

## Dane i praca offline

Aplikacja pobiera prognozy z [Open-Meteo](https://open-meteo.com/). Dni 8–14 wykorzystują szacunki fal. Kolejne udane odświeżenia zapisują się w ignorowanym przez Git pliku `cache/forecast_latest.rds`. Przy awarii aplikacja korzysta z ostatniej kopii lub przykładowego pliku `cache/forecast_cache.rds` z repozytorium i wyświetla datę zapisu. Dane archiwalne mogą być nieaktualne. Planer sezonowy korzysta z lokalnego pliku `data/seasonal_stats.rds`.

Bazowa mapa działa bez dostępu do sieci. Plik `www/land.geojson` zawiera uproszczone granice z [Natural Earth 1:10m](https://www.naturalearthdata.com/downloads/10m-cultural-vectors/10m-admin-0-countries/) w domenie publicznej. Opcjonalna warstwa ulic korzysta z [OpenStreetMap](https://www.openstreetmap.org/copyright). Krój [Manrope](https://github.com/google/fonts/tree/main/ofl/manrope) jest dołączony z [licencją SIL OFL](www/OFL.txt).

## Testy

Uruchom w katalogu projektu. Oba zestawy działają bez pobierania prognozy.

```shell
Rscript --vanilla scripts/run_tests.R
Rscript --vanilla scripts/test_ui.R
```

Pierwszy obejmuje obliczenia, tryb offline, eksport i obiekty widżetów. Drugi sprawdza synchronizację wyboru, filtry, działanie planera bez kopii prognozy oraz spójność eksportu i wykresów.

<details>
<summary>Ilustracja i prompt</summary>

Grafikę [www/swell.webp](www/swell.webp) wygenerowano wbudowanym narzędziem ImageGen. Wszystkie spoty mają tę samą ilustrację. Aktualną wysokość fali odczytasz z prognozy pod nią.

> Use case: illustration-story. A single ultra-wide panoramic 3:1 landscape digital illustration for the background of an elegant surf forecasting app. Full bleed artwork, no graphic design elements or text. Ocean at sunrise, an iconic powerful curling teal wave breaking from the right edge, finely detailed streams of ivory seafoam at the lip, delicate spray scattered in the air; a single small athletic silhouetted adult surfer in a dark wetsuit confidently carving into it on a cream surfboard at x=74%, y=54% of the image. A glowing, flat pale apricot sun with soft peach sky just above the horizon at x=61%, subtle layered headlands, a few loose hand inked gulls, glinting streaks of reflected light on layered rolling water. Left 35% is a quiet dark petrol teal cliff fading to deep navy water with low contrast, to leave negative space for text added later. Center-right is the focus. Rich tonal palette of midnight ink, ocean blue, mint turquoise, white foam and pale warm amber, cinematic lighting. Handcrafted modern screen-printed travel poster, elegant and vivid graphic shapes, fine engraved hatching on the water and light tactile ink grain. Sophisticated, dynamic, clean. Make it feel like premium independent surf journal cover art. Drawn with excellent perspective and scale. Composition must survive a wide crop across the center; keep the surfer, crest and sun in the middle half vertically. No lettering, no typography, no borders, no logos, no UI, no watermark.
</details>
