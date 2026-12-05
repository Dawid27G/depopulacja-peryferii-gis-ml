# =============================================================================
#  Mapa przyszłości regionów: depopulacja powiatów peryferyjnych (GIS + ML)
#  Plik główny: wczytuje etapy analizy z folderu R/ i uruchamia je po kolei.
# -----------------------------------------------------------------------------
#  Wejście:  dataset.xlsx, dataset_demografia_depopulacja.xlsx, dml_panel_ml.csv,
#            korekta_powiaty_jednoimienne_bdl.csv, centroidy_powiatow.csv,
#            powiaty.geojson, powiaty_mapowanie_kodow.csv
#  Wyjście:  outputs/ (tabele CSV, rysunki PNG, dane symulatora JSON)
#  Etapy:    R/01_dane.R          wczytanie, czyszczenie, klasyfikacja peryferyjności
#            R/02_ekonometria.R   pooled OLS, FE, ekonometria przestrzenna
#            R/03_ml.R            XGBoost, porównanie modeli, ważność cech, progi, GW-XGBoost
#            R/04_prognoza.R      elastic net, prognoza do 2030, porównanie klas, typologia
#            R/05_scenariusze.R   scenariusze interwencji i ich istotność
#            R/06_mapy.R          rysunki i mapy
# =============================================================================

# Przełącznik: TRUE = uruchomienie pliku (Rscript, Source, Command+A) liczy całą
# analizę. FALSE = tylko wczytuje funkcje, np. do nauki krok po kroku.
URUCHOM_ANALIZE <- TRUE

# W RStudio ustawiamy folder roboczy na folder z tym plikiem, żeby ścieżki
# względne (dane, R/, outputs/) działały niezależnie od sposobu uruchomienia.
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  sciezka_skryptu <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
  if (nzchar(sciezka_skryptu)) setwd(dirname(sciezka_skryptu))
}

for (plik in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(plik, encoding = "UTF-8")

# Cała analiza: etapy po kolei. Każdy etap dostaje wyniki poprzednich i zwraca
# swoje, więc da się go też uruchomić osobno (np. dane <- etap_dane()).
# W RStudio wszystkie wyniki trafiają na koniec do panelu Environment,
# także wtedy, gdy analiza przerwie się błędem w połowie.
main <- function() {
  if (interactive()) {
    on.exit({
      zmienne <- mget(ls(environment()), envir = environment())
      list2env(zmienne, envir = .GlobalEnv)
      message("Zapisano ", length(zmienne), " zmiennych w środowisku globalnym.")
    }, add = TRUE)
  }
  # Powtarzalność: funkcje losowe ustawiają własne ziarna, a XGBoost i ranger
  # dostają seed w parametrach. Na innym procesorze lub innej wersji xgboost
  # wyniki drzew mogą się minimalnie różnić (inne zaokrąglenia).
  set.seed(2026)
  dane <- etap_dane()
  etap_strojenie_xgb(dane)
  ekonometria <- etap_ekonometria(dane)
  ml <- etap_ml(dane)
  prognoza <- etap_prognoza(dane, ml)
  scenariusze <- etap_scenariusze(dane)
  etap_mapy(dane, prognoza, scenariusze)
  klasy <- etap_porownanie_klas(dane)
  przestrzenna <- etap_ekonometria_przestrzenna(dane)
  nieliniowosci <- etap_nieliniowosci_i_walidacja(dane)
  typologia <- etap_typologia(dane, klasy)
}

if (URUCHOM_ANALIZE) main()
