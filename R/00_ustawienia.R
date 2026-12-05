# =============================================================================
#  Ustawienia wspólne: pakiety, ścieżki, stałe metody i małe narzędzia
#  używane we wszystkich etapach analizy.
# =============================================================================

# ---- Pakiety ----------------------------------------------------------------
# Brakujące pakiety instalujemy automatycznie (lista jak w PAKIETY_R.txt).
POTRZEBNE_PAKIETY <- c("dplyr", "fixest", "ggplot2", "glmnet", "htmltools", "htmlwidgets",
                       "jsonlite", "knitr", "leaflet", "nnet", "plm", "plotly", "ranger",
                       "readxl", "rmarkdown", "sf", "spatialreg", "spdep", "splm", "tidyr",
                       "xgboost", "rstudioapi")
brakujace <- POTRZEBNE_PAKIETY[!vapply(POTRZEBNE_PAKIETY, requireNamespace, logical(1), quietly = TRUE)]
if (length(brakujace) > 0) {
  message("Instaluję brakujące pakiety: ", paste(brakujace, collapse = ", "))
  install.packages(brakujace, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(fixest)
  library(plm)
  library(xgboost)
})

# ---- Ścieżki ----------------------------------------------------------------
# Ścieżki względne: analizę uruchamiamy z folderu projektu (analiza.R robi to sam).
UPLOADS <- "."
OUT     <- file.path(UPLOADS, "outputs")
KEY     <- c("kod_powiatu", "rok")
NTHREAD <- max(1L, parallel::detectCores() - 1L)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- Dane i klasyfikacja ----------------------------------------------------
# Próg rozbieżności bilansu ludności [‰]: powyżej typowych rozbieżności
# (99. percentyl |różnicy| w próbie peryferyjnej jest niższy; wartość podaje raport).
PROG_ARTEFAKTU <- 5
# Klasyfikację peryferyjności liczymy na okresie bazowym, a nie na ostatnim roku:
# klasa z 2024 r. odzwierciedlałaby już skutki depopulacji, którą modelujemy.
LATA_BAZOWE <- 2011:2013
# Miasta wojewódzkie (TERYT powiatu, 4 cyfry): siedziby wojewodów i sejmików.
STOLICE_WOJ <- c("0264", "0461", "0463", "0663", "0861", "0862", "1061",
                 "1261", "1465", "1661", "1863", "2061", "2261", "2469", "2661",
                 "2862", "3064", "3262")

# ---- Predyktory -------------------------------------------------------------
PREDYKTORY <- c(
  doch_wlasne_pc          = "dochody własne pc",
  udzial_wyd_inwest       = "udział wyd. inwest.",
  bezrobocie_rejestrowane = "bezrobocie rejestr.",
  wage_rel                = "płace vs kraj",
  podmioty_1000           = "firmy / 1000 mieszk.",
  kanalizacja_pct         = "kanalizacja %",
  lekarze_10tys           = "lekarze / 10 tys.",
  udzial_65_plus          = "udział 65+",
  gestosc_zaludnienia     = "gęstość zaludn."
)
# Przyrost naturalny i saldo migracji są składnikami zmiany ludności. Nie są
# predyktorami (model nie może wyjaśniać wyniku jego własnymi składnikami),
# służą do wykrywania artefaktów granic i opisu.
PREDYKTORY_DEMOGRAFICZNE <- c(
  przyrost_naturalny_1000 = "przyrost naturalny / 1000",
  saldo_migracji_1000    = "saldo migracji / 1000"
)
PREDYKTORY_PANEL <- PREDYKTORY
PREDYKTORY_STRUKTURALNE <- PREDYKTORY
# Cechy GW-XGBoost: predyktory z t-1, trend roczny i odległość od miasta
# wojewódzkiego ("miasto" pominięte, bo w próbie peryferyjnej jest stałe).
CECHY_GW <- c(names(PREDYKTORY), "odl_stolica_km", "rok")

# ---- Walidacja --------------------------------------------------------------
# Okno strojenia hiperparametrów: przed pierwszym rokiem testowym 2019.
LATA_STROJENIA <- 2017:2018

# ---- XGBoost ----------------------------------------------------------------
XGB_PARAMS <- list(
  objective = "reg:squarederror", eta = 0.05, max_depth = 3,
  subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 1,
  nthread = NTHREAD, seed = 1
)
XGB_NROUNDS <- 200
# Random search: liczba konfiguracji, maksymalna liczba drzew i wczesne
# zatrzymanie, gdy błąd walidacyjny nie spada przez tyle drzew.
XGB_RS_N <- 200
XGB_RS_MAX_ROUNDS <- 2000
XGB_RS_EARLY_STOP <- 150
# Konfiguracje XGBoost w jednym miejscu. Wartości startowe zastępuje strojenie
# (etap_strojenie_xgb); wszystkie funkcje czytają je przez cfg_*().
KONFIG_XGB <- new.env()
KONFIG_XGB$prognoza <- list(
  params = modifyList(XGB_PARAMS, list(
    max_depth = 2, eta = 0.03, subsample = 0.85,
    colsample_bytree = 0.85, objective = "reg:squarederror"
  )),
  nrounds = 250
)
KONFIG_XGB$determinanty <- NULL   # NULL = konfiguracja prognostyczna
KONFIG_XGB$addytywny <- NULL      # NULL = determinanty z drzewami o głębokości 1

# Konfiguracja XGBoost modelu prognostycznego (z opóźnioną zmianą ludności).
cfg_prognoza <- function() KONFIG_XGB$prognoza

# Konfiguracja XGBoost modelu determinantów (bez opóźnionej zmiany ludności).
cfg_det <- function() if (is.null(KONFIG_XGB$determinanty)) KONFIG_XGB$prognoza else KONFIG_XGB$determinanty

# Konfiguracja addytywnego XGBoost (drzewa o głębokości 1), z którego liczymy progi ALE.
cfg_det_add <- function() {
  if (!is.null(KONFIG_XGB$addytywny)) return(KONFIG_XGB$addytywny)
  list(params = modifyList(cfg_det()$params, list(max_depth = 1)), nrounds = cfg_det()$nrounds)
}

# ---- Elastic net i prognoza -------------------------------------------------
# alpha: 0 = ridge, 1 = lasso. Wybór alpha i lambda na średnim RMSE z ostatnich
# ENET_LATA_WALIDACJI lat uczących, z których każdy ma co najmniej
# ENET_MIN_LAT_UCZACYCH lata danych wcześniej.
ENET_ALPHA <- c(0, 0.2, 0.5, 0.8, 1)
ENET_LATA_WALIDACJI <- 3
ENET_MIN_LAT_UCZACYCH <- 2
# Średnią historyczną zmiany ludności liczymy od 2014 r.: wcześniej brak salda
# migracji, więc nie da się wykryć artefaktów zmian granic.
ROK_OD_SR_DEP <- 2014
# Lata startu prognoz "wstecz" do kalibracji przedziałów według horyzontu.
LATA_STARTU_KALIBRACJI <- 2017:2023

# ---- Rysunki ----------------------------------------------------------------
KOLORY_KLAS <- c(peryferyjne = "#b2182b", polperyferyjne = "#f4a582",
                 rdzeniowe = "#4393c3")
NAZWY_KLAS <- c(peryferyjne = "peryferie", polperyferyjne = "półperyferie",
                rdzeniowe = "rdzeń")

# ---- Narzędzia --------------------------------------------------------------
# Pierwiastek błędu średniokwadratowego.
rmse <- function(y, p) sqrt(mean((y - p)^2))

# Średni błąd bezwzględny.
mae <- function(y, p) mean(abs(y - p))

# Dla każdego roku testowego dzieli dane na uczące (lata wcześniejsze) i testowe
# (ten rok) i wywołuje ocen(train, test, rok_test). Lata bez danych pomija.
# To schemat walidacji kroczącej ex ante: model nigdy nie widzi roku, który ocenia.
po_latach_testowych <- function(d, lata_testowe, ocen) {
  wyniki <- lapply(lata_testowe, function(rok_test) {
    train <- d %>% filter(rok < rok_test)
    test <- d %>% filter(rok == rok_test)
    if (nrow(train) == 0 || nrow(test) == 0) return(NULL)
    ocen(train, test, rok_test)
  })
  Filter(Negate(is.null), wyniki)
}

# Walidacja krocząca, gdy ocena jednego roku zwraca tabelę: tabele z lat sklejone.
walidacja_kroczaca <- function(d, lata_testowe, ocen) {
  bind_rows(po_latach_testowych(d, lata_testowe, ocen))
}

# Walidacja krocząca, gdy ocena jednego roku zwraca listę tabel (np. wyniki
# i błędy): każda tabela sklejona osobno z wszystkich lat.
walidacja_kroczaca_lista <- function(d, lata_testowe, ocen) {
  lata <- po_latach_testowych(d, lata_testowe, ocen)
  lapply(setNames(nm = names(lata[[1]])), function(n) bind_rows(lapply(lata, `[[`, n)))
}

# Panelowy test Diebolda-Mariano: czy średnia różnica kwadratów błędów dwóch
# modeli (A - B) różni się od zera. Regresja różnicy na stałą z błędami
# standardowymi klastrowanymi po powiecie; ujemna różnica = model A dokładniejszy.
# lat_lepszy = w ilu latach średnia różnica jest ujemna.
test_dm <- function(dane, roznica) {
  dane$roznica_dm <- roznica
  m <- fixest::feols(roznica_dm ~ 1, data = dane, cluster = ~kod_powiatu)
  data.frame(srednia_roznica = unname(coef(m)[1]), p = unname(fixest::pvalue(m)[1]),
             lat_lepszy = sum(tapply(roznica, dane$rok, mean) < 0))
}

# Zapisuje tabelę do outputs/ jako CSV w UTF-8, bez numerów wierszy.
zapisz <- function(df, plik) {
  write.csv(df, file.path(OUT, plik), row.names = FALSE, fileEncoding = "UTF-8")
}
