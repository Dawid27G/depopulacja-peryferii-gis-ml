# Depopulacja powiatów peryferyjnych: GIS + ML
# Części pliku: Ctrl+Shift+O

# TRUE = cała analiza, FALSE = tylko funkcje
URUCHOM_ANALIZE <- TRUE

# 0. USTAWIENIA --------------------------------------------------------------

# ---- Pakiety ----------------------------------------------------------------
POTRZEBNE_PAKIETY <- c("dplyr", "fixest", "ggplot2", "glmnet", "htmltools", "htmlwidgets",
                       "jsonlite", "knitr", "leaflet", "nnet", "plm", "plotly", "ranger",
                       "readxl", "rmarkdown", "sf", "spatialreg", "spdep", "splm", "tidyr",
                       "xgboost")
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
UPLOADS <- "."
OUT     <- file.path(UPLOADS, "outputs")
KEY     <- c("kod_powiatu", "rok")
NTHREAD <- max(1L, parallel::detectCores() - 1L)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- Dane i klasyfikacja ----------------------------------------------------
# próg artefaktu granic [‰]
PROG_ARTEFAKTU <- 5
# lata bazowe klasyfikacji
LATA_BAZOWE <- 2011:2013
# miasta wojewódzkie (TERYT)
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
# składniki bilansu ludności (nie predyktory)
PREDYKTORY_DEMOGRAFICZNE <- c(
  przyrost_naturalny_1000 = "przyrost naturalny / 1000",
  saldo_migracji_1000    = "saldo migracji / 1000"
)
PREDYKTORY_PANEL <- PREDYKTORY
# cechy GW-XGBoost
CECHY_GW <- c(names(PREDYKTORY), "odl_stolica_km", "rok")

# ---- Walidacja --------------------------------------------------------------
LATA_STROJENIA <- 2017:2018

# ---- XGBoost ----------------------------------------------------------------
XGB_PARAMS <- list(
  objective = "reg:squarederror", eta = 0.05, max_depth = 3,
  subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 1,
  nthread = NTHREAD, seed = 1
)
XGB_NROUNDS <- 200
# random search
XGB_RS_N <- 200
XGB_RS_MAX_ROUNDS <- 2000
XGB_RS_EARLY_STOP <- 150
# konfiguracje XGBoost (nadpisuje strojenie)
KONFIG_XGB <- new.env()
KONFIG_XGB$prognoza <- list(
  params = modifyList(XGB_PARAMS, list(
    max_depth = 2, eta = 0.03, subsample = 0.85,
    colsample_bytree = 0.85, objective = "reg:squarederror"
  )),
  nrounds = 250
)
KONFIG_XGB$determinanty <- NULL
KONFIG_XGB$addytywny <- NULL

# konfiguracja XGBoost: prognoza
cfg_prognoza <- function() KONFIG_XGB$prognoza

# konfiguracja XGBoost: determinanty
cfg_det <- function() if (is.null(KONFIG_XGB$determinanty)) KONFIG_XGB$prognoza else KONFIG_XGB$determinanty

# konfiguracja XGBoost: model addytywny
cfg_det_add <- function() {
  if (!is.null(KONFIG_XGB$addytywny)) return(KONFIG_XGB$addytywny)
  list(params = modifyList(cfg_det()$params, list(max_depth = 1)), nrounds = cfg_det()$nrounds)
}

# ---- Elastic net i prognoza -------------------------------------------------
ENET_ALPHA <- c(0, 0.2, 0.5, 0.8, 1)
ENET_LATA_WALIDACJI <- 3
ENET_MIN_LAT_UCZACYCH <- 2
# średnia historyczna od 2014 (brak salda migracji wcześniej)
ROK_OD_SR_DEP <- 2014
# lata startu kalibracji przedziałów
LATA_STARTU_KALIBRACJI <- 2017:2023

# ---- Rysunki ----------------------------------------------------------------
KOLORY_KLAS <- c(peryferyjne = "#b2182b", polperyferyjne = "#f4a582",
                 rdzeniowe = "#4393c3")
NAZWY_KLAS <- c(peryferyjne = "peryferie", polperyferyjne = "półperyferie",
                rdzeniowe = "rdzeń")

# ---- Narzędzia --------------------------------------------------------------
# RMSE
rmse <- function(y, p) sqrt(mean((y - p)^2))

# MAE
mae <- function(y, p) mean(abs(y - p))

# podział na lata uczące i testowe
po_latach_testowych <- function(d, lata_testowe, ocen) {
  wyniki <- lapply(lata_testowe, function(rok_test) {
    train <- d %>% filter(rok < rok_test)
    test <- d %>% filter(rok == rok_test)
    if (nrow(train) == 0 || nrow(test) == 0) return(NULL)
    ocen(train, test, rok_test)
  })
  Filter(Negate(is.null), wyniki)
}

# walidacja krocząca
walidacja_kroczaca <- function(d, lata_testowe, ocen) {
  bind_rows(po_latach_testowych(d, lata_testowe, ocen))
}

# walidacja krocząca (kilka tabel)
walidacja_kroczaca_lista <- function(d, lata_testowe, ocen) {
  lata <- po_latach_testowych(d, lata_testowe, ocen)
  lapply(setNames(nm = names(lata[[1]])), function(n) bind_rows(lapply(lata, `[[`, n)))
}

# test Diebolda-Mariano
test_dm <- function(dane, roznica) {
  dane$roznica_dm <- roznica
  m <- fixest::feols(roznica_dm ~ 1, data = dane, cluster = ~kod_powiatu)
  data.frame(srednia_roznica = unname(coef(m)[1]), p = unname(fixest::pvalue(m)[1]),
             lat_lepszy = sum(tapply(roznica, dane$rok, mean) < 0))
}

# zapis CSV do outputs/
zapisz <- function(df, plik) {
  write.csv(df, file.path(OUT, plik), row.names = FALSE, fileEncoding = "UTF-8")
}

# 1. DANE --------------------------------------------------------------------

# wczytanie i czyszczenie danych
wczytaj_i_oczysc <- function(korekta_jednoimiennych = TRUE) {
  eko  <- read_excel(file.path(UPLOADS, "dataset.xlsx")) %>%
    mutate(kod_powiatu = trimws(as.character(kod_powiatu)))
  demo <- read_excel(file.path(UPLOADS, "dataset_demografia_depopulacja.xlsx")) %>%
    mutate(kod_powiatu = trimws(as.character(kod_powiatu)))

  czyste <- eko %>%
    group_by(across(all_of(KEY))) %>%
    summarise(
      across(where(is.numeric) & !any_of(c("powiat", "miasto_na_prawach")),
             ~ {
               x <- .x[is.finite(.x)]
               if (length(x) == 0) NA_real_ else median(x)
             }),
      powiat            = first(powiat),
      miasto_na_prawach = first(miasto_na_prawach),
      .groups = "drop"
    )

  if (korekta_jednoimiennych) czyste <- popraw_powiaty_jednoimienne(eko, czyste)

  demo <- demo %>% select(-any_of(c("powiat", "miasto_na_prawach")))
  panel <- left_join(czyste, demo, by = KEY)
  panel %>%
    mutate(
      across(where(is.numeric), ~ replace(.x, !is.finite(.x), NA_real_)),
      ludnosc_tys = if_else(ludnosc_tys > 0, ludnosc_tys, NA_real_),
      kanalizacja_pct = if_else(
        !is.na(kanalizacja_pct) &
          kanalizacja_pct >= 0 &
          kanalizacja_pct <= 100,
        kanalizacja_pct, NA_real_),
      gestosc_zaludnienia = if_else(
        gestosc_zaludnienia >= 0, gestosc_zaludnienia, NA_real_),
      lekarze_10tys = if_else(lekarze_10tys >= 0, lekarze_10tys, NA_real_),
      bezrobocie_rejestrowane = if_else(
        bezrobocie_rejestrowane >= 0, bezrobocie_rejestrowane, NA_real_)
    )
}

# korekta powiatów jednoimiennych (BDL)
popraw_powiaty_jednoimienne <- function(eko, czyste) {
  plik <- file.path(UPLOADS, "korekta_powiaty_jednoimienne_bdl.csv")
  if (!file.exists(plik)) {
    warning("Brak pliku korekta_powiaty_jednoimienne_bdl.csv: dane 20 powiatów ",
            "jednoimiennych pozostają uśrednione.")
    return(czyste)
  }
  gus <- read.csv(plik, colClasses = c(kod_powiatu = "character"))
  regon <- "podmioty_gospodarki_narodowej_wpisane_do_rejestru_regon_razem"
  wage  <- "wynagrodzenie_brutto_relacja_do_sredniej_krajowej.x"
  wersje <- function(x) sort(unique(x[is.finite(x)]))
  najblizsza <- function(x, ref) {
    w <- wersje(x)
    if (length(w) == 0 || is.na(ref)) return(NA_real_)
    w[which.min(abs(w - ref))]
  }

  pop <- eko %>%
    filter(kod_powiatu %in% gus$kod_powiatu) %>%
    group_by(kod_powiatu, rok, powiat) %>%
    summarise(
      bez_ok   = najblizsza(bezrobocie_rejestrowane,
                            gus$bezrobocie_rejestrowane[gus$kod_powiatu == first(kod_powiatu) &
                                                          gus$rok == first(rok)][1]),
      wage_ok  = najblizsza(.data[[wage]],
                            gus$wynagrodzenie_relacja_kraj[gus$kod_powiatu == first(kod_powiatu) &
                                                             gus$rok == first(rok)][1]),
      regon_lo = if (length(wersje(.data[[regon]])) > 0) min(wersje(.data[[regon]])) else NA_real_,
      regon_hi = if (length(wersje(.data[[regon]])) > 0) max(wersje(.data[[regon]])) else NA_real_,
      ludnosc  = median(ludnosc, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(gus %>% select(kod_powiatu, rok, podmioty_regon_10tys), by = KEY) %>%
    mutate(regon_gus = podmioty_regon_10tys * ludnosc / 1e4) %>%
    group_by(powiat, rok) %>%
    mutate(regon_ok = ifelse(regon_gus == max(regon_gus), regon_hi, regon_lo)) %>%
    ungroup()

  sprawdz <- eko %>% filter(kod_powiatu %in% gus$kod_powiatu) %>%
    distinct(kod_powiatu, rok) %>% left_join(gus, by = KEY) %>% left_join(pop, by = KEY)
  odch <- max(abs(sprawdz$bez_ok - sprawdz$bezrobocie_rejestrowane),
              abs(sprawdz$wage_ok - sprawdz$wynagrodzenie_relacja_kraj), na.rm = TRUE)
  if (odch > 0.051) warning("Korekta powiatów jednoimiennych: wartości z GUS nie pasują ",
                            "do żadnej wersji (max odchylenie ", round(odch, 2), ").")

  out <- czyste %>%
    left_join(pop %>% select(kod_powiatu, rok, bez_ok, wage_ok, regon_ok), by = KEY) %>%
    mutate(
      bezrobocie_rejestrowane = ifelse(is.na(bez_ok), bezrobocie_rejestrowane, bez_ok),
      !!wage  := ifelse(is.na(wage_ok), .data[[wage]], wage_ok),
      !!regon := ifelse(is.na(regon_ok), .data[[regon]], regon_ok)
    ) %>%
    select(-bez_ok, -wage_ok, -regon_ok)
  message("Poprawiono dane rynku pracy, płac i REGON dla ",
          n_distinct(pop$kod_powiatu), " powiatów jednoimiennych (BDL GUS).")
  out
}

# wpływ korekty na klasyfikację
wplyw_korekty_na_klasy <- function(klasy, coords) {
  panel_bez <- wzbogac_panel_ml(dodaj_zmienne(suppressMessages(
    wczytaj_i_oczysc(korekta_jednoimiennych = FALSE))))
  if (!is.null(coords)) {
    panel_bez <- left_join(panel_bez, odleglosc_od_stolic(coords), by = "kod_powiatu")
  }
  klasy_bez <- sklasyfikuj_peryferyjnosc(panel_bez)
  por <- inner_join(klasy %>% select(kod_powiatu, klasa),
                    klasy_bez %>% select(kod_powiatu, klasa_bez = klasa), by = "kod_powiatu")
  wynik <- data.frame(
    powiaty = nrow(por),
    zmiana_klasy = sum(por$klasa != por$klasa_bez),
    peryferyjne = sum(por$klasa == "peryferyjne"),
    weszly_do_peryferii = sum(por$klasa == "peryferyjne" & por$klasa_bez != "peryferyjne"),
    wyszly_z_peryferii = sum(por$klasa != "peryferyjne" & por$klasa_bez == "peryferyjne"))
  zapisz(wynik, "korekta_wplyw_na_klasy.csv")
  wynik
}

# kontrola jakości zmiennych
raport_jakosci_danych <- function(panel) {
  numeryczne <- names(panel)[vapply(panel, is.numeric, logical(1))]
  podsumowanie <- bind_rows(lapply(numeryczne, function(nm) {
    x <- panel[[nm]]
    med <- median(x, na.rm = TRUE)
    mad_x <- mad(x, constant = 1, na.rm = TRUE)
    out <- is.finite(x) & is.finite(mad_x) & mad_x > 0 &
      abs(x - med) > 6 * mad_x
    data.frame(
      zmienna = nm,
      n = sum(!is.na(x)),
      brakujace = sum(is.na(x)),
      min = suppressWarnings(min(x, na.rm = TRUE)),
      mediana = med,
      max = suppressWarnings(max(x, na.rm = TRUE)),
      skrajne_mad_6 = sum(out),
      stringsAsFactors = FALSE
    )
  }))
  zapisz(podsumowanie, "kontrola_jakosci_zmiennych.csv")
  podsumowanie
}

# przyrost naturalny i saldo migracji
wczytaj_panel_ml <- function() {
  plik <- file.path(UPLOADS, "dml_panel_ml.csv")
  if (!file.exists(plik)) {
    stop("Brak pliku dml_panel_ml.csv z dodatkowymi zmiennymi demograficznymi.")
  }
  read.csv(plik, stringsAsFactors = FALSE, check.names = FALSE) %>%
    transmute(
      kod_powiatu = trimws(as.character(kod_powiatu)),
      rok = as.integer(rok),
      przyrost_naturalny_1000 = as.numeric(przyrost_naturalny_1000),
      saldo_migracji_1000 = as.numeric(saldo_migracji_1000)
    ) %>%
    distinct(kod_powiatu, rok, .keep_all = TRUE)
}

# dołączenie składników bilansu ludności
wzbogac_panel_ml <- function(panel) {
  potrzebne <- names(PREDYKTORY_DEMOGRAFICZNE)
  dodatkowe <- wczytaj_panel_ml()

  for (nm in potrzebne) {
    kandydaci <- c(nm, paste0(nm, ".x"), paste0(nm, ".y"))
    znalezione <- kandydaci[kandydaci %in% names(panel)]
    if (length(znalezione) == 0) next
    if (nm != znalezione[1]) {
      panel[[nm]] <- panel[[znalezione[1]]]
    }
  }

  brakujace <- setdiff(potrzebne, names(panel))
  if (length(brakujace) > 0) {
    panel <- panel %>%
      select(-any_of(c(paste0(brakujace, ".x"), paste0(brakujace, ".y")))) %>%
      left_join(dodatkowe, by = KEY)
  }

  brakujace <- setdiff(potrzebne, names(panel))
  if (length(brakujace) > 0) {
    stop("Brak zmiennych demograficznych w panelu: ",
         paste(brakujace, collapse = ", "))
  }
  panel %>% select(-any_of(c(paste0(potrzebne, ".x"),
                              paste0(potrzebne, ".y"))))
}

# zmienne pochodne i zmienna zależna dep
dodaj_zmienne <- function(df) {
  regon <- "podmioty_gospodarki_narodowej_wpisane_do_rejestru_regon_razem"
  df <- df %>%
    mutate(
      podmioty_1000 = .data[[regon]] / ludnosc_tys,
      wage_rel      = .data[["wynagrodzenie_brutto_relacja_do_sredniej_krajowej.x"]],
      miasto        = as.integer(as.logical(miasto_na_prawach))
    )

  y <- "zmiana_ludnosci_1000"
  sk <- df$przyrost_naturalny_1000 + df$saldo_migracji_1000
  artefakt <- !is.na(sk) & !is.na(df[[y]]) & abs(df[[y]] - sk) > PROG_ARTEFAKTU
  df %>% mutate(
    dep_surowe    = .data[[y]],
    zmiana_granic = artefakt,
    dep           = ifelse(artefakt, sk, .data[[y]])
  )
}

# klasyfikacja peryferyjności (tercyle)
sklasyfikuj_peryferyjnosc <- function(df, lata = LATA_BAZOWE) {
  z    <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
  comp <- c("gestosc_zaludnienia", "wage_rel", "podmioty_1000", "doch_wlasne_pc")

  df %>%
    filter(rok %in% lata) %>%
    group_by(kod_powiatu) %>%
    summarise(across(all_of(comp), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
    mutate(across(all_of(comp), ~ replace(.x, !is.finite(.x), NA_real_)),
           gestosc_zaludnienia = log(gestosc_zaludnienia)) %>%
    mutate(
      indeks_rdzeniowosci = rowMeans(across(all_of(comp), z), na.rm = TRUE),
      klasa = factor(ntile(indeks_rdzeniowosci, 3),
                     labels = c("peryferyjne", "polperyferyjne", "rdzeniowe"))
    ) %>%
    select(kod_powiatu, klasa, indeks_rdzeniowosci)
}

# centroidy powiatów [km]
wczytaj_wspolrzedne <- function() {
  plik <- file.path(UPLOADS, "centroidy_powiatow.csv")
  if (!file.exists(plik)) return(NULL)
  w <- read.csv(plik, stringsAsFactors = FALSE)
  lat0 <- mean(w$lat) * pi / 180
  data.frame(kod = as.character(w$kod_powiatu),
             lon = w$lon,
             lat = w$lat,
             x   = w$lon * cos(lat0) * 111.32,
             y   = w$lat * 110.57)
}

# odległość od miasta wojewódzkiego
odleglosc_od_stolic <- function(coords) {
  mapowanie <- read.csv(file.path(UPLOADS, "powiaty_mapowanie_kodow.csv"),
                        colClasses = "character", fileEncoding = "UTF-8")
  mapowanie$JPT_KOD_JE <- sprintf("%04d", as.integer(mapowanie$JPT_KOD_JE))
  kody_stolic <- mapowanie$kod_powiatu[mapowanie$JPT_KOD_JE %in% STOLICE_WOJ]
  stolice <- coords[coords$kod %in% kody_stolic, ]
  if (nrow(stolice) < 15) {
    stop("Nie znaleziono centroidów miast wojewódzkich (", nrow(stolice), ").")
  }
  D <- outer(coords$x, stolice$x, "-")^2 + outer(coords$y, stolice$y, "-")^2
  data.frame(kod_powiatu = coords$kod,
             odl_stolica_km = sqrt(apply(D, 1, min)))
}

# cechy stałe w czasie
cechy_statyczne <- function(d) intersect("odl_stolica_km", names(d))

# nazwy powiatów
dolacz_nazwy_powiatow <- function(ranking) {
  plik <- file.path(UPLOADS, "powiaty_mapowanie_kodow.csv")
  if (!file.exists(plik)) {
    stop("Brak pliku powiaty_mapowanie_kodow.csv.")
  }
  mapowanie <- read.csv(
    plik, stringsAsFactors = FALSE, check.names = FALSE,
    fileEncoding = "UTF-8"
  ) %>%
    transmute(
      kod_powiatu = trimws(as.character(kod_powiatu)),
      nazwa_powiatu = trimws(as.character(`JPT_NAZWA_`))
    ) %>%
    filter(nzchar(kod_powiatu), nzchar(nazwa_powiatu)) %>%
    distinct(kod_powiatu, .keep_all = TRUE)

  ranking %>%
    left_join(mapowanie, by = "kod_powiatu") %>%
    mutate(
      nazwa_powiatu = if_else(
        is.na(nazwa_powiatu) | !nzchar(nazwa_powiatu),
        paste0("kod ", kod_powiatu),
        nazwa_powiatu
      )
    ) %>%
    select(ranking_ryzyka, kod_powiatu, nazwa_powiatu, everything())
}

# granice powiatów
wczytaj_granice <- function() {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Mapy wymagają pakietu 'sf': install.packages('sf').")
  }
  mapowanie <- read.csv(file.path(UPLOADS, "powiaty_mapowanie_kodow.csv"),
                        colClasses = "character", fileEncoding = "UTF-8") %>%
    transmute(JPT_KOD_JE = sprintf("%04d", as.integer(JPT_KOD_JE)),
              kod_powiatu = trimws(kod_powiatu))
  g <- sf::st_read(file.path(UPLOADS, "powiaty.geojson"), quiet = TRUE)
  g$JPT_KOD_JE <- sprintf("%04d", as.integer(g$JPT_KOD_JE))
  g <- merge(g, mapowanie, by = "JPT_KOD_JE", all.x = TRUE)
  g$nazwa <- g$JPT_NAZWA_
  sf::st_make_valid(g)
}

# audyt pokrycia źródeł
audyt_pokrycia_zrodel <- function() {
  eko <- read_excel(file.path(UPLOADS, "dataset.xlsx")) %>%
    transmute(kod_powiatu = trimws(as.character(kod_powiatu)),
              rok = as.integer(rok))
  demo <- read_excel(file.path(UPLOADS, "dataset_demografia_depopulacja.xlsx")) %>%
    transmute(kod_powiatu = trimws(as.character(kod_powiatu)),
              rok = as.integer(rok))
  ml <- wczytaj_panel_ml()

  klucze_eko <- distinct(eko)
  klucze_demo <- distinct(demo)
  klucze_ml <- select(ml, all_of(KEY))
  wszystkie <- full_join(
    distinct(klucze_eko, across(all_of(KEY)), obecne_eko = TRUE),
    distinct(klucze_demo, across(all_of(KEY)), obecne_demo = TRUE),
    by = KEY
  ) %>%
    full_join(
      distinct(klucze_ml, across(all_of(KEY)), obecne_ml = TRUE),
      by = KEY
    ) %>%
    mutate(across(starts_with("obecne_"), ~ replace_na(.x, FALSE)),
           status = case_when(
             !obecne_eko & obecne_demo ~ "tylko_demografia",
             obecne_eko & !obecne_demo ~ "tylko_ekonomia",
             obecne_eko & obecne_demo & !obecne_ml ~ "brak_w_panelu_ml",
             TRUE ~ "wspolny_klucz"
           ))

  podsumowanie <- bind_rows(
    data.frame(zrodlo = "dataset.xlsx",
               wiersze = nrow(eko),
               unikalne_klucze = nrow(klucze_eko),
               duplikaty_klucza = nrow(eko) - nrow(klucze_eko)),
    data.frame(zrodlo = "dataset_demografia_depopulacja.xlsx",
               wiersze = nrow(demo),
               unikalne_klucze = nrow(klucze_demo),
               duplikaty_klucza = nrow(demo) - nrow(klucze_demo)),
    data.frame(zrodlo = "dml_panel_ml.csv",
               wiersze = nrow(ml),
               unikalne_klucze = nrow(klucze_ml),
               duplikaty_klucza = nrow(ml) - nrow(klucze_ml))
  )
  zapisz(podsumowanie, "audyt_pokrycia_zrodel.csv")
  zapisz(filter(wszystkie, status != "wspolny_klucz"), "brakujace_klucze_zrodel.csv")
  invisible(podsumowanie)
}

# zakresy zbiorów danych
raportuj_zakresy_modeli <- function(panel, d, d_panel) {
  data.frame(
    zbior = c("panel_clean", "regresja_FE", "modele_panelowe_XGBoost"),
    obserwacje = c(nrow(panel), nrow(d), nrow(d_panel)),
    powiaty = c(n_distinct(panel$kod_powiatu),
                n_distinct(d$kod_powiatu),
                n_distinct(d_panel$kod_powiatu)),
    rok_min = c(min(panel$rok), min(d$rok), min(d_panel$rok)),
    rok_max = c(max(panel$rok), max(d$rok), max(d_panel$rok)),
    uwaga = c(
      "Po agregacji duplikatów; bez imputacji.",
      "Complete-case dla zmiennych regresji; główny wynik.",
      "Complete-case po utworzeniu opóźnień; pierwsze dwa lata odpadają."
    )
  ) %>%
    zapisz("zakresy_modeli.csv")
}

# ETAP: dane
etap_dane <- function() {
  panel <- wzbogac_panel_ml(dodaj_zmienne(wczytaj_i_oczysc()))
  coords <- wczytaj_wspolrzedne()
  if (!is.null(coords)) {
    panel <- left_join(panel, odleglosc_od_stolic(coords), by = "kod_powiatu")
  }
  klasy <- sklasyfikuj_peryferyjnosc(panel)
  wplyw_korekty_na_klasy(klasy, coords)
  zapisz(klasy, "klasy_peryferyjnosci.csv")
  panel_all <- left_join(panel, klasy, by = "kod_powiatu") %>% filter(rok >= 2011)
  panel <- panel_all %>% filter(klasa == "peryferyjne") %>% droplevels()
  granice <- wczytaj_granice()
  audyt_pokrycia_zrodel()
  raport_jakosci_danych(panel)
  wykresy_artefaktow(panel)
  zapisz(panel, "panel_clean.csv")
  m <- przygotuj_macierz(panel)
  raportuj_zakresy_modeli(panel, m$d, przygotuj_dane_xgb_panel(panel, coords = NULL)$d)
  analiza_wrazliwosci_lekarze(panel)
  list(panel = panel, panel_all = panel_all, coords = coords, klasy = klasy,
       granice = granice, d = m$d, zpreds = m$zpreds)
}

# 2. EKONOMETRIA -------------------------------------------------------------

# macierz regresji (t-1, standaryzacja)
przygotuj_macierz <- function(df) {
  d <- df %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(gestosc_zaludnienia = log(gestosc_zaludnienia),
           across(all_of(names(PREDYKTORY_PANEL)), ~ dplyr::lag(.x, 1))) %>%
    ungroup() %>%
    select(all_of(c(names(PREDYKTORY_PANEL), "dep", "kod_powiatu", "rok", "miasto"))) %>%
    drop_na()
  for (nm in names(PREDYKTORY_PANEL)) d[[paste0(nm, "_z")]] <- as.numeric(scale(d[[nm]]))
  list(d = d, zpreds = paste0(names(PREDYKTORY_PANEL), "_z"))
}

# pooled OLS
regresja_laczna <- function(d, zpreds) {
  rhs <- if (n_distinct(d$miasto) > 1) c(zpreds, "miasto") else zpreds
  f <- as.formula(paste("dep ~", paste(rhs, collapse = " + "), "| rok"))
  feols(f, data = d, cluster = ~kod_powiatu)
}

# panel FE + test Hausmana
modele_panelowe <- function(d, zpreds) {
  rhs <- paste(zpreds, collapse = " + ")

  fe <- feols(as.formula(paste("dep ~", rhs, "| kod_powiatu + rok")),
              data = d, cluster = ~kod_powiatu)

  pd   <- pdata.frame(as.data.frame(d), index = c("kod_powiatu", "rok"))
  f_pl <- as.formula(paste("dep ~", rhs, "+ factor(rok)"))
  fe_p <- plm(f_pl, data = pd, model = "within")
  re_p <- plm(f_pl, data = pd, model = "random")
  list(fe = fe, haus = phtest(fe_p, re_p))
}

# prognoza FE
predykcja_fe <- function(train, test, cechy) {
  cechy_fe <- setdiff(cechy, c("x", "y", "odl_stolica_km"))
  formula_fe <- as.formula(paste(
    "dep ~", paste(cechy_fe, collapse = " + "), "| kod_powiatu"
  ))
  model <- fixest::feols(formula_fe, data = train)
  as.numeric(predict(model, newdata = test))
}

# macierz sąsiedztwa (queen)
sasiedztwo_graniczne <- function(kody, granice) {
  g <- sf::st_make_valid(sf::st_transform(
    granice[match(kody, granice$kod_powiatu), ], 2180))
  nb <- spdep::poly2nb(g, queen = TRUE, snap = 10)
  bez_sasiadow <- which(spdep::card(nb) == 0)
  if (length(bez_sasiadow) > 0) {
    knn <- spdep::knn2nb(spdep::knearneigh(sf::st_coordinates(
      sf::st_centroid(sf::st_geometry(g))), k = 1))
    for (i in bez_sasiadow) nb[[i]] <- knn[[i]]
  }
  lw <- spdep::nb2listw(nb, style = "W")
  list(nb = nb, lw = lw, Wm = spdep::listw2mat(lw))
}

# cechy sąsiadów W·X, W·y
cechy_sdm <- function(panel_all, granice) {
  kody <- sort(intersect(unique(panel_all$kod_powiatu), granice$kod_powiatu))
  A <- (sasiedztwo_graniczne(kody, granice)$Wm > 0) * 1
  zmienne <- c(names(PREDYKTORY_PANEL), "dep")
  lata <- sort(unique(panel_all$rok))
  wynik <- bind_rows(lapply(lata, function(r) {
    dr <- panel_all %>% filter(rok == r)
    out <- data.frame(kod_powiatu = kody, rok = r + 1)  # wartość z r -> cecha dla r+1
    for (v in zmienne) {
      x <- dr[[v]][match(kody, dr$kod_powiatu)]
      ok <- is.finite(x)
      x0 <- ifelse(ok, x, 0)
      out[[paste0("W_", v, "_lag1")]] <- as.numeric(A %*% x0) / pmax(as.numeric(A %*% ok), 1)
      out[[paste0("W_", v, "_lag1")]][as.numeric(A %*% ok) == 0] <- NA_real_
    }
    out
  }))
  wynik
}

# ekonometria przestrzenna: LM, SAR, SEM, SDM, SDEM
ekonometria_przestrzenna <- function(panel_all, granice) {
  m <- przygotuj_macierz(panel_all)
  d <- m$d
  lata <- sort(unique(d$rok))
  pelne <- d %>% count(kod_powiatu) %>% filter(n == length(lata)) %>% pull(kod_powiatu)
  kody <- sort(intersect(pelne, granice$kod_powiatu))
  d <- d %>% filter(kod_powiatu %in% kody) %>% arrange(rok, kod_powiatu) %>%
    as.data.frame()

  S <- sasiedztwo_graniczne(kody, granice)
  nb <- S$nb; lw <- S$lw; Wm <- S$Wm

  wx <- paste0("W_", m$zpreds)
  for (j in seq_along(m$zpreds)) {
    d[[wx[j]]] <- NA_real_
    for (r in lata) {
      i <- which(d$rok == r)
      d[[wx[j]]][i] <- as.numeric(Wm %*% d[[m$zpreds[j]]][i])
    }
  }

  f <- as.formula(paste("dep ~", paste(m$zpreds, collapse = " + ")))
  f_wx <- as.formula(paste("dep ~", paste(c(m$zpreds, wx), collapse = " + ")))
  idx <- c("kod_powiatu", "rok")

  fe <- feols(as.formula(paste("dep ~", paste(m$zpreds, collapse = " + "),
                               "| kod_powiatu + rok")), data = d)
  d$reszta_fe <- resid(fe)
  moran_fe <- bind_rows(lapply(lata, function(r) {
    t <- spdep::moran.test(d$reszta_fe[d$rok == r], lw, alternative = "two.sided")
    data.frame(rok = r, moran_i = unname(t$estimate[1]), p = t$p.value)
  }))

  lm_testy <- bind_rows(lapply(c("lml", "lme", "rlml", "rlme"), function(tt) {
    r <- tryCatch(splm::slmtest(f, data = d, listw = lw, test = tt,
                                model = "within", effect = "twoways",
                                index = idx),
                  error = function(e) NULL)
    if (is.null(r)) return(data.frame(test = tt, statystyka = NA, p = NA))
    data.frame(test = tt, statystyka = unname(r$statistic), p = r$p.value)
  })) %>%
    mutate(opis = c(lml = "LM-lag (SAR)", lme = "LM-error (SEM)",
                    rlml = "odporny LM-lag", rlme = "odporny LM-error")[test])

  spec <- list(
    SAR   = list(f = f,    lag = TRUE,  err = "none"),
    SEM   = list(f = f,    lag = FALSE, err = "b"),
    SARAR = list(f = f,    lag = TRUE,  err = "b"),
    SDM   = list(f = f_wx, lag = TRUE,  err = "none"),
    SDEM  = list(f = f_wx, lag = FALSE, err = "b"))
  modele <- lapply(spec, function(s)
    splm::spml(s$f, data = d, index = idx, listw = lw, model = "within",
               effect = "twoways", lag = s$lag, spatial.error = s$err))
  wsp <- bind_rows(lapply(names(modele), function(nm) {
    ct <- summary(modele[[nm]])$CoefTable
    data.frame(model = nm, zmienna = sub("_z$", "", rownames(ct)),
               beta = ct[, 1], se = ct[, 2], p = ct[, 4], row.names = NULL)
  })) %>%
    mutate(zmienna = case_when(
      zmienna == "lambda" ~ "rho_W_y (opóźnienie przestrzenne)",
      zmienna == "rho" ~ "lambda_W_e (błąd przestrzenny)",
      TRUE ~ sub("^W_(.*)_z$", "W_\\1", zmienna)))
  wsp <- bind_rows(
    data.frame(model = "FE", zmienna = sub("_z$", "", names(coef(fe))),
               beta = unname(coef(fe)), se = unname(se(fe)), p = unname(pvalue(fe))),
    wsp)

  wald <- tryCatch({
    mod <- modele$SDM
    b <- mod$coefficients; V <- as.matrix(mod$vcov)
    nm_v <- if (nrow(V) == length(b)) names(b) else setdiff(names(b), "lambda")
    dimnames(V) <- list(nm_v, nm_v)
    th <- intersect(wx, nm_v)
    stat <- as.numeric(t(b[th]) %*% solve(V[th, th]) %*% b[th])
    data.frame(test = "Wald: theta (WX) = 0, SDM -> SAR", chi2 = stat,
               df = length(th), p = pchisq(stat, length(th), lower.tail = FALSE))
  }, error = function(e) { message("Wald SDM: ", conditionMessage(e)); NULL })

  efekty <- function(nazwa) {
    ct <- summary(modele[[nazwa]])$CoefTable
    i_rho <- which(rownames(ct) == "lambda")
    i_b <- match(m$zpreds, rownames(ct))
    i_t <- match(wx, rownames(ct))
    ma_theta <- all(!is.na(i_t))
    licz <- function(rho, beta, theta) {
      S <- solve(diag(nrow(Wm)) - rho * Wm)
      dS <- mean(diag(S)); dSW <- mean(diag(S %*% Wm))
      if (is.null(theta)) theta <- 0 * beta
      bezp <- beta * dS + theta * dSW
      tot <- (beta + theta) / (1 - rho)
      cbind(bezposredni = bezp, posredni = tot - bezp, calkowity = tot)
    }
    los <- function(i) rnorm(length(i), ct[i, 1], ct[i, 2])
    est <- licz(ct[i_rho, 1], ct[i_b, 1], if (ma_theta) ct[i_t, 1] else NULL)
    set.seed(1)
    sym <- replicate(500, licz(los(i_rho), los(i_b), if (ma_theta) los(i_t) else NULL))
    p_mc <- apply(sym, c(1, 2), function(x) min(1, 2 * min(mean(x > 0), mean(x < 0))))
    data.frame(model = nazwa, zmienna = sub("_z$", "", m$zpreds), est,
               p_bezposredni = p_mc[, 1], p_posredni = p_mc[, 2],
               p_calkowity = p_mc[, 3], row.names = NULL)
  }
  imp <- tryCatch(bind_rows(efekty("SAR"), efekty("SDM")),
                  error = function(e) { message("Impacts: ", conditionMessage(e)); NULL })

  zapisz(moran_fe, "przestrzenne_moran_reszt_FE.csv")
  zapisz(lm_testy, "przestrzenne_testy_LM.csv")
  zapisz(wsp, "przestrzenne_modele_SAR_SEM.csv")
  if (!is.null(wald)) zapisz(wald, "przestrzenne_test_Walda_SDM.csv")
  if (!is.null(imp)) zapisz(imp, "przestrzenne_impacts.csv")
  list(moran = moran_fe, lm = lm_testy, wsp = wsp, wald = wald, imp = imp,
       n_powiatow = length(kody), sasiedzi_sr = mean(spdep::card(nb)))
}

# interpolacja braków: lekarze
imputuj_lekarzy_interpolacja <- function(panel) {
  panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(
      lekarze_10tys_brak = is.na(lekarze_10tys),
      lekarze_10tys = {
        ok <- !is.na(lekarze_10tys)
        if (sum(ok) >= 2) {
          wartosc <- lekarze_10tys
          wewnatrz <- is.na(wartosc) &
            !is.na(dplyr::lag(wartosc)) &
            !is.na(dplyr::lead(wartosc))
          if (any(wewnatrz)) {
            wartosc[wewnatrz] <- approx(
              x = rok[ok], y = wartosc[ok], xout = rok[wewnatrz],
              rule = 1
            )$y
          }
          wartosc
        } else {
          lekarze_10tys
        }
      },
      lekarze_10tys_imputed = lekarze_10tys_brak &
        !is.na(lekarze_10tys)
    ) %>%
    ungroup() %>%
    select(-lekarze_10tys_brak)
}

# wrażliwość FE na braki: lekarze
analiza_wrazliwosci_lekarze <- function(panel) {
  panel_imp <- imputuj_lekarzy_interpolacja(panel)
  m0 <- przygotuj_macierz(panel)
  m1 <- przygotuj_macierz(panel_imp)
  model0 <- feols(
    as.formula(paste("dep ~", paste(m0$zpreds, collapse = " + "),
                     "| kod_powiatu + rok")),
    data = m0$d, cluster = ~kod_powiatu
  )
  model1 <- feols(
    as.formula(paste("dep ~", paste(m1$zpreds, collapse = " + "),
                     "| kod_powiatu + rok")),
    data = m1$d, cluster = ~kod_powiatu
  )
  porownanie <- data.frame(
    wariant = c("bez imputacji", "interpolacja lekarzy"),
    obserwacje = c(nrow(m0$d), nrow(m1$d)),
    rok_min = c(min(m0$d$rok), min(m1$d$rok)),
    rok_max = c(max(m0$d$rok), max(m1$d$rok)),
    lekarze_imputowane = c(0L,
                           sum(panel_imp$lekarze_10tys_imputed, na.rm = TRUE)),
    beta_lekarze = c(coef(model0)[["lekarze_10tys_z"]],
                     coef(model1)[["lekarze_10tys_z"]]),
    p_lekarze = c(pvalue(model0)[["lekarze_10tys_z"]],
                  pvalue(model1)[["lekarze_10tys_z"]])
  )
  zapisz(porownanie, "analiza_wrazliwosci_lekarze.csv")
  invisible(porownanie)
}

# zapis współczynników OLS i FE
zapisz_wspolczynniki <- function(pooled, fe) {
  wsp_tab <- function(model, nazwa, r2) data.frame(
    model = nazwa, zmienna = sub("_z$", "", names(coef(model))),
    beta = unname(coef(model)), se = unname(se(model)),
    p = unname(pvalue(model)), r2 = r2)
  zapisz(rbind(wsp_tab(pooled, "pooled OLS", r2(pooled, "r2")),
               wsp_tab(fe, "FE (powiat + rok)", r2(fe, "wr2"))),
         "wspolczynniki_regresji.csv")
}

# ETAP: ekonometria
etap_ekonometria <- function(dane) {
  pooled <- regresja_laczna(dane$d, dane$zpreds)
  pan <- modele_panelowe(dane$d, dane$zpreds)
  wykres_trendu(dane$panel)
  zapisz_wspolczynniki(pooled, pan$fe)
  list(pooled = pooled, fe = pan$fe, hausman = pan$haus)
}

# ETAP: ekonometria przestrzenna
etap_ekonometria_przestrzenna <- function(dane) {
  ekonometria_przestrzenna(dane$panel_all, dane$granice)
}

# 3. UCZENIE MASZYNOWE -------------------------------------------------------

# GW-XGBoost: dane
przygotuj_gw <- function(panel, coords) {
  d <- panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(across(all_of(names(PREDYKTORY)), ~ dplyr::lag(.x, 1))) %>%
    ungroup() %>%
    select(all_of(c("kod_powiatu", CECHY_GW, "dep"))) %>%
    drop_na() %>%
    mutate(kod = as.character(kod_powiatu)) %>%
    inner_join(coords, by = "kod")

  cent <- distinct(d, kod, x, y)
  D    <- as.matrix(dist(cent[, c("x", "y")]))
  d$pidx <- match(d$kod, cent$kod)
  list(d = d, cent = cent, D = D)
}

# GW-XGBoost: wagi jądra bisquare
wagi_jadra <- function(odl, k) {
  if (is.infinite(k)) return(rep(1, length(odl)))  # model globalny
  h <- sort(odl)[min(k + 1, length(odl))]
  ifelse(odl < h, (1 - (odl / h)^2)^2, 0)
}

# GW-XGBoost: model lokalny
dopasuj_lokalnie <- function(G, i, k, wylacz_focal = FALSE) {
  w_pow <- wagi_jadra(G$D[i, ], k)
  if (wylacz_focal) w_pow[i] <- 0
  w   <- w_pow[G$d$pidx]
  keep <- w > 0
  dtr <- xgb.DMatrix(as.matrix(G$d[keep, CECHY_GW]),
                     label = G$d$dep[keep], weight = w[keep])
  xgb.train(params = XGB_PARAMS, data = dtr, nrounds = XGB_NROUNDS, verbose = 0)
}

# GW-XGBoost: CV leave-location-out
cv_przestrzenne <- function(G, k, n_focal = 40, seed = 1) {
  set.seed(seed)  # te same powiaty dla każdego k
  idx <- sample(nrow(G$cent), min(n_focal, nrow(G$cent)))
  bl <- lapply(idx, function(i) {
    m    <- dopasuj_lokalnie(G, i, k, wylacz_focal = TRUE)
    test <- G$d$pidx == i
    data.frame(y = G$d$dep[test],
               p = as.numeric(predict(m, as.matrix(G$d[test, CECHY_GW]))))
  })
  bl <- bind_rows(bl)
  sqrt(mean((bl$y - bl$p)^2))
}

# GW-XGBoost: wybór pasma k
wybierz_pasmo <- function(G, siatka = c(30, 60, 100, 150, Inf)) {
  wyn <- data.frame(k = siatka,
                    rmse_cv = vapply(siatka, function(k) cv_przestrzenne(G, k),
                                     numeric(1)))
  zapisz(wyn, "gwxgb_cv_pasmo.csv")
  wyn
}

# dane XGBoost: model prognostyczny
przygotuj_dane_xgb_panel <- function(panel, coords = NULL) {
  panel <- wzbogac_panel_ml(panel)

  d <- panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(
      dep_lag1 = dplyr::lag(dep, 1),
      dep_lag2 = dplyr::lag(dep, 2),
      across(all_of(names(PREDYKTORY_PANEL)),
             list(lag1 = ~dplyr::lag(.x, 1), lag2 = ~dplyr::lag(.x, 2)))
    ) %>%
    ungroup()

  if (!is.null(coords)) {
    d <- d %>% left_join(coords %>% select(kod, x, y),
                          by = c("kod_powiatu" = "kod"))
  } else {
    d$x <- 0
    d$y <- 0
  }

  cechy <- c(
    "rok", "x", "y", cechy_statyczne(d), "dep_lag1", "dep_lag2",
    as.vector(outer(names(PREDYKTORY_PANEL), c("_lag1", "_lag2"), paste0))
  )
  d <- d %>%
    select(kod_powiatu, rok, dep, klasa,
           all_of(names(PREDYKTORY_PANEL)), all_of(cechy)) %>%
    filter(if_all(all_of(c("dep", cechy)), ~ !is.na(.x)))
  list(d = d, cechy = cechy)
}

# dane XGBoost: model determinantów
przygotuj_dane_xgb_determinanty <- function(panel, coords = NULL) {
  panel <- wzbogac_panel_ml(panel)
  d <- panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(across(all_of(names(PREDYKTORY_PANEL)),
                  list(lag1 = ~ dplyr::lag(.x, 1),
                       lag2 = ~ dplyr::lag(.x, 2)))) %>%
    ungroup()

  if (!is.null(coords)) {
    d <- d %>% left_join(coords %>% select(kod, x, y),
                          by = c("kod_powiatu" = "kod"))
  } else {
    d$x <- 0
    d$y <- 0
  }

  cechy <- c(
    "rok", "x", "y", cechy_statyczne(d),
    as.vector(outer(names(PREDYKTORY_PANEL), c("_lag1", "_lag2"), paste0))
  )
  d <- d %>%
    select(kod_powiatu, rok, dep, klasa, all_of(cechy)) %>%
    filter(if_all(all_of(c("dep", cechy)), ~ !is.na(.x)))
  list(d = d, cechy = cechy)
}

# AUC
auc_rank <- function(y, score) {
  y <- as.integer(y)
  ok <- is.finite(score) & !is.na(y)
  y <- y[ok]
  score <- score[ok]
  n1 <- sum(y == 1L)
  n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  r <- rank(score, ties.method = "average")
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# metryki klasyfikacji spadku ludności
metryki_klasyfikacji_depopulacji <- function(y, p, prog = 0) {
  y_bin <- as.integer(y < 0)
  pred_bin <- as.integer(p < prog)
  tp <- sum(y_bin == 1 & pred_bin == 1)
  tn <- sum(y_bin == 0 & pred_bin == 0)
  fp <- sum(y_bin == 0 & pred_bin == 1)
  fn <- sum(y_bin == 1 & pred_bin == 0)
  precision <- if ((tp + fp) > 0) tp / (tp + fp) else NA_real_
  recall <- if ((tp + fn) > 0) tp / (tp + fn) else NA_real_
  specificity <- if ((tn + fp) > 0) tn / (tn + fp) else NA_real_
  f1 <- if (is.finite(precision) && is.finite(recall) &&
            precision + recall > 0) {
    2 * precision * recall / (precision + recall)
  } else {
    NA_real_
  }
  data.frame(
    auc = auc_rank(y_bin, -p),
    accuracy = mean(y_bin == pred_bin),
    balanced_accuracy = mean(c(recall, specificity), na.rm = TRUE),
    sensitivity = recall,
    specificity = specificity,
    precision = precision,
    f1 = f1,
    prevalence = mean(y_bin),
    stringsAsFactors = FALSE
  )
}

# uczenie XGBoost
xgb_dopasuj <- function(dane, cechy, cfg) {
  xgb.train(params = cfg$params, data = xgb.DMatrix(as.matrix(dane[, cechy]), label = dane$dep),
            nrounds = cfg$nrounds, verbose = 0)
}

# prognoza XGBoost
xgb_przewidz <- function(model, dane, cechy) {
  as.numeric(predict(model, as.matrix(dane[, cechy, drop = FALSE])))
}

# XGBoost: uczenie + prognoza
predykcja_xgb <- function(train, test, cechy, cfg = cfg_prognoza()) {
  xgb_przewidz(xgb_dopasuj(train, cechy, cfg), test, cechy)
}

# random search XGBoost
xgb_random_search <- function(d, cechy, lata = LATA_STROJENIA, n = XGB_RS_N, seed = 2026,
                              plik = NULL) {
  set.seed(seed)
  lu <- function(a, b) exp(runif(n, log(a), log(b)))
  siatka <- data.frame(
    max_depth = sample(1:6, n, replace = TRUE),
    eta = signif(lu(0.005, 0.1), 3),
    min_child_weight = signif(lu(1, 50), 3),
    subsample = round(runif(n, 0.5, 1), 2),
    colsample_bytree = round(runif(n, 0.1, 1), 2),
    lambda = signif(lu(0.01, 50), 3),
    alpha = ifelse(runif(n) < 0.5, 0, signif(lu(0.01, 10), 3)),
    gamma = ifelse(runif(n) < 0.5, 0, round(runif(n, 0, 2), 2))
  )
  hp <- names(siatka)
  dm <- lapply(lata, function(r) {
    tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
    list(tr = xgb.DMatrix(as.matrix(tr[, cechy]), label = tr$dep),
         te = xgb.DMatrix(as.matrix(te[, cechy]), label = te$dep))
  })
  wyn <- t(vapply(seq_len(n), function(i) {
    if (i %% 20 == 0) message("random search XGBoost: ", i, "/", n, "  ", format(Sys.time(), "%H:%M:%S"))
    params <- modifyList(XGB_PARAMS, as.list(siatka[i, hp]))
    krzywe <- vapply(dm, function(z) {
      m <- xgb.train(params = params, data = z$tr, nrounds = XGB_RS_MAX_ROUNDS,
                     evals = list(valid = z$te), early_stopping_rounds = XGB_RS_EARLY_STOP,
                     verbose = 0)
      lg <- attributes(m)$evaluation_log; if (is.null(lg)) lg <- m$evaluation_log
      r <- as.numeric(lg$valid_rmse)
      c(r, rep(NA_real_, XGB_RS_MAX_ROUNDS - length(r)))
    }, numeric(XGB_RS_MAX_ROUNDS))
    sr <- rowMeans(krzywe)
    c(nrounds = which.min(sr), rmse_walidacja = min(sr, na.rm = TRUE))
  }, numeric(2)))
  siatka <- cbind(siatka, wyn)
  siatka <- siatka[order(siatka$rmse_walidacja), ]
  if (!is.null(plik)) zapisz(siatka, plik)
  best <- siatka[1, ]
  list(params = modifyList(XGB_PARAMS, as.list(best[hp])), nrounds = as.integer(best$nrounds),
       siatka = siatka)
}

# strojenie XGBoost (2017-2018)
strojenie_xgb_panel <- function(panel, coords = NULL) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  cechy <- P$cechy
  train <- d %>% filter(rok <= 2016)
  valid <- d %>% filter(rok %in% 2017:2018)
  if (nrow(train) == 0 || nrow(valid) == 0) {
    stop("Brak danych do strojenia XGBoost.")
  }
  kandydaci <- list(
    bazowy = list(max_depth = 2, eta = 0.03,
                  min_child_weight = 1, subsample = 0.85,
                  colsample_bytree = 0.85, nrounds = 250),
    plytszy = list(max_depth = 1, eta = 0.03,
                   min_child_weight = 1, subsample = 0.9,
                   colsample_bytree = 0.9, nrounds = 300),
    regularized = list(max_depth = 2, eta = 0.02,
                       min_child_weight = 5, subsample = 0.9,
                       colsample_bytree = 0.9, nrounds = 350),
    wolniejszy = list(max_depth = 3, eta = 0.02,
                      min_child_weight = 5, subsample = 0.8,
                      colsample_bytree = 0.8, nrounds = 350)
  )
  wyniki <- lapply(names(kandydaci), function(nazwa) {
    cfg <- kandydaci[[nazwa]]
    model <- xgb_dopasuj(train, cechy, list(
      params = modifyList(XGB_PARAMS, cfg[setdiff(names(cfg), "nrounds")]), nrounds = cfg$nrounds))
    pred <- as.numeric(predict(model, as.matrix(valid[, cechy])))
    data.frame(
      wariant = nazwa,
      rmse_walidacja = rmse(valid$dep, pred),
      mae_walidacja = mae(valid$dep, pred),
      max_depth = cfg$max_depth,
      eta = cfg$eta,
      min_child_weight = cfg$min_child_weight,
      subsample = cfg$subsample,
      colsample_bytree = cfg$colsample_bytree,
      nrounds = cfg$nrounds
    )
  }) %>% bind_rows() %>% arrange(rmse_walidacja)
  wybrany <- kandydaci[[wyniki$wariant[1]]]
  list(
    wyniki = wyniki,
    config = list(
      params = modifyList(XGB_PARAMS,
                          wybrany[setdiff(names(wybrany), "nrounds")]),
      nrounds = wybrany$nrounds
    )
  )
}

# przeuczenie XGBoost: train vs test
walidacja_antyprzeuczeniowa_xgb <- function(panel, coords = NULL,
                                             lata_testowe = 2019:2024) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  cechy <- P$cechy
  foldy <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    pred_train <- predykcja_xgb(train, train, cechy)
    pred_test <- predykcja_xgb(train, test, cechy)
    klasy <- metryki_klasyfikacji_depopulacji(test$dep, pred_test)
    data.frame(
      rok_test = rok_test,
      n_train = nrow(train),
      n_test = nrow(test),
      rmse_train = rmse(train$dep, pred_train),
      rmse_test = rmse(test$dep, pred_test),
      mae_train = mae(train$dep, pred_train),
      mae_test = mae(test$dep, pred_test),
      bias_test = mean(pred_test - test$dep),
      luka_rmse = rmse(test$dep, pred_test) -
        rmse(train$dep, pred_train),
      klasy,
      stringsAsFactors = FALSE
    )
  })
  if (nrow(foldy) == 0) {
    stop("Brak foldów do walidacji antyprzeuczeniowej XGBoost.")
  }
  podsumowanie <- foldy %>%
    summarise(
      foldy = n(),
      rmse_train_srednie = mean(rmse_train, na.rm = TRUE),
      rmse_test_srednie = mean(rmse_test, na.rm = TRUE),
      mae_train_srednie = mean(mae_train, na.rm = TRUE),
      mae_test_srednie = mean(mae_test, na.rm = TRUE),
      luka_rmse_srednia = mean(luka_rmse, na.rm = TRUE),
      bias_test_sredni = mean(bias_test, na.rm = TRUE),
      auc_srednie = mean(auc, na.rm = TRUE),
      accuracy_srednia = mean(accuracy, na.rm = TRUE),
      balanced_accuracy_srednia = mean(balanced_accuracy, na.rm = TRUE),
      prevalence_srednia = mean(prevalence, na.rm = TRUE),
      sensitivity_srednia = mean(sensitivity, na.rm = TRUE),
      specificity_srednia = mean(specificity, na.rm = TRUE),
      f1_srednie = mean(f1, na.rm = TRUE),
      .groups = "drop"
    )
  list(foldy = foldy, podsumowanie = podsumowanie)
}

# porównanie bazowe: XGBoost, FE, naiwna
ocena_modeli_panelowych <- function(panel, coords = NULL,
                                    lata_testowe = 2019:2024) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  cechy <- P$cechy
  if (is.null(coords)) {
    d$x <- 0
    d$y <- 0
  }

  surowe <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    p_naive <- test$dep_lag1
    p_fe <- predykcja_fe(train, test, cechy)
    p_xgb <- predykcja_xgb(train, test, cechy)

    p_hyb <- p_xgb
    if (!is.null(coords)) {
      ostatni_tr <- max(train$rok)
      tr_ost <- train %>% filter(rok == ostatni_tr)
      reszty_pow <- tr_ost %>%
        mutate(reszta = dep - predykcja_xgb(train %>% filter(rok < ostatni_tr),
                                             tr_ost, cechy)) %>%
        select(kod_powiatu, x, y, reszta)
      for (i in seq_len(nrow(test))) {
        inne <- reszty_pow$kod_powiatu != test$kod_powiatu[i]
        d2 <- (reszty_pow$x[inne] - test$x[i])^2 +
          (reszty_pow$y[inne] - test$y[i])^2
        naj <- order(d2)[seq_len(min(8L, length(d2)))]
        p_hyb[i] <- p_xgb[i] + mean(reszty_pow$reszta[inne][naj])
      }
    }

    peryferyjne <- !is.na(test$klasa) & test$klasa == "peryferyjne"
    predykcje <- list(
      `XGBoost globalny` = p_xgb,
      `FE panelowy` = p_fe,
      `poprzedni rok` = p_naive,
      `XGBoost + korekta lokalna` = p_hyb
    )
    bind_rows(lapply(names(predykcje), function(nazwa) {
      p <- predykcje[[nazwa]]
      data.frame(
        rok = rok_test,
        model = nazwa,
        rmse = rmse(test$dep, p),
        rmse_peryferyjne = if (any(peryferyjne))
          rmse(test$dep[peryferyjne], p[peryferyjne]) else NA_real_,
        n_test = nrow(test),
        n_peryferyjne = sum(peryferyjne)
      )
    }))
  })
  tabela <- surowe %>%
    group_by(model) %>%
    summarise(
      rmse_srednie = mean(rmse, na.rm = TRUE),
      rmse_sd = sd(rmse, na.rm = TRUE),
      rmse_peryferyjne_srednie = mean(rmse_peryferyjne, na.rm = TRUE),
      lata_testowe = n(),
      .groups = "drop"
    ) %>%
    arrange(rmse_srednie)
  attr(tabela, "wyniki_roczne") <- surowe
  tabela
}

# modele determinantów
MODELE_DET <- c(xgb = "XGBoost determinantów (bez dep_lag)",
                enet = "Elastic net determinantów (bez dep_lag)",
                enet_progi = "Hybryda: elastic net + progi z ALE (XGBoost)")

# progi z krzywych ALE
progi_ale <- function(train, cechy) {
  m <- xgb_dopasuj(train, cechy, cfg_det_add())
  X <- as.data.frame(train[, cechy])
  zmienne <- c(names(PREDYKTORY_PANEL), cechy_statyczne(train))
  bind_rows(lapply(zmienne, function(v) ocena_nieliniowosci(ale_cecha(m, X, v)))) %>%
    filter(r2_liniowe < 0.9, zakres_efektu > 0.5)
}

# cechy łamane max(x - próg, 0)
dodaj_progi <- function(D, progi) {
  for (i in seq_len(nrow(progi))) {
    v <- progi$cecha[i]
    k <- if (v %in% names(D)) v else paste0(v, "_lag1")
    D[[paste0("prog_", v)]] <- pmax(D[[k]] - progi$prog[i], 0)
  }
  D
}

# model determinantów: XGBoost / EN / hybryda
dopasuj_det <- function(train, cechy, typ = c("xgb", "enet", "enet_progi")) {
  typ <- match.arg(typ)
  if (typ == "enet") {
    fit <- enet_dopasuj(train, cechy)
    return(function(X) enet_przewidz(fit, X))
  }
  if (typ == "enet_progi") {
    pr <- progi_ale(train, cechy)
    fit <- enet_dopasuj(dodaj_progi(train, pr), c(cechy, paste0("prog_", pr$cecha)))
    f <- function(X) enet_przewidz(fit, dodaj_progi(X, pr))
    attr(f, "progi") <- pr
    attr(f, "fit") <- fit
    return(f)
  }
  m <- xgb_dopasuj(train, cechy, cfg_det())
  function(X) xgb_przewidz(m, X, cechy)
}

# konfiguracja XGBoost: interakcje
xgb_cfg_interakcje <- function() {
  if (cfg_det()$params$max_depth >= 2) return(cfg_det())
  list(params = modifyList(cfg_det()$params, list(max_depth = 3, eta = 0.02,
         min_child_weight = 5, subsample = 0.8, colsample_bytree = 0.8)), nrounds = 350)
}

# ranking interakcji (SHAP)
ranking_interakcji <- function(train, cechy) {
  cfg <- xgb_cfg_interakcje()
  m <- xgb_dopasuj(train, cechy, cfg)
  I <- predict(m, xgb.DMatrix(as.matrix(train[, cechy])), predinteraction = TRUE)
  I <- I[, cechy, cechy, drop = FALSE]
  g <- sub("_lag[12]$", "", cechy); G <- unique(g[!g %in% c("rok", "x", "y")])
  wiersze <- list()
  for (i in seq_along(G)) for (j in seq_along(G)) if (i < j) {
    a <- which(g == G[i]); b <- which(g == G[j])
    s <- apply(I[, a, b, drop = FALSE], 1, sum) * 2  # phi_ab + phi_ba
    wiersze[[length(wiersze) + 1]] <- data.frame(cecha_a = G[i], cecha_b = G[j], sila = mean(abs(s)))
  }
  glowne <- vapply(G, function(v) { a <- which(g == v); mean(abs(apply(I[, a, a, drop = FALSE], 1, sum))) }, 0)
  r <- bind_rows(wiersze) %>% arrange(desc(sila))
  attr(r, "udzial_interakcji") <- sum(r$sila) / (sum(r$sila) + sum(glowne))
  r
}

# hybryda + interakcje
dopasuj_enet_interakcje <- function(train, cechy, K = 3) {
  kol <- function(D, v) if (v %in% names(D)) v else paste0(v, "_lag1")
  pr <- progi_ale(train, cechy)
  pary <- head(ranking_interakcji(train, cechy), K)
  uzyte <- unique(c(vapply(pary$cecha_a, function(v) kol(train, v), ""),
                    vapply(pary$cecha_b, function(v) kol(train, v), "")))
  sr <- vapply(uzyte, function(v) mean(train[[v]]), 0)
  prz <- function(D) {
    D <- dodaj_progi(D, pr)
    for (k in seq_len(nrow(pary))) {
      a <- kol(D, pary$cecha_a[k]); b <- kol(D, pary$cecha_b[k])
      D[[paste0("int_", k)]] <- (D[[a]] - sr[[a]]) * (D[[b]] - sr[[b]])
    }
    D
  }
  fit <- enet_dopasuj(prz(train), c(cechy, paste0("prog_", pr$cecha), paste0("int_", seq_len(nrow(pary)))))
  f <- function(X) enet_przewidz(fit, prz(X))
  attr(f, "pary") <- pary
  f
}

# ocena interakcji
ocena_interakcji <- function(panel, coords = NULL, lata_testowe = 2019:2024, K = c(1, 3, 5)) {
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  ranking <- ranking_interakcji(P$d, P$cechy)
  wal <- walidacja_kroczaca_lista(P$d, lata_testowe, function(train, test, rok_test) {
    modele <- list(enet_progi = dopasuj_det(train, P$cechy, "enet_progi"))
    for (k in K) modele[[paste0("enet_progi_int", k)]] <- dopasuj_enet_interakcje(train, P$cechy, k)
    pr3 <- modele[[paste0("enet_progi_int", max(K))]]
    pred <- lapply(modele, function(m) m(test))
    list(
      wyniki = bind_rows(lapply(names(modele), function(nm)
        data.frame(rok = rok_test, model = nm, rmse = rmse(test$dep, pred[[nm]])))),
      bledy = bind_rows(lapply(names(modele), function(nm)
        data.frame(kod_powiatu = test$kod_powiatu, rok = rok_test, model = nm,
                   e2 = (test$dep - pred[[nm]])^2))),
      pary = attr(pr3, "pary") %>% mutate(rok_testowy = rok_test))
  })
  W <- wal$wyniki
  E <- wal$bledy %>% tidyr::pivot_wider(names_from = model, values_from = e2)
  porown <- setNames(rep("enet_progi", length(K)), paste0("enet_progi_int", K))
  dm <- bind_rows(lapply(names(porown), function(a) {
    cbind(data.frame(model_a = a, model_b = porown[[a]]), test_dm(E, E[[a]] - E[[porown[[a]]]]))
  }))
  tab <- W %>% group_by(model) %>% summarise(rmse_srednie = mean(rmse), .groups = "drop") %>%
    left_join(dm %>% select(model = model_a, wzgledem = model_b, srednia_roznica, p, lat_lepszy), by = "model")
  list(ranking = ranking, udzial = attr(ranking, "udzial_interakcji"), walidacja = tab,
       pary_okna = wal$pary, roczne = W)
}

# porównanie modeli determinantów
ocena_xgb_determinantow <- function(panel, coords = NULL,
                                    lata_testowe = 2019:2024) {
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  d <- P$d
  wal <- walidacja_kroczaca_lista(d, lata_testowe, function(train, test, rok_test) {
    modele <- lapply(setNames(nm = names(MODELE_DET)), function(typ) dopasuj_det(train, P$cechy, typ))
    pred <- lapply(modele, function(f) f(test))
    list(
      wyniki = bind_rows(lapply(names(modele), function(typ) data.frame(
        rok = rok_test, model = MODELE_DET[[typ]],
        rmse = rmse(test$dep, pred[[typ]]), n_test = nrow(test)))),
      bledy = bind_rows(lapply(names(modele), function(typ) data.frame(
        kod_powiatu = test$kod_powiatu, rok = rok_test, typ = typ,
        e2 = (test$dep - pred[[typ]])^2))),
      progi = bind_rows(lapply(modele, function(f)
        if (!is.null(attr(f, "progi"))) attr(f, "progi") %>% mutate(rok_testowy = rok_test))))
  })
  surowe <- wal$wyniki
  tabela <- surowe %>%
    group_by(model) %>%
    summarise(
      rmse_srednie = mean(rmse, na.rm = TRUE),
      rmse_sd = sd(rmse, na.rm = TRUE),
      lata_testowe = n(),
      .groups = "drop"
    ) %>%
    arrange(rmse_srednie)
  E <- wal$bledy %>% tidyr::pivot_wider(names_from = typ, values_from = e2)
  pary <- list(c("enet", "xgb"), c("enet_progi", "enet"), c("enet_progi", "xgb"))
  attr(tabela, "dm") <- bind_rows(lapply(pary, function(pr) {
    cbind(data.frame(model_a = MODELE_DET[[pr[1]]], model_b = MODELE_DET[[pr[2]]]),
          test_dm(E, E[[pr[1]]] - E[[pr[2]]]))
  }))
  attr(tabela, "progi") <- wal$progi
  attr(tabela, "wyniki_roczne") <- surowe
  tabela
}

# ważność cech: EN vs XGBoost
porownanie_waznosci_modeli <- function(panel, coords = NULL,
                                       lata_testowe = 2019:2024,
                                       n_permutacji = 5) {
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  d <- P$d
  preds <- names(PREDYKTORY_PANEL)
  grupy <- c(setNames(lapply(preds, function(nm) paste0(nm, c("_lag1", "_lag2"))), preds),
             setNames(as.list(cechy_statyczne(d)), cechy_statyczne(d)))
  set.seed(20261104)
  wyniki <- bind_rows(lapply(c("xgb", "enet"), function(typ)
    walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
      przewidz <- dopasuj_det(train, P$cechy, typ)
      base <- rmse(test$dep, przewidz(test))
      bind_rows(lapply(names(grupy), function(g) {
        delty <- replicate(n_permutacji, {
          idx <- sample(nrow(test)); tp <- test
          for (k in grupy[[g]]) tp[[k]] <- test[[k]][idx]
          rmse(test$dep, przewidz(tp)) - base
        })
        data.frame(typ = typ, rok = rok_test, cecha = g, delta_rmse = mean(delty))
      }))
    })))
  tab <- wyniki %>%
    group_by(typ, cecha) %>%
    summarise(delta = mean(delta_rmse), .groups = "drop") %>%
    tidyr::pivot_wider(names_from = typ, values_from = delta) %>%
    rename(waznosc_xgb = xgb, waznosc_enet = enet) %>%
    mutate(udzial_xgb = pmax(waznosc_xgb, 0) / sum(pmax(waznosc_xgb, 0)),
           udzial_enet = pmax(waznosc_enet, 0) / sum(pmax(waznosc_enet, 0)),
           ranga_xgb = rank(-waznosc_xgb), ranga_enet = rank(-waznosc_enet)) %>%
    arrange(ranga_enet)
  sp <- suppressWarnings(cor.test(tab$waznosc_xgb, tab$waznosc_enet,
                                  method = "spearman"))
  attr(tab, "spearman") <- data.frame(rho = unname(sp$estimate), p = sp$p.value,
                                      n_cech = nrow(tab))
  tab
}

# ważność permutacyjna XGBoost
ocena_permutacyjna_determinantow <- function(panel, coords = NULL,
                                             lata_testowe = 2019:2024,
                                             n_permutacji = 3) {
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  d <- P$d
  cechy <- P$cechy
  set.seed(20261024)
  surowe <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    model <- xgb_dopasuj(train, cechy, cfg_det())
    x_test <- as.matrix(test[, cechy])
    rmse_base <- rmse(test$dep, as.numeric(predict(model, x_test)))
    bind_rows(lapply(cechy, function(cecha) {
      delty <- vapply(seq_len(n_permutacji), function(j) {
        x_perm <- x_test
        x_perm[, cecha] <- sample(x_perm[, cecha], replace = FALSE)
        rmse(test$dep, as.numeric(predict(model, x_perm))) - rmse_base
      }, numeric(1))
      data.frame(rok = rok_test, model = "XGBoost determinantów (bez dep_lag)", cecha = cecha,
                 delta_rmse = mean(delty), delta_rmse_peryferyjne = NA_real_,
                 rmse_bazowe = rmse_base, rmse_bazowe_peryferyjne = NA_real_,
                 n_permutacji = n_permutacji)
    }))
  })
  surowe %>%
    group_by(model, cecha) %>%
    summarise(
      delta_rmse_srednia = mean(delta_rmse, na.rm = TRUE),
      delta_rmse_sd = sd(delta_rmse, na.rm = TRUE),
      delta_rmse_peryferyjne_srednia =
        mean(delta_rmse_peryferyjne, na.rm = TRUE),
      lata_testowe = n(),
      .groups = "drop"
    ) %>%
    arrange(model, desc(delta_rmse_srednia)) %>%
    structure(wyniki_roczne = surowe)
}

# bootstrap ważności cech
bootstrap_istotnosci_importance <- function(importance_roczna,
                                            n_boot = 1000,
                                            seed = 20261024) {
  wymagane <- c("rok", "model", "cecha", "delta_rmse")
  brakujace <- setdiff(wymagane, names(importance_roczna))
  if (length(brakujace) > 0) {
    stop("Brak kolumn bootstrapu importance: ",
         paste(brakujace, collapse = ", "))
  }
  bloki <- importance_roczna %>%
    group_by(rok, model, cecha) %>%
    summarise(delta = mean(delta_rmse, na.rm = TRUE), .groups = "drop")
  set.seed(seed)
  wyniki <- lapply(split(bloki, interaction(bloki$model, bloki$cecha,
                                             drop = TRUE)), function(d) {
    lata <- unique(d$rok)
    est <- mean(d$delta, na.rm = TRUE)
    boot <- replicate(n_boot, {
      probka <- sample(lata, length(lata), replace = TRUE)
      mean(d$delta[match(probka, d$rok)], na.rm = TRUE)
    })
    p_emp <- 2 * min(mean(boot <= 0), mean(boot >= 0))
    data.frame(
      model = d$model[1],
      cecha = d$cecha[1],
      delta_rmse_srednia = est,
      ci95_dolna = unname(quantile(boot, 0.025, na.rm = TRUE)),
      ci95_gorna = unname(quantile(boot, 0.975, na.rm = TRUE)),
      p_bootstrap = min(1, p_emp),
      n_blokow = length(lata),
      n_boot = n_boot
    )
  })
  bind_rows(wyniki) %>%
    group_by(model) %>%
    mutate(p_fdr = p.adjust(p_bootstrap, method = "BH")) %>%
    ungroup() %>%
    arrange(model, p_fdr, desc(delta_rmse_srednia))
}

# dane XGBoost z lagami przestrzennymi
przygotuj_dane_xgb_przestrzenny <- function(panel, coords, k = 8) {
  if (is.null(coords)) {
    stop("Przestrzenny XGBoost wymaga centroidow_powiatow.csv.")
  }
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  coords_d <- d %>%
    distinct(kod_powiatu, x, y) %>%
    arrange(kod_powiatu)
  W <- macierz_knn(coords_d, k)
  cechy_bazowe <- P$cechy
  cechy_lagowane <- setdiff(cechy_bazowe, c("rok", "x", "y", "odl_stolica_km"))
  cechy_przestrzenne <- paste0("sp_lag_", cechy_lagowane)
  for (cecha in cechy_przestrzenne) d[[cecha]] <- NA_real_

  for (j in seq_along(cechy_lagowane)) {
    cecha <- cechy_lagowane[j]
    wartosci <- split(d[[cecha]], d$rok)
    for (rok in names(wartosci)) {
      idx <- which(d$rok == as.numeric(rok))
      kolejnosc <- match(d$kod_powiatu[idx], coords_d$kod_powiatu)
      vals <- rep(NA_real_, nrow(coords_d))
      vals[kolejnosc] <- d[[cecha]][idx]
      if (any(!is.finite(vals))) {
        stop("Niekompletne dane do przestrzennego laga: ", cecha,
             ", rok ", rok)
      }
      d[[cechy_przestrzenne[j]]][idx] <- as.numeric(W %*% vals)[kolejnosc]
    }
  }
  d <- d %>% filter(if_all(all_of(cechy_przestrzenne), is.finite))
  list(
    d = d,
    cechy = c(cechy_bazowe, cechy_przestrzenne),
    W = W,
    coords = coords_d
  )
}

# XGBoost bazowy vs przestrzenny
ocena_xgb_przestrzennego <- function(panel, coords,
                                     lata_testowe = 2019:2024,
                                     k = 8) {
  if (is.null(coords)) {
    stop("Ocena przestrzennego XGBoost wymaga centroidow_powiatow.csv.")
  }
  P0 <- przygotuj_dane_xgb_panel(panel, coords)
  P1 <- przygotuj_dane_xgb_przestrzenny(panel, coords, k)
  wyniki <- list()
  predykcje <- list()
  for (rok_test in lata_testowe) {
    train0 <- P0$d %>% filter(rok < rok_test)
    test0 <- P0$d %>% filter(rok == rok_test)
    train1 <- P1$d %>% filter(rok < rok_test)
    test1 <- P1$d %>% filter(rok == rok_test)
    if (nrow(train0) == 0 || nrow(test0) == 0 ||
        nrow(train1) == 0 || nrow(test1) == 0) next

    pred0 <- predykcja_xgb(train0, test0, P0$cechy)
    pred1 <- predykcja_xgb(train1, test1, P1$cechy)
    peryferyjne <- !is.na(test0$klasa) &
      test0$klasa == "peryferyjne"
    for (spec in c("XGBoost bazowy", "XGBoost przestrzenny")) {
      pred <- if (spec == "XGBoost bazowy") pred0 else pred1
      wyniki[[length(wyniki) + 1L]] <- data.frame(
        rok = rok_test,
        model = spec,
        rmse = rmse(test0$dep, pred),
        rmse_peryferyjne = if (any(peryferyjne))
          rmse(test0$dep[peryferyjne], pred[peryferyjne]) else NA_real_,
        n_test = nrow(test0),
        n_peryferyjne = sum(peryferyjne)
      )
      predykcje[[length(predykcje) + 1L]] <- data.frame(
        kod_powiatu = test0$kod_powiatu,
        rok = rok_test,
        dep = test0$dep,
        klasa = test0$klasa,
        model = spec,
        pred = pred
      )
    }
  }
  surowe <- bind_rows(wyniki)
  tabela <- surowe %>%
    group_by(model) %>%
    summarise(
      rmse_srednie = mean(rmse, na.rm = TRUE),
      rmse_sd = sd(rmse, na.rm = TRUE),
      rmse_peryferyjne_srednie =
        mean(rmse_peryferyjne, na.rm = TRUE),
      lata_testowe = n(),
      .groups = "drop"
    ) %>%
    arrange(rmse_srednie)
  attr(tabela, "wyniki_roczne") <- surowe
  attr(tabela, "predykcje") <- bind_rows(predykcje)
  tabela
}

# q90 błędu XGBoost
q90_bledow_xgb <- function(panel, coords = NULL, lata_testowe = 2019:2024, poziom = 0.90) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  bledy <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test)
    data.frame(blad_abs = abs(test$dep - predykcja_xgb(train, test, P$cechy))))
  unname(quantile(bledy$blad_abs, probs = poziom, na.rm = TRUE, type = 8))
}

# Moran I (test permutacyjny)
moran_i <- function(z, W, n_permutacji = 199, seed = 1) {
  z <- as.numeric(z)
  ok <- is.finite(z)
  z <- z[ok]
  W <- W[ok, ok, drop = FALSE]
  if (length(z) < 3 || sum(W) == 0) {
    return(data.frame(moran_i = NA_real_, p_permutacyjne = NA_real_,
                      n = length(z)))
  }
  zc <- z - mean(z)
  den <- sum(zc^2)
  observed <- length(z) / sum(W) * sum(W * outer(zc, zc)) / den
  set.seed(seed)
  simulated <- replicate(n_permutacji, {
    zp <- sample(z)
    zpc <- zp - mean(zp)
    length(zp) / sum(W) * sum(W * outer(zpc, zpc)) / sum(zpc^2)
  })
  data.frame(
    moran_i = observed,
    p_permutacyjne = (1 + sum(abs(simulated) >= abs(observed))) /
      (n_permutacji + 1),
    n = length(z)
  )
}

# macierz k najbliższych sąsiadów
macierz_knn <- function(coords, k = 8) {
  xy <- as.matrix(coords[, c("x", "y")])
  D <- as.matrix(dist(xy))
  W <- matrix(0, nrow = nrow(coords), ncol = nrow(coords))
  for (i in seq_len(nrow(W))) {
    sasiedzi <- order(D[i, ])[seq_len(min(k + 1L, nrow(W)))]
    sasiedzi <- sasiedzi[sasiedzi != i]
    if (length(sasiedzi) > 0) W[i, sasiedzi] <- 1 / length(sasiedzi)
  }
  W
}

# autokorelacja reszt XGBoost
ocena_autokorelacji_przestrzennej <- function(panel, coords = NULL,
                                               lata_testowe = 2019:2024,
                                               k = 8,
                                               n_permutacji = 199) {
  if (is.null(coords)) {
    stop("Diagnostyka przestrzenna wymaga centroidy_powiatow.csv.")
  }
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  warianty <- list("XGBoost prognostyczny" = P$cechy)
  coords_d <- d %>%
    distinct(kod_powiatu, x, y) %>%
    arrange(kod_powiatu)
  W <- macierz_knn(coords_d, k)
  wyniki <- list()

  for (rok_test in lata_testowe) {
    train <- d %>% filter(rok < rok_test)
    test <- d %>%
      filter(rok == rok_test) %>%
      right_join(coords_d %>% select(kod_powiatu), by = "kod_powiatu") %>%
      arrange(kod_powiatu)
    if (nrow(train) == 0 || nrow(test) == 0 ||
        anyNA(test$dep)) next

    for (nazwa in names(warianty)) {
      cechy <- warianty[[nazwa]]
      pred <- predykcja_xgb(train, test, cechy)
      diagnostyka_celu <- moran_i(test$dep, W, n_permutacji,
                                  seed = 1000 + rok_test)
      diagnostyka_reszt <- moran_i(test$dep - pred, W, n_permutacji,
                                   seed = 2000 + rok_test)
      wyniki[[length(wyniki) + 1L]] <- data.frame(
        rok = rok_test,
        model = nazwa,
        k_sasiadow = k,
        moran_cel = diagnostyka_celu$moran_i,
        p_cel = diagnostyka_celu$p_permutacyjne,
        moran_reszty = diagnostyka_reszt$moran_i,
        p_reszty = diagnostyka_reszt$p_permutacyjne,
        n = diagnostyka_reszt$n
      )
    }
  }
  bind_rows(wyniki)
}

# XGBoost: test na ostatnim roku
uruchom_xgb_panel <- function(panel, coords = NULL) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  cechy <- P$cechy

  train <- d$rok <= 2021
  valid <- d$rok %in% 2022:2023
  test  <- d$rok >= 2024
  if (!any(train) || !any(valid) || !any(test)) {
    stop("Brak danych dla podziału czasowego 2021/2022-2023/2024+.")
  }

  x_train <- xgb.DMatrix(as.matrix(d[train, cechy]), label = d$dep[train])
  x_valid <- xgb.DMatrix(as.matrix(d[valid, cechy]), label = d$dep[valid])
  model <- xgb.train(
    params = cfg_prognoza()$params,
    data = x_train,
    nrounds = max(1000L, cfg_prognoza()$nrounds),
    evals = list(train = x_train, valid = x_valid),
    early_stopping_rounds = 50,
    verbose = 0
  )

  pred <- as.numeric(predict(model, as.matrix(d[test, cechy])))
  wynik <- d[test, c("kod_powiatu", "rok", "dep", "klasa", "dep_lag1")]
  wynik$pred_xgb <- pred
  wynik$pred_persistence <- wynik$dep_lag1

  wynik$pred_fe <- predykcja_fe(d[train, ], d[test, ], cechy)

  peryferyjne <- !is.na(wynik$klasa) & wynik$klasa == "peryferyjne"
  ocena <- data.frame(
    model = c("XGBoost panelowy", "FE panelowy", "poprzedni rok"),
    rmse = c(rmse(wynik$dep, wynik$pred_xgb),
             rmse(wynik$dep, wynik$pred_fe),
             rmse(wynik$dep, wynik$pred_persistence)),
    rmse_peryferyjne = c(
      if (any(peryferyjne)) rmse(wynik$dep[peryferyjne],
                                 wynik$pred_xgb[peryferyjne]) else NA_real_,
      if (any(peryferyjne)) rmse(wynik$dep[peryferyjne],
                                 wynik$pred_fe[peryferyjne]) else NA_real_,
      if (any(peryferyjne)) rmse(wynik$dep[peryferyjne],
                                 wynik$pred_persistence[peryferyjne]) else NA_real_
    )
  )
  xgb_rmse <- ocena$rmse[ocena$model == "XGBoost panelowy"]
  poprawa_fe <- 100 * (ocena$rmse[ocena$model == "FE panelowy"] -
                         xgb_rmse) /
    ocena$rmse[ocena$model == "FE panelowy"]
  poprawa_naive <- 100 *
    (ocena$rmse[ocena$model == "poprzedni rok"] - xgb_rmse) /
    ocena$rmse[ocena$model == "poprzedni rok"]
  ocena$poprawa_vs_fe_pct <- ifelse(
    ocena$model == "XGBoost panelowy", poprawa_fe, NA_real_
  )
  ocena$poprawa_vs_poprzedni_rok_pct <- ifelse(
    ocena$model == "XGBoost panelowy", poprawa_naive, NA_real_
  )
  q90 <- unname(quantile(abs(wynik$dep - wynik$pred_xgb),
                         probs = 0.90, na.rm = TRUE))
  list(model = model, ocena = ocena, predykcje = wynik, q90 = q90)
}

# GW-XGBoost: lokalne SHAP
gwxgb_lokalne <- function(G, k) {
  bind_rows(lapply(seq_len(nrow(G$cent)), function(i) {
    m    <- dopasuj_lokalnie(G, i, k)
    test <- G$d$pidx == i
    sh   <- predict(m, as.matrix(G$d[test, CECHY_GW]), predcontrib = TRUE)
    sh   <- sh[, CECHY_GW, drop = FALSE]
    tibble(kod = G$cent$kod[i], x = G$cent$x[i], y = G$cent$y[i],
           cecha = CECHY_GW,
           mean_abs_shap = colMeans(abs(sh)),
           mean_shap     = colMeans(sh))
  }))
}

# GW-XGBoost: lokalne testy permutacyjne
gwxgb_lokalne_permutacje <- function(G, k, n_permutacji = 99,
                                     seed = 20261024) {
  set.seed(seed)
  bind_rows(lapply(seq_len(nrow(G$cent)), function(i) {
    m <- dopasuj_lokalnie(G, i, k)
    test <- G$d$pidx == i
    dtest <- G$d[test, CECHY_GW, drop = FALSE]
    y <- G$d$dep[test]
    if (nrow(dtest) < 3) return(NULL)
    pred_base <- as.numeric(predict(m, as.matrix(dtest)))
    rmse_base <- rmse(y, pred_base)
    bind_rows(lapply(CECHY_GW, function(cecha) {
      delty <- replicate(n_permutacji, {
        x_perm <- dtest
        x_perm[[cecha]] <- sample(x_perm[[cecha]], replace = FALSE)
        rmse(y, as.numeric(predict(m, as.matrix(x_perm)))) - rmse_base
      })
      data.frame(
        kod = G$cent$kod[i],
        x = G$cent$x[i],
        y = G$cent$y[i],
        cecha = cecha,
        delta_rmse_lokalne = mean(delty),
        ci95_dolna = unname(quantile(delty, 0.025)),
        ci95_gorna = unname(quantile(delty, 0.975)),
        p_permutacyjne = (1 + sum(delty <= 0)) / (n_permutacji + 1),
        n_permutacji = n_permutacji
      )
    }))
  })) %>%
    mutate(p_fdr = p.adjust(p_permutacyjne, method = "BH"))
}

# random search XGBoost (test odporności)
strojenie_xgb_losowe <- function(d, cechy) {
  xgb_random_search(d, cechy, plik = "strojenie_xgb_losowe.csv")
}

# sieć neuronowa MLP
mlp_dopasuj <- function(train, test, cechy, size, decay, n_startow = 5) {
  mu <- colMeans(train[, cechy]); sdv <- apply(train[, cechy], 2, sd)
  sdv[!is.finite(sdv) | sdv == 0] <- 1
  sk <- function(df) scale(as.matrix(df[, cechy]), center = mu, scale = sdv)
  my <- mean(train$dep); sy <- sd(train$dep)
  xtr <- sk(train); xte <- sk(test)
  rowMeans(sapply(seq_len(n_startow), function(s) {
    set.seed(s)
    m <- nnet::nnet(xtr, (train$dep - my) / sy, size = size, decay = decay,
                    linout = TRUE, maxit = 1000, trace = FALSE, MaxNWts = 5000)
    as.numeric(predict(m, xte)) * sy + my
  }))
}

# strojenie MLP
strojenie_mlp <- function(d, cechy, n_konfiguracji = 20, seed = 2026) {
  set.seed(seed)
  siatka <- data.frame(size = sample(1:12, n_konfiguracji, replace = TRUE),
                       decay = signif(exp(runif(n_konfiguracji, log(0.001), log(10))), 2))
  siatka$rmse_walidacja <- vapply(seq_len(nrow(siatka)), function(i) {
    mean(vapply(LATA_STROJENIA, function(r) {
      tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
      rmse(te$dep, mlp_dopasuj(tr, te, cechy, siatka$size[i], siatka$decay[i], 3))
    }, numeric(1)))
  }, numeric(1))
  siatka[which.min(siatka$rmse_walidacja), ]
}

# Random Forest
rf_dopasuj <- function(train, test, cechy, cfg, n_drzew = 500) {
  m <- ranger::ranger(x = as.data.frame(train[, cechy]), y = train$dep,
                      num.trees = n_drzew, mtry = min(cfg$mtry, length(cechy)),
                      min.node.size = cfg$min_node_size,
                      sample.fraction = cfg$sample_fraction,
                      seed = 1, num.threads = NTHREAD)
  as.numeric(predict(m, as.data.frame(test[, cechy]))$predictions)
}

# strojenie Random Forest
strojenie_rf <- function(d, cechy, n_konfiguracji = 20, seed = 2026) {
  set.seed(seed)
  p <- length(cechy)
  siatka <- data.frame(
    mtry = sample(seq(2, p), n_konfiguracji, replace = TRUE),
    min_node_size = sample(c(1, 3, 5, 10, 20, 40), n_konfiguracji, replace = TRUE),
    sample_fraction = round(runif(n_konfiguracji, 0.5, 1), 2))
  siatka$rmse_walidacja <- vapply(seq_len(nrow(siatka)), function(i) {
    mean(vapply(LATA_STROJENIA, function(r) {
      tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
      rmse(te$dep, rf_dopasuj(tr, te, cechy, siatka[i, ], n_drzew = 300))
    }, numeric(1)))
  }, numeric(1))
  siatka[which.min(siatka$rmse_walidacja), ]
}

# strojenie Geographical RF
strojenie_grf <- function(d, cechy, n_konfiguracji = 10, seed = 2026) {
  set.seed(seed)
  siatka <- data.frame(
    k = sample(c(15, 20, 30, 50, 80), n_konfiguracji, replace = TRUE),
    waga_lokalna = sample(c(0.25, 0.5, 0.75), n_konfiguracji, replace = TRUE),
    min_node_size = sample(c(3, 5, 10, 20), n_konfiguracji, replace = TRUE))
  siatka$rmse_walidacja <- vapply(seq_len(nrow(siatka)), function(i) {
    mean(vapply(LATA_STROJENIA, function(r) {
      tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
      rmse(te$dep, grf_predykcja(tr, te, cechy, k = siatka$k[i],
                                 waga_lokalna = siatka$waga_lokalna[i],
                                 min_node_size = siatka$min_node_size[i]))
    }, numeric(1)))
  }, numeric(1))
  siatka[which.min(siatka$rmse_walidacja), ]
}

# XGBoost within (hybryda FE)
xgb_within <- function(train, test, cechy, cfg) {
  zmienne <- setdiff(cechy, c("rok", "x", "y", "odl_stolica_km", "sr_dep_hist"))
  srednie <- train %>% group_by(kod_powiatu) %>%
    summarise(across(all_of(c("dep", zmienne)), mean, .names = "m_{.col}"),
              .groups = "drop")
  odchyl <- function(df) {
    df <- left_join(df, srednie, by = "kod_powiatu")
    for (v in zmienne) df[[v]] <- df[[v]] - df[[paste0("m_", v)]]
    df
  }
  tr <- odchyl(train); te <- odchyl(test)
  tr$dep <- tr$dep - tr$m_dep
  cechy_w <- c("rok", zmienne)
  te$m_dep + xgb_przewidz(xgb_dopasuj(tr, cechy_w, cfg), te, cechy_w)
}

# Geographical Random Forest
grf_predykcja <- function(train, test, cechy, k = 30, waga_lokalna = 0.5,
                          min_node_size = 5) {
  rf <- function(df, n) ranger::ranger(x = as.data.frame(df[, cechy]), y = df$dep,
                                       num.trees = n, min.node.size = min_node_size,
                                       seed = 1, num.threads = NTHREAD)
  glob <- rf(train, 500)
  p_glob <- as.numeric(predict(glob, as.data.frame(test[, cechy]))$predictions)
  cent <- train %>% distinct(kod_powiatu, x, y)
  p_lok <- p_glob
  for (kod in unique(test$kod_powiatu)) {
    ti <- which(test$kod_powiatu == kod)
    d2 <- (cent$x - test$x[ti[1]])^2 + (cent$y - test$y[ti[1]])^2
    sasiedzi <- cent$kod_powiatu[order(d2)[seq_len(min(k, nrow(cent)))]]
    lok <- rf(train[train$kod_powiatu %in% sasiedzi, ], 200)
    p_lok[ti] <- as.numeric(predict(lok, as.data.frame(test[ti, cechy]))$predictions)
  }
  waga_lokalna * p_lok + (1 - waga_lokalna) * p_glob
}

# odporność wyboru modelu
ocena_wyboru_modelu <- function(pred) {
  pred <- pred %>% mutate(kod_powiatu = as.character(kod_powiatu), e2 = (dep - pred)^2)
  roczne <- pred %>% group_by(model, rok) %>% summarise(rmse = sqrt(mean(e2)), .groups = "drop")
  lata <- sort(unique(pred$rok))
  wybor <- bind_rows(lapply(lata[-1], function(r) {
    h <- roczne %>% filter(rok < r) %>% group_by(model) %>% summarise(rmse_hist = mean(rmse), .groups = "drop") %>%
      arrange(rmse_hist)
    data.frame(rok = r, wybrany = h$model[1], rmse_lat_wczesniejszych = h$rmse_hist[1],
               rmse_w_roku = roczne$rmse[roczne$model == h$model[1] & roczne$rok == r])
  }))
  proc <- bind_rows(lapply(seq_len(nrow(wybor)), function(i)
    pred %>% filter(rok == wybor$rok[i], model == wybor$wybrany[i]))) %>%
    mutate(model = "Procedura: wybór zagnieżdżony")
  E <- bind_rows(pred %>% filter(rok %in% wybor$rok), proc)
  W <- E %>% select(kod_powiatu, rok, model, e2) %>% tidyr::pivot_wider(names_from = model, values_from = e2)
  dm <- function(a, b, dane) {
    t <- test_dm(dane, dane[[a]] - dane[[b]])
    c(roznica = t$srednia_roznica, p = t$p)
  }
  tab_z <- E %>% group_by(model, rok) %>% summarise(r = sqrt(mean(e2)), .groups = "drop") %>%
    group_by(model) %>% summarise(rmse = mean(r), .groups = "drop") %>% arrange(rmse)
  d_fe <- dm("Procedura: wybór zagnieżdżony", "FE panelowy", W)
  d_en <- dm("Procedura: wybór zagnieżdżony", "Elastic net", W)
  attr_z <- data.frame(porownanie = c("procedura vs FE panelowy", "procedura vs Elastic net"),
                       srednia_roznica = c(d_fe[1], d_en[1]), p = c(d_fe[2], d_en[2]))
  sel <- roczne %>% filter(rok <= 2022) %>% group_by(model) %>% summarise(rmse_2019_2022 = mean(rmse), .groups = "drop")
  ho <- roczne %>% filter(rok >= 2023) %>% group_by(model) %>% summarise(rmse_2023_2024 = mean(rmse), .groups = "drop")
  holdout <- left_join(sel, ho, by = "model") %>% arrange(rmse_2019_2022)
  W2 <- pred %>% filter(rok >= 2023) %>% select(kod_powiatu, rok, model, e2) %>%
    tidyr::pivot_wider(names_from = model, values_from = e2)
  d_ho <- dm(holdout$model[1], "FE panelowy", W2)
  zapisz(wybor, "wybor_modelu_zagniezdzony.csv")
  zapisz(tab_z, "wybor_modelu_zagniezdzony_rmse.csv")
  zapisz(rbind(attr_z, data.frame(porownanie = paste(holdout$model[1], "vs FE panelowy (2023-2024)"),
                                     srednia_roznica = d_ho[1], p = d_ho[2])), "wybor_modelu_testy.csv")
  zapisz(holdout, "wybor_modelu_holdout_2023_2024.csv")
  invisible(list(wybor = wybor, zagniezdzony = tab_z, holdout = holdout))
}

# test odporności: 13 modeli vs FE
porownanie_modeli_ml <- function(panel, coords, lata_testowe = 2019:2024,
                                 sdm = NULL) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- dodaj_sr_dep_hist(P$d, panel)
  cechy <- P$cechy
  cechy_sr <- c(cechy, "sr_dep_hist")
  cechy_w <- character(0)
  if (!is.null(sdm)) {
    cechy_w <- setdiff(names(sdm), c("kod_powiatu", "rok"))
    d <- d %>% left_join(sdm, by = c("kod_powiatu", "rok")) %>%
      filter(if_all(all_of(cechy_w), is.finite))
  }

  cfg_xgb <- strojenie_xgb_losowe(d, cechy)
  cfg_mlp <- strojenie_mlp(d, cechy_sr)
  message(sprintf("MLP: size = %d, decay = %g", cfg_mlp$size, cfg_mlp$decay))
  cfg_rf <- strojenie_rf(d, cechy_sr)
  cfg_grf <- strojenie_grf(d, cechy_sr)
  en_s <- enet_dopasuj(d %>% filter(rok <= max(LATA_STROJENIA)), cechy_sr)
  strojenie_tab <- data.frame(
    model = c("XGBoost dostrojony", "Random Forest", "Geographical Random Forest",
              "Sieć neuronowa MLP", "Elastic net"),
    metoda = c("random search", "random search", "random search", "random search",
               "siatka α × pełna ścieżka λ"),
    konfiguracje = c(nrow(cfg_xgb$siatka), 20, 10, 20,
                     paste(length(ENET_ALPHA), "× ok. 100")),
    wybrane = c(
      with(cfg_xgb$siatka[1, ], sprintf("max_depth=%d, eta=%.4f, min_child_weight=%.2f, subsample=%.2f, colsample=%.2f, lambda=%.3f, alpha=%.3f, gamma=%.2f, nrounds=%d",
                                        as.integer(max_depth), eta, min_child_weight, subsample, colsample_bytree, lambda, alpha, gamma, as.integer(nrounds))),
      with(cfg_rf, sprintf("mtry=%d, min.node.size=%d, sample.fraction=%.2f", mtry, min_node_size, sample_fraction)),
      with(cfg_grf, sprintf("k=%d sąsiadów, waga lokalna=%.2f, min.node.size=%d", k, waga_lokalna, min_node_size)),
      with(cfg_mlp, sprintf("neurony=%d, decay=%g", size, decay)),
      sprintf("alpha=%.1f, lambda=%.4f", en_s$alpha, en_s$s)),
    rmse_walidacja_2017_2018 = c(cfg_xgb$siatka$rmse_walidacja[1], cfg_rf$rmse_walidacja,
                                 cfg_grf$rmse_walidacja, cfg_mlp$rmse_walidacja, NA))
  zapisz(strojenie_tab, "strojenie_modeli_ml.csv")

  xgb_cfg <- function(train, test, cechy, cfg) {
    predykcja_xgb(train, test, cechy, cfg)
  }
  pred_rf <- function(train, test, cechy) rf_dopasuj(train, test, cechy, cfg_rf)
  pred_enet <- function(train, test, cechy) enet_przewidz(enet_dopasuj(train, cechy), test)
  d_det <- przygotuj_dane_xgb_determinanty(panel, coords)
  pred_hybryda <- function(train, test, cechy, rok_test) {
    pr <- progi_ale(d_det$d %>% filter(rok < rok_test), d_det$cechy)
    pred_enet(dodaj_progi(train, pr), dodaj_progi(test, pr),
              c(cechy, paste0("prog_", pr$cecha)))
  }

  pred <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    p_fe <- predykcja_fe(train, test, cechy)
    p_xgb_sr <- predykcja_xgb(train, test, cechy_sr)
    p <- list(
      `FE panelowy` = p_fe,
      `XGBoost` = predykcja_xgb(train, test, cechy),
      `XGBoost dostrojony (random search)` = xgb_cfg(train, test, cechy, cfg_xgb),
      `XGBoost + średnia powiatu` = p_xgb_sr,
      `XGBoost within (hybryda FE)` = xgb_within(train, test, cechy, cfg_xgb),
      `Sieć neuronowa MLP` = mlp_dopasuj(train, test, cechy_sr,
                                         cfg_mlp$size, cfg_mlp$decay),
      `Random Forest` = pred_rf(train, test, cechy_sr),
      `Geographical Random Forest` = grf_predykcja(train, test, cechy_sr, k = cfg_grf$k,
                                                   waga_lokalna = cfg_grf$waga_lokalna,
                                                   min_node_size = cfg_grf$min_node_size),
      `Elastic net` = pred_enet(train, test, cechy_sr),
      `Hybryda: elastic net + progi z ALE` = pred_hybryda(train, test, cechy_sr, rok_test),
      `Ensemble (FE + XGBoost)/2` = (p_fe + p_xgb_sr) / 2,
      `poprzedni rok` = test$dep_lag1
    )
    if (length(cechy_w) > 0) {
      p[["XGBoost + cechy SDM (W·X, W·y)"]] <-
        predykcja_xgb(train, test, c(cechy_sr, cechy_w))
      p[["Elastic net + cechy SDM (W·X, W·y)"]] <-
        pred_enet(train, test, c(cechy_sr, cechy_w))
    }
    bind_rows(lapply(names(p), function(nm)
      data.frame(kod_powiatu = test$kod_powiatu, rok = rok_test,
                 dep = test$dep, model = nm, pred = p[[nm]])))
  })
  zapisz(pred, "porownanie_modeli_ml_predykcje.csv")

  ref <- pred %>% filter(model == "FE panelowy") %>%
    select(kod_powiatu, rok, p_fe = pred)
  dm <- pred %>% filter(model != "FE panelowy") %>%
    left_join(ref, by = c("kod_powiatu", "rok")) %>%
    mutate(roznica = (dep - pred)^2 - (dep - p_fe)^2) %>%
    group_by(model) %>%
    group_modify(~ {
      t <- test_dm(.x, .x$roznica)
      data.frame(dm_srednia_roznica = t$srednia_roznica, dm_p = t$p)
    }) %>% ungroup() %>%
    mutate(dm_p_holm = p.adjust(dm_p, method = "holm"))
  hyb <- pred %>% filter(model %in% c("Elastic net", "Hybryda: elastic net + progi z ALE")) %>%
    select(kod_powiatu, rok, dep, model, pred) %>%
    tidyr::pivot_wider(names_from = model, values_from = pred)
  hyb$roznica <- (hyb$dep - hyb[["Hybryda: elastic net + progi z ALE"]])^2 -
    (hyb$dep - hyb[["Elastic net"]])^2
  t_h <- test_dm(hyb, hyb$roznica)
  zapisz(data.frame(porownanie = "Hybryda vs elastic net (prognoza)",
                    srednia_roznica = t_h$srednia_roznica, p = t_h$p, lat_lepsza = t_h$lat_lepszy),
         "prognoza_dm_hybryda_vs_enet.csv")

  roczne <- pred %>% group_by(model, rok) %>%
    summarise(r = rmse(dep, pred), .groups = "drop")
  r_fe <- roczne %>% filter(model == "FE panelowy") %>% select(rok, r_fe = r)
  tabela <- roczne %>% left_join(r_fe, by = "rok") %>%
    group_by(model) %>%
    summarise(rmse_srednie = mean(r), rmse_sd = sd(r),
              lat_lepszy_od_FE = sum(r < r_fe), .groups = "drop") %>%
    left_join(dm, by = "model") %>%
    arrange(rmse_srednie)
  zapisz(tabela, "porownanie_modeli_ml.csv")
  ocena_wyboru_modelu(pred)
  attr(tabela, "mlp") <- cfg_mlp
  attr(tabela, "predykcje") <- pred
  tabela
}

# krzywa ALE
ale_cecha <- function(model, X, zmienna, n_bins = 10) {
  v1 <- if (paste0(zmienna, "_lag1") %in% names(X)) paste0(zmienna, "_lag1") else zmienna
  v2 <- paste0(zmienna, "_lag2")
  ma_lag2 <- v2 %in% names(X)
  krawedzie <- unique(unname(quantile(X[[v1]], seq(0, 1, length.out = n_bins + 1))))
  kosz <- cut(X[[v1]], krawedzie, include.lowest = TRUE, labels = FALSE)
  przewidz <- function(D) as.numeric(predict(model, as.matrix(D)))
  K <- length(krawedzie) - 1
  delta <- numeric(K); n <- integer(K)
  for (k in seq_len(K)) {
    i <- which(kosz == k); n[k] <- length(i)
    if (n[k] == 0) next
    ustaw <- function(wartosc) {
      D <- X[i, , drop = FALSE]
      przes <- wartosc - D[[v1]]
      D[[v1]] <- wartosc
      if (ma_lag2) D[[v2]] <- D[[v2]] + przes
      D
    }
    delta[k] <- mean(przewidz(ustaw(krawedzie[k + 1])) - przewidz(ustaw(krawedzie[k])))
  }
  ale <- c(0, cumsum(delta))
  srodki <- (ale[-1] + ale[-length(ale)]) / 2
  ale <- ale - sum(n * srodki) / sum(n)
  data.frame(cecha = zmienna, x = krawedzie, ale = ale, n_w_koszu = c(n, NA))
}

# ocena nieliniowości i progu
ocena_nieliniowosci <- function(krzywa) {
  x <- krzywa$x; y <- krzywa$ale
  lin <- lm(y ~ x)
  r2_lin <- if (var(y) > 0) summary(lin)$r.squared else 1
  kandydaci <- x[-c(1, 2, length(x) - 1, length(x))]
  najlepszy <- NULL
  for (b in kandydaci) {
    m <- lm(y ~ x + pmax(x - b, 0))
    if (is.null(najlepszy) || deviance(m) < deviance(najlepszy$m)) najlepszy <- list(m = m, b = b)
  }
  cf <- coef(najlepszy$m)
  data.frame(cecha = krzywa$cecha[1],
             zakres_efektu = diff(range(y)),
             r2_liniowe = r2_lin,
             prog = najlepszy$b,
             nachylenie_przed = cf[2], nachylenie_po = cf[2] + cf[3],
             r2_lamane = if (var(y) > 0) summary(najlepszy$m)$r.squared else 1,
             row.names = NULL)
}

# nieliniowości (ALE)
analiza_nieliniowosci <- function(panel, coords) {
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  model <- xgb_dopasuj(P$d, P$cechy, cfg_det_add())
  X <- as.data.frame(P$d[, P$cechy])
  zmienne <- c(names(PREDYKTORY_PANEL), cechy_statyczne(P$d))
  krzywe <- bind_rows(lapply(zmienne, function(v) ale_cecha(model, X, v)))
  ocena <- bind_rows(lapply(split(krzywe, krzywe$cecha), ocena_nieliniowosci)) %>%
    arrange(desc(zakres_efektu))
  zapisz(krzywe, "nieliniowosci_ale.csv")
  zapisz(ocena, "nieliniowosci_ocena.csv")

  kol <- krzywe %>% mutate(etykieta = factor(etykieta(cecha),
                                             levels = etykieta(ocena$cecha)))
  progi <- ocena %>% filter(r2_liniowe < 0.9) %>%
    mutate(etykieta = factor(etykieta(cecha), levels = levels(kol$etykieta)))
  p <- ggplot(kol, aes(x, ale)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    geom_vline(data = progi, aes(xintercept = prog), linetype = "dashed",
               colour = "#b2182b") +
    geom_line(linewidth = 1, colour = "#2166ac") + geom_point(size = 1.3, colour = "#2166ac") +
    facet_wrap(~etykieta, scales = "free_x", ncol = 4) +
    labs(title = "Nieliniowości: efekty ALE w modelu determinantów (XGBoost, peryferie)",
         subtitle = "Oś Y: wpływ na roczną zmianę ludności [‰]; czerwona linia = wykryty próg (gdy R² liniowe < 0,9)",
         x = "wartość cechy (rok t−1)", y = "efekt ALE [‰]") +
    theme_minimal(base_size = 10) +
    theme(plot.title = element_text(face = "bold"))
  ggsave(file.path(OUT, "rys_nieliniowosci_ale.png"), p, width = 12, height = 7.5, dpi = 150)
  ocena
}

# walidacja przestrzenno-czasowa
walidacja_przestrzenna <- function(panel, coords, granice, n_blokow = 10) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d; cechy <- P$cechy
  set.seed(1)
  cent <- d %>% distinct(kod_powiatu, x, y)
  cent$blok <- kmeans(cent[, c("x", "y")], n_blokow, nstart = 25)$cluster
  d$blok <- cent$blok[match(d$kod_powiatu, cent$kod_powiatu)]
  d$fold_losowy <- sample(rep(seq_len(n_blokow), length.out = nrow(d)))

  modele <- list(
    `XGBoost` = function(tr, te) predykcja_xgb(tr, te, cechy),
    `Elastic net` = function(tr, te) enet_przewidz(enet_dopasuj(tr, cechy), te),
    `OLS (pooled)` = function(tr, te) {
      m <- lm(as.formula(paste("dep ~", paste(cechy, collapse = " + "))), data = tr)
      as.numeric(predict(m, te))
    },
    `poprzedni rok` = function(tr, te) te$dep_lag1
  )
  schematy <- list(
    `losowy (obserwacje)` = function(k) list(tr = d$fold_losowy != k, te = d$fold_losowy == k),
    `przestrzenny blokowy` = function(k) list(tr = d$blok != k, te = d$blok == k),
    `przestrzenno-czasowy` = function(k) list(tr = d$blok != k & d$rok < 2019,
                                              te = d$blok == k & d$rok >= 2019)
  )
  pred <- bind_rows(lapply(names(schematy), function(s) {
    bind_rows(lapply(seq_len(n_blokow), function(k) {
      idx <- schematy[[s]](k)
      tr <- d[idx$tr, ]; te <- d[idx$te, ]
      if (nrow(te) == 0) return(NULL)
      bind_rows(lapply(names(modele), function(mn)
        data.frame(schemat = s, model = mn, dep = te$dep, pred = modele[[mn]](tr, te))))
    }))
  }))
  wynik <- pred %>% group_by(schemat, model) %>%
    summarise(rmse = rmse(dep, pred), mae = mae(dep, pred), n = n(), .groups = "drop")
  zapisz(wynik, "walidacja_przestrzenna.csv")

  g <- merge(granice, cent %>% select(kod_powiatu, blok), by = "kod_powiatu")
  p <- ggplot() +
    geom_sf(data = granice[, "geometry"], fill = "grey92", colour = NA) +
    geom_sf(data = g, aes(fill = factor(blok)), colour = "white", linewidth = 0.1) +
    scale_fill_brewer(palette = "Paired", name = "blok") +
    labs(title = "Bloki przestrzenne walidacji (k-means na centroidach powiatów)") +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))
  ggsave(file.path(OUT, "mapa_bloki_walidacji.png"), p, width = 7.5, height = 6, dpi = 150)
  wynik
}

# ETAP: strojenie XGBoost
etap_strojenie_xgb <- function(dane) {
  strojenie <- strojenie_xgb_panel(dane$panel, coords = NULL)
  KONFIG_XGB$prognoza <- strojenie$config
  P_det <- przygotuj_dane_xgb_determinanty(dane$panel, dane$coords)
  rs_det <- xgb_random_search(P_det$d, P_det$cechy, plik = "strojenie_xgb_determinanty.csv")
  KONFIG_XGB$determinanty <- rs_det[c("params", "nrounds")]
  hp <- c("max_depth", "eta", "min_child_weight", "subsample", "colsample_bytree", "lambda", "alpha", "gamma")
  s1 <- rs_det$siatka[rs_det$siatka$max_depth == 1, ][1, ]
  KONFIG_XGB$addytywny <- list(params = modifyList(XGB_PARAMS, as.list(s1[hp])),
                               nrounds = as.integer(s1$nrounds))
  zapisz(s1, "strojenie_xgb_determinanty_addytywny.csv")
  zapisz(strojenie$wyniki, "strojenie_xgb_peryferie.csv")
  invisible(strojenie)
}

# ETAP: GW-XGBoost
etap_gwxgb <- function(dane) {
  G <- przygotuj_gw(dane$panel, dane$coords)
  message(sprintf("GW-XGBoost: %d powiatów, %d obserwacji", nrow(G$cent), nrow(G$d)))
  cv <- wybierz_pasmo(G)
  k_op <- with(cv[is.finite(cv$k), ], k[which.min(rmse_cv)])  # najlepsze skończone k
  loc <- gwxgb_lokalne(G, k_op)
  zapisz(loc, "gwxgb_lokalne_shap.csv")
  testy <- gwxgb_lokalne_permutacje(G, k_op, n_permutacji = 99)
  zapisz(testy, "gwxgb_lokalne_testy_permutacyjne.csv")
  wykresy_gw(loc, dane$granice)
  list(lokalne = loc, testy = testy, pasmo = k_op)
}

# ETAP: uczenie maszynowe
etap_ml <- function(dane) {
  panel <- dane$panel; coords <- dane$coords
  gw <- if (is.null(coords)) NULL else etap_gwxgb(dane)
  xgb_panel <- uruchom_xgb_panel(panel, coords)
  zapisz(xgb_panel$ocena, "xgb_panel_ocena.csv")
  zapisz(xgb_panel$predykcje, "xgb_panel_predykcje.csv")
  benchmark <- ocena_modeli_panelowych(panel, coords, lata_testowe = 2019:2024)
  zapisz(benchmark, "porownanie_modeli_panelowych.csv")
  zapisz(attr(benchmark, "wyniki_roczne"), "porownanie_modeli_panelowych_lata.csv")
  warianty <- ocena_xgb_determinantow(panel, coords, lata_testowe = 2019:2024)
  zapisz(warianty, "porownanie_xgb_demograficzny_strukturalny.csv")
  zapisz(attr(warianty, "wyniki_roczne"), "porownanie_xgb_demograficzny_strukturalny_lata.csv")
  zapisz(attr(warianty, "dm"), "determinanty_dm.csv")
  zapisz(attr(warianty, "progi"), "progi_ale_stabilnosc.csv")
  inter <- ocena_interakcji(panel, coords)
  zapisz(inter$ranking %>% mutate(udzial_interakcji_ogolem = inter$udzial), "interakcje_ranking.csv")
  zapisz(inter$walidacja, "interakcje_walidacja.csv")
  zapisz(inter$pary_okna, "interakcje_pary_okna.csv")
  waznosc <- porownanie_waznosci_modeli(panel, coords)
  zapisz(waznosc, "waznosc_cech_enet_vs_xgb.csv")
  zapisz(attr(waznosc, "spearman"), "waznosc_cech_spearman.csv")
  wykres_waznosci_porownanie(waznosc)
  importance <- ocena_permutacyjna_determinantow(panel, coords, lata_testowe = 2019:2024,
                                                 n_permutacji = 3)
  zapisz(importance, "xgb_permutation_importance.csv")
  zapisz(attr(importance, "wyniki_roczne"), "xgb_permutation_importance_lata.csv")
  zapisz(bootstrap_istotnosci_importance(attr(importance, "wyniki_roczne"), n_boot = 1000),
         "xgb_importance_bootstrap.csv")
  wykres_waznosci_xgb(importance)
  antyprzeuczenie <- walidacja_antyprzeuczeniowa_xgb(panel, coords, lata_testowe = 2019:2024)
  zapisz(antyprzeuczenie$podsumowanie, "walidacja_antyprzeuczeniowa_xgb.csv")
  zapisz(antyprzeuczenie$foldy, "walidacja_antyprzeuczeniowa_xgb_lata.csv")
  q90_xgb <- q90_bledow_xgb(panel, coords, lata_testowe = 2019:2024, poziom = 0.90)
  if (!is.null(coords)) {
    zapisz(ocena_autokorelacji_przestrzennej(panel, coords, lata_testowe = 2019:2024, k = 8,
                                             n_permutacji = 199),
           "autokorelacja_przestrzenna_xgb.csv")
    przestrzenny <- ocena_xgb_przestrzennego(panel, coords, lata_testowe = 2019:2024, k = 8)
    zapisz(przestrzenny, "porownanie_xgb_przestrzenny.csv")
    zapisz(attr(przestrzenny, "wyniki_roczne"), "porownanie_xgb_przestrzenny_lata.csv")
  }
  por_ml <- porownanie_modeli_ml(panel, coords, sdm = cechy_sdm(dane$panel_all, dane$granice))
  list(gw = gw, benchmark = benchmark, porownanie_ml = por_ml, q90_xgb = q90_xgb)
}

# ETAP: nieliniowości i walidacja przestrzenna
etap_nieliniowosci_i_walidacja <- function(dane) {
  list(nieliniowosci = analiza_nieliniowosci(dane$panel, dane$coords),
       walidacja = walidacja_przestrzenna(dane$panel, dane$coords, dane$granice))
}

# 4. PROGNOZA ----------------------------------------------------------------

# elastic net: lata walidacji
enet_lata_walidacji <- function(lata) {
  lata <- sort(unique(lata))
  kandydaci <- tail(lata, ENET_LATA_WALIDACJI)
  kandydaci[vapply(kandydaci, function(v) sum(lata < v) >= ENET_MIN_LAT_UCZACYCH, logical(1))]
}

# elastic net: RMSE siatki lambda
enet_rmse_siatki <- function(X, y, rok, alpha, lata_wal) {
  siatka <- glmnet::glmnet(X, y, alpha = alpha)$lambda
  rmse <- sapply(lata_wal, function(v) {
    ucz <- rok < v; wal <- rok == v
    m <- glmnet::glmnet(X[ucz, , drop = FALSE], y[ucz], alpha = alpha, lambda = siatka)
    sqrt(colMeans((y[wal] - predict(m, X[wal, , drop = FALSE]))^2))
  })
  list(lambda = siatka, rmse = rowMeans(matrix(rmse, nrow = length(siatka))))
}

# elastic net: dopasowanie
enet_dopasuj <- function(train, cechy) {
  X <- as.matrix(train[, cechy]); y <- train$dep
  lata_wal <- enet_lata_walidacji(train$rok)
  najlepszy <- list(rmse = Inf, alpha = 0.5, lambda = NULL)
  if (length(lata_wal) > 0) {
    for (a in ENET_ALPHA) {
      w <- enet_rmse_siatki(X, y, train$rok, a, lata_wal)
      if (min(w$rmse) < najlepszy$rmse)
        najlepszy <- list(rmse = min(w$rmse), alpha = a, lambda = w$lambda[which.min(w$rmse)])
    }
  }
  m <- glmnet::glmnet(X, y, alpha = najlepszy$alpha)
  s <- if (is.null(najlepszy$lambda)) min(m$lambda) else najlepszy$lambda
  list(model = m, s = s, alpha = najlepszy$alpha, cechy = cechy, lata_walidacji = lata_wal)
}

# elastic net: prognoza
enet_przewidz <- function(fit, dane) {
  as.numeric(predict(fit$model, as.matrix(dane[, fit$cechy]), s = fit$s))
}

# średnia historyczna dep
dodaj_sr_dep_hist <- function(d, panel) {
  hist <- panel %>% filter(rok >= ROK_OD_SR_DEP) %>%
    arrange(kod_powiatu, rok) %>% group_by(kod_powiatu) %>%
    mutate(sr_dep_hist = dplyr::lag(cummean(dep))) %>% ungroup() %>%
    select(kod_powiatu, rok, sr_dep_hist)
  d %>% select(-any_of("sr_dep_hist")) %>%
    left_join(hist, by = c("kod_powiatu", "rok")) %>%
    filter(is.finite(sr_dep_hist))
}

# kalibracja przedziałów wg horyzontu
kalibracja_horyzontow_prognozy <- function(panel, coords, lata_startu = LATA_STARTU_KALIBRACJI,
                                           horyzont_max = 6, poziom = 0.90) {
  rok_ostatni <- max(panel$rok)
  bledy <- bind_rows(lapply(lata_startu, function(T) {
    koniec <- min(T + horyzont_max, rok_ostatni)
    if (koniec <= T) return(NULL)
    prognoza_do_2030(panel %>% filter(rok <= T), coords, rok_koncowy = koniec,
                     model_typ = "enet")$prognoza %>%
      select(kod_powiatu, rok, pred = prognoza_zmiany_ludnosci_1000) %>%
      inner_join(panel %>% select(kod_powiatu, rok, dep), by = c("kod_powiatu", "rok")) %>%
      mutate(rok_startu = T, horyzont = rok - T, blad = dep - pred)
  }))
  kwantyle <- bledy %>% group_by(horyzont) %>%
    summarise(q_empiryczny = unname(quantile(abs(blad), poziom, type = 8, na.rm = TRUE)),
              bias = mean(blad, na.rm = TRUE), n = n(),
              lata_startu = n_distinct(rok_startu), .groups = "drop") %>%
    arrange(horyzont) %>% mutate(q90 = cummax(q_empiryczny))
  list(kwantyle = kwantyle, bledy = bledy)
}

# wrażliwość: bez cechy rok
porownaj_prognoze_bez_roku <- function(panel, coords, prognoza_z_rokiem, q90,
                                       lata_testowe = 2019:2024) {
  prognoza_bez <- prognoza_do_2030(panel, coords, q90 = q90, model_typ = "enet",
                                   bez_cech = "rok")$prognoza
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- dodaj_sr_dep_hist(P$d, panel)
  cechy <- c(P$cechy, "sr_dep_hist")
  rmse_walidacji <- function(cechy) mean(walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test)
    data.frame(rmse = rmse(test$dep, enet_przewidz(enet_dopasuj(train, cechy), test))))$rmse)
  rk_z <- ranking_ryzyka_depopulacji(prognoza_z_rokiem)
  rk_b <- ranking_ryzyka_depopulacji(prognoza_bez)
  zg <- inner_join(rk_z %>% select(kod_powiatu, r_z = ranking_ryzyka),
                   rk_b %>% select(kod_powiatu, r_b = ranking_ryzyka), by = "kod_powiatu")
  wynik <- data.frame(
    wariant = c("z cechą rok (główny)", "bez cechy rok"),
    rmse_walidacji_2019_2024 = c(rmse_walidacji(cechy), rmse_walidacji(setdiff(cechy, "rok"))),
    srednia_zmiana_2025_2030_pct = c(mean(rk_z$skumulowana_zmiana_2025_2030_pct),
                                     mean(rk_b$skumulowana_zmiana_2025_2030_pct)),
    srednia_prognoza_2030 = c(mean(prognoza_z_rokiem$prognoza_zmiany_ludnosci_1000[prognoza_z_rokiem$rok == 2030]),
                              mean(prognoza_bez$prognoza_zmiany_ludnosci_1000[prognoza_bez$rok == 2030])),
    korelacja_spearmana_rankingow = cor(zg$r_z, zg$r_b, method = "spearman"),
    wspolne_w_top20 = sum(zg$r_z <= 20 & zg$r_b <= 20))
  zapisz(wynik, "prognoza_bez_cechy_rok.csv")
  wynik
}

# wrażliwość: stałe predyktory
porownaj_sciezki_predyktorow <- function(panel, coords, prognoza_trend, q90) {
  prognoza_stale <- prognoza_do_2030(panel, coords, q90 = q90, model_typ = "enet",
                                     sciezka_predyktorow = "stale")$prognoza
  rk <- list(trend = ranking_ryzyka_depopulacji(prognoza_trend),
             stale = ranking_ryzyka_depopulacji(prognoza_stale))
  zg <- inner_join(rk$trend %>% select(kod_powiatu, r_trend = ranking_ryzyka),
                   rk$stale %>% select(kod_powiatu, r_stale = ranking_ryzyka), by = "kod_powiatu")
  wynik <- bind_rows(lapply(names(rk), function(w) data.frame(
    wariant = c(trend = "trend z lat 2022-2024 (główny)", stale = "stałe predyktory (poziom 2024)")[[w]],
    srednia_zmiana_2025_2030_pct = mean(rk[[w]]$skumulowana_zmiana_2025_2030_pct),
    min_zmiana_pct = min(rk[[w]]$skumulowana_zmiana_2025_2030_pct),
    max_zmiana_pct = max(rk[[w]]$skumulowana_zmiana_2025_2030_pct)))) %>%
    mutate(korelacja_spearmana_rankingow = cor(zg$r_trend, zg$r_stale, method = "spearman"),
           wspolne_w_top20 = sum(zg$r_trend <= 20 & zg$r_stale <= 20))
  zapisz(wynik, "prognoza_warianty_predyktorow.csv")
  zapisz(prognoza_stale, "prognoza_stale_predyktory.csv")
  wynik
}

# prognoza rekurencyjna do 2030
prognoza_do_2030 <- function(panel, coords = NULL, rok_koncowy = 2030,
                             q90 = NA_real_, model_typ = c("enet", "xgb"),
                             sciezka_predyktorow = c("trend", "stale"),
                             bez_cech = character(0)) {
  model_typ <- match.arg(model_typ)
  sciezka_predyktorow <- match.arg(sciezka_predyktorow)
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- dodaj_sr_dep_hist(P$d, panel)
  cechy <- if (model_typ == "enet") c(P$cechy, "sr_dep_hist") else P$cechy
  cechy <- setdiff(cechy, bez_cech)
  preds <- names(PREDYKTORY_PANEL)
  rok_ostatni <- max(panel$rok, na.rm = TRUE)
  if (rok_koncowy <= rok_ostatni) {
    stop("Rok końcowy prognozy musi być późniejszy niż ostatni rok danych.")
  }

  if (model_typ == "enet") {
    fit <- enet_dopasuj(d, cechy)
    przewidz <- function(X) enet_przewidz(fit, X)
  } else {
    fit <- xgb_dopasuj(d, cechy, cfg_prognoza())
    przewidz <- function(X) xgb_przewidz(fit, X, cechy)
  }

  zakres <- lapply(setNames(preds, preds), function(nm)
    range(panel[[nm]], na.rm = TRUE))
  przytnij <- function(df) {
    for (nm in preds) df[[nm]] <- pmin(pmax(df[[nm]], zakres[[nm]][1]),
                                       zakres[[nm]][2])
    df
  }

  statyczne <- cechy_statyczne(panel)
  stan_t <- panel %>%
    filter(rok == rok_ostatni) %>%
    select(kod_powiatu, klasa, dep, all_of(preds), all_of(statyczne))
  stan_t1 <- stan_t %>% select(kod_powiatu) %>%
    left_join(panel %>% filter(rok == rok_ostatni - 1) %>%
                select(kod_powiatu, dep, all_of(preds)), by = "kod_powiatu")
  hist_dep <- panel %>% filter(rok >= ROK_OD_SR_DEP, is.finite(dep)) %>% group_by(kod_powiatu) %>%
    summarise(suma = sum(dep), n = n(), .groups = "drop")
  hist_dep <- stan_t %>% select(kod_powiatu) %>% left_join(hist_dep, by = "kod_powiatu")

  trendy <- panel %>%
    filter(rok >= rok_ostatni - 2) %>%
    group_by(kod_powiatu) %>%
    summarise(across(all_of(preds), ~ {
      ok <- is.finite(.x)
      if (sum(ok) >= 2) unname(coef(lm(.x[ok] ~ rok[ok]))[2]) else 0
    }, .names = "{.col}_trend"), .groups = "drop")
  trendy <- stan_t %>% select(kod_powiatu) %>% left_join(trendy, by = "kod_powiatu")

  xy <- if (!is.null(coords)) {
    stan_t %>% select(kod_powiatu) %>%
      left_join(coords %>% select(kod, x, y), by = c("kod_powiatu" = "kod"))
  } else data.frame(kod_powiatu = stan_t$kod_powiatu, x = 0, y = 0)

  wyniki <- list()
  for (rok in seq.int(rok_ostatni + 1, rok_koncowy)) {
    X <- data.frame(rok = rok, x = xy$x, y = xy$y,
                    dep_lag1 = stan_t$dep, dep_lag2 = stan_t1$dep,
                    sr_dep_hist = hist_dep$suma / hist_dep$n)
    for (nm in statyczne) X[[nm]] <- stan_t[[nm]]
    for (nm in preds) {
      X[[paste0(nm, "_lag1")]] <- stan_t[[nm]]
      X[[paste0(nm, "_lag2")]] <- stan_t1[[nm]]
    }
    pred <- przewidz(X)
    h <- rok - rok_ostatni
    szer <- if (length(q90) > 1) q90[min(h, length(q90))] else q90 * sqrt(h)
    wyniki[[length(wyniki) + 1L]] <- data.frame(
      kod_powiatu = stan_t$kod_powiatu, rok = rok, klasa = stan_t$klasa,
      prognoza_zmiany_ludnosci_1000 = pred,
      prognoza_dolna_90 = pred - szer,
      prognoza_gorna_90 = pred + szer)
    stan_t1 <- stan_t
    stan_t$dep <- pred
    hist_dep$suma <- hist_dep$suma + pred
    hist_dep$n <- hist_dep$n + 1
    if (sciezka_predyktorow == "trend") {
      for (nm in preds) stan_t[[nm]] <- stan_t[[nm]] + trendy[[paste0(nm, "_trend")]]
      stan_t <- przytnij(stan_t)
    }
  }
  list(prognoza = bind_rows(wyniki), model = fit, model_typ = model_typ)
}

# ranking ryzyka
ranking_ryzyka_depopulacji <- function(prognoza) {
  wymagane <- c(
    "kod_powiatu", "klasa", "rok",
    "prognoza_zmiany_ludnosci_1000",
    "prognoza_dolna_90", "prognoza_gorna_90"
  )
  brakujace <- setdiff(wymagane, names(prognoza))
  if (length(brakujace) > 0) {
    stop("Brak kolumn do rankingu ryzyka: ",
         paste(brakujace, collapse = ", "))
  }
  if (nrow(prognoza) == 0) {
    stop("Brak prognoz do utworzenia rankingu ryzyka.")
  }

  prognoza %>%
    group_by(kod_powiatu, klasa) %>%
    summarise(
      skumulowana_zmiana_2025_2030_pct =
        100 * (prod(1 + prognoza_zmiany_ludnosci_1000 / 1000) - 1),
      prognoza_srednia_2025_2030 =
        mean(prognoza_zmiany_ludnosci_1000, na.rm = TRUE),
      prognoza_2030 = prognoza_zmiany_ludnosci_1000[rok == max(rok)][1],
      dolna_granica_90_2030 = prognoza_dolna_90[rok == max(rok)][1],
      gorna_granica_90_2030 = prognoza_gorna_90[rok == max(rok)][1],
      lata_z_prognoza_ujemna =
        sum(prognoza_zmiany_ludnosci_1000 < 0, na.rm = TRUE),
      najgorsza_prognoza =
        min(prognoza_zmiany_ludnosci_1000, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(skumulowana_zmiana_2025_2030_pct) %>%
    mutate(ranking_ryzyka = row_number())
}

# porównanie klas (380 powiatów)
porownanie_klas <- function(panel_all, coords, granice) {
  trend <- panel_all %>%
    group_by(rok, klasa) %>%
    summarise(mediana_dep = median(dep, na.rm = TRUE),
              udzial_spadkow = mean(dep < 0, na.rm = TRUE),
              .groups = "drop")
  zapisz(trend, "klasy_trend.csv")
  p <- ggplot(trend, aes(rok, mediana_dep, colour = klasa)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_line(linewidth = 1.1) + geom_point() +
    scale_colour_manual(values = KOLORY_KLAS, labels = NAZWY_KLAS, name = NULL) +
    labs(title = "Mediana rocznej zmiany ludności według klasy peryferyjności",
         x = NULL, y = "zmiana ludności / 1000 mieszk.") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  ggsave(file.path(OUT, "rys_klasy_trend.png"), p, width = 9, height = 4.8, dpi = 150)

  m <- przygotuj_macierz(panel_all)
  m$d$klasa <- panel_all$klasa[match(m$d$kod_powiatu, panel_all$kod_powiatu)]
  rhs <- paste(m$zpreds, collapse = " + ")
  fe_klasy <- bind_rows(lapply(levels(m$d$klasa), function(k) {
    mod <- feols(as.formula(paste("dep ~", rhs, "| kod_powiatu + rok")),
                 data = m$d[m$d$klasa == k, ], cluster = ~kod_powiatu)
    data.frame(klasa = k, zmienna = sub("_z$", "", names(coef(mod))),
               beta = unname(coef(mod)), se = unname(se(mod)),
               p = unname(pvalue(mod)), r2_within = r2(mod, "wr2"),
               n = nobs(mod))
  }))
  zapisz(fe_klasy, "klasy_fe_wspolczynniki.csv")

  P <- przygotuj_dane_xgb_panel(panel_all, coords)
  d_k <- dodaj_sr_dep_hist(P$d, panel_all)
  cechy_en <- c(P$cechy, "sr_dep_hist")
  bledy <- bind_rows(lapply(2019:2024, function(rok_test) {
    train <- d_k %>% filter(rok < rok_test)
    test <- d_k %>% filter(rok == rok_test)
    data.frame(kod_powiatu = test$kod_powiatu, rok = rok_test,
               klasa = test$klasa, dep = test$dep,
               `XGBoost` = predykcja_xgb(train, test, P$cechy),
               `Elastic net` = enet_przewidz(enet_dopasuj(train, cechy_en), test),
               `FE panelowy` = predykcja_fe(train, test, P$cechy),
               `poprzedni rok` = test$dep_lag1, check.names = FALSE)
  }))
  ocena <- bledy %>%
    pivot_longer(c(`XGBoost`, `Elastic net`, `FE panelowy`, `poprzedni rok`),
                 names_to = "model", values_to = "pred") %>%
    group_by(klasa, model) %>%
    summarise(rmse = rmse(dep, pred), mae = mae(dep, pred), n = n(),
              .groups = "drop") %>%
    arrange(klasa, rmse)
  zapisz(ocena, "klasy_ocena_modeli.csv")

  rmse_xgb <- rmse(bledy$dep, bledy$XGBoost)
  rmse_en <- rmse(bledy$dep, bledy$`Elastic net`)
  typ_all <- if (rmse_en <= rmse_xgb) "enet" else "xgb"
  kol <- if (typ_all == "enet") "Elastic net" else "XGBoost"
  q90 <- unname(quantile(abs(bledy$dep - bledy[[kol]]), 0.9, type = 8))
  prog <- prognoza_do_2030(panel_all, coords, q90 = q90, model_typ = typ_all)$prognoza
  message(sprintf("Prognoza 380 powiatów: %s (RMSE XGBoost %.3f, elastic net %.3f)",
                  kol, rmse_xgb, rmse_en))
  rank_all <- dolacz_nazwy_powiatow(ranking_ryzyka_depopulacji(prog))
  zapisz(rank_all, "prognoza_wszystkie_powiaty_2030.csv")
  podsum <- rank_all %>%
    group_by(klasa) %>%
    summarise(powiaty = n(),
              srednia_zmiana_2025_2030_pct = mean(skumulowana_zmiana_2025_2030_pct),
              mediana_zmiana_2025_2030_pct = median(skumulowana_zmiana_2025_2030_pct),
              odsetek_ubytek_ponad_5pct = mean(skumulowana_zmiana_2025_2030_pct < -5),
              odsetek_wzrost = mean(skumulowana_zmiana_2025_2030_pct > 0),
              .groups = "drop")
  zapisz(podsum, "klasy_prognoza_podsumowanie.csv")

  g <- merge(granice, rank_all %>% select(kod_powiatu, skumulowana_zmiana_2025_2030_pct),
             by = "kod_powiatu", all.x = TRUE)
  lim <- max(abs(g$skumulowana_zmiana_2025_2030_pct), na.rm = TRUE)
  pm <- ggplot(g) +
    geom_sf(aes(fill = skumulowana_zmiana_2025_2030_pct), colour = "white",
            linewidth = 0.1) +
    scale_fill_distiller(palette = "RdBu", direction = 1, limits = c(-lim, lim),
                         na.value = "grey85",
                         name = "Zmiana\nludności\n2025–2030\n[%]") +
    labs(title = "Mapa przyszłości: prognoza zmiany ludności do 2030 – wszystkie powiaty",
         subtitle = paste0(kol, " uczony na 380 powiatach; czerwony = ubytek, niebieski = wzrost")) +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))
  ggsave(file.path(OUT, "mapa_prognoza_2030_polska.png"), pm,
         width = 8.5, height = 6.5, dpi = 200)

  list(trend = trend, fe = fe_klasy, ocena = ocena, podsumowanie = podsum, model = kol,
       prognoza = rank_all)
}

# typologia rozwoju
typologia_rozwoju <- function(panel_all, prognoza_all, granice) {
  z <- function(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
  rel <- panel_all %>%
    filter(rok >= 2014) %>%
    group_by(rok) %>%
    mutate(z_place = z(wage_rel), z_dochody = z(log(doch_wlasne_pc)),
           z_firmy = z(podmioty_1000), z_bezrob = -z(bezrobocie_rejestrowane)) %>%
    ungroup()
  nachylenie <- function(y, t) {
    ok <- is.finite(y)
    if (sum(ok) < 4) NA_real_ else unname(coef(lm(y[ok] ~ t[ok]))[2])
  }
  trend <- rel %>% group_by(kod_powiatu, klasa) %>%
    summarise(across(c(z_place, z_dochody, z_firmy, z_bezrob),
                     ~ nachylenie(.x, rok), .names = "tr_{.col}"),
              .groups = "drop") %>%
    mutate(trend_gospodarczy = rowMeans(across(starts_with("tr_")), na.rm = TRUE))
  typ <- trend %>%
    inner_join(prognoza_all %>% select(kod_powiatu, nazwa_powiatu,
                                       skumulowana_zmiana_2025_2030_pct),
               by = "kod_powiatu") %>%
    mutate(
      mediana_dep = median(skumulowana_zmiana_2025_2030_pct),
      szybka_depop = skumulowana_zmiana_2025_2030_pct < mediana_dep,
      poprawa = trend_gospodarczy > 0,
      typ = case_when(
        szybka_depop & !poprawa ~ "spirala marginalizacji",
        szybka_depop & poprawa ~ "kurczenie z poprawą gospodarczą",
        !szybka_depop & !poprawa ~ "ryzyko stagnacji",
        TRUE ~ "potencjał rozwojowy"),
      typ = factor(typ, levels = c("spirala marginalizacji", "ryzyko stagnacji",
                                   "kurczenie z poprawą gospodarczą",
                                   "potencjał rozwojowy")))
  zapisz(typ, "typologia_rozwoju.csv")
  tab <- typ %>% count(klasa, typ) %>% group_by(klasa) %>%
    mutate(udzial = n / sum(n)) %>% ungroup()
  zapisz(tab, "typologia_rozwoju_klasy.csv")

  g <- merge(granice, typ %>% select(kod_powiatu, typ), by = "kod_powiatu", all.x = TRUE)
  p <- ggplot(g) +
    geom_sf(aes(fill = typ), colour = "white", linewidth = 0.1) +
    scale_fill_manual(values = c(`spirala marginalizacji` = "#b2182b",
                                 `ryzyko stagnacji` = "#f4a582",
                                 `kurczenie z poprawą gospodarczą` = "#92c5de",
                                 `potencjał rozwojowy` = "#2166ac"),
                      na.value = "grey85", name = NULL, drop = FALSE) +
    labs(title = "Typologia trajektorii rozwoju powiatów",
         subtitle = "Prognoza depopulacji 2025–2030 (vs mediana kraju) × trend pozycji gospodarczej 2014–2024") +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))
  ggsave(file.path(OUT, "mapa_typologia_rozwoju.png"), p, width = 9.8, height = 6.5, dpi = 200)
  list(typ = typ, tab = tab)
}

# prognoza: elastic net vs XGBoost
porownaj_prognozy_modeli <- function(prognoza, prognoza_xgb, q90_enet, q90_xgb) {
  rk_en <- ranking_ryzyka_depopulacji(prognoza)
  rk_xg <- ranking_ryzyka_depopulacji(prognoza_xgb)
  zg <- inner_join(rk_en %>% select(kod_powiatu, en = skumulowana_zmiana_2025_2030_pct,
                                    r_en = ranking_ryzyka),
                   rk_xg %>% select(kod_powiatu, xg = skumulowana_zmiana_2025_2030_pct,
                                    r_xg = ranking_ryzyka), by = "kod_powiatu")
  data.frame(
    model = c("Elastic net (główna)", "XGBoost (porównawcza)"),
    q90 = c(q90_enet, q90_xgb),
    srednia_zmiana_2025_2030_pct = c(mean(zg$en), mean(zg$xg)),
    min_zmiana_pct = c(min(zg$en), min(zg$xg)),
    max_zmiana_pct = c(max(zg$en), max(zg$xg)),
    najnizsza_prognoza_roczna = c(min(prognoza$prognoza_zmiany_ludnosci_1000),
                                  min(prognoza_xgb$prognoza_zmiany_ludnosci_1000)),
    korelacja_spearmana_rankingow = cor(zg$r_en, zg$r_xg, method = "spearman"),
    wspolne_w_top20 = sum(zg$r_en <= 20 & zg$r_xg <= 20))
}

# ETAP: prognoza
etap_prognoza <- function(dane, ml) {
  panel <- dane$panel; coords <- dane$coords
  pred_ml <- attr(ml$porownanie_ml, "predykcje")
  q90_enet <- unname(quantile(
    abs(pred_ml$dep - pred_ml$pred)[pred_ml$model == "Elastic net"], 0.9, type = 8))
  kal <- kalibracja_horyzontow_prognozy(panel, coords)
  zapisz(kal$kwantyle, "kalibracja_horyzontow_prognozy.csv")
  zapisz(kal$bledy, "bledy_horyzontow_prognozy.csv")
  prognoza <- prognoza_do_2030(panel, coords, rok_koncowy = 2030,
                               q90 = kal$kwantyle$q90, model_typ = "enet")$prognoza
  zapisz(prognoza, "prognoza_do_2030.csv")
  prognoza_xgb <- prognoza_do_2030(panel, coords, rok_koncowy = 2030,
                                   q90 = ml$q90_xgb, model_typ = "xgb")$prognoza
  zapisz(prognoza_xgb, "prognoza_xgb_porownawcza.csv")
  zapisz(porownaj_prognozy_modeli(prognoza, prognoza_xgb, q90_enet, ml$q90_xgb),
         "prognoza_porownanie_modeli.csv")
  ranking <- dolacz_nazwy_powiatow(ranking_ryzyka_depopulacji(prognoza))
  zapisz(ranking, "ranking_ryzyka_depopulacji_2030.csv")
  zapisz(head(ranking, 20), "top20_ryzyka_depopulacji_2030.csv")
  wykres_top_ryzyka(ranking)
  porownaj_sciezki_predyktorow(panel, coords, prognoza, kal$kwantyle$q90)
  porownaj_prognoze_bez_roku(panel, coords, prognoza, kal$kwantyle$q90)
  list(prognoza = prognoza, ranking = ranking)
}

# ETAP: porównanie klas
etap_porownanie_klas <- function(dane) {
  porownanie_klas(dane$panel_all, dane$coords, dane$granice)
}

# ETAP: typologia
etap_typologia <- function(dane, klasy) {
  typologia_rozwoju(dane$panel_all, klasy$prognoza, dane$granice)
}

# 5. SCENARIUSZE -------------------------------------------------------------

# scenariusze
SCENARIUSZE <- list(
  `lekarze +20%` = function(df) mutate(df, lekarze_10tys = lekarze_10tys * 1.2),
  `bezrobocie -2 pp` = function(df) mutate(df, bezrobocie_rejestrowane =
                                             pmax(bezrobocie_rejestrowane - 2, 0)),
  `inwestycje +5 pp` = function(df) mutate(df, udzial_wyd_inwest =
                                             udzial_wyd_inwest + 0.05),
  `kanalizacja +10 pp` = function(df) mutate(df, kanalizacja_pct =
                                               pmin(kanalizacja_pct + 10, 100)),
  `dostępność: odległość −20%` = function(df) {
    if ("odl_stolica_km" %in% names(df)) df$odl_stolica_km <- df$odl_stolica_km * 0.8
    df
  },
  `pakiet łączny` = function(df) {
    df <- df %>%
      mutate(lekarze_10tys = lekarze_10tys * 1.2,
             bezrobocie_rejestrowane = pmax(bezrobocie_rejestrowane - 2, 0),
             udzial_wyd_inwest = udzial_wyd_inwest + 0.05,
             kanalizacja_pct = pmin(kanalizacja_pct + 10, 100))
    if ("odl_stolica_km" %in% names(df)) df$odl_stolica_km <- df$odl_stolica_km * 0.8
    df
  }
)

# scenariusze interwencji
analiza_scenariuszy <- function(panel, coords, typ = c("enet_progi", "xgb", "enet")) {
  typ <- match.arg(typ)
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  preds <- names(PREDYKTORY_PANEL)
  przewidz <- dopasuj_det(P$d, P$cechy, typ)
  rok_ostatni <- max(panel$rok)
  stan_t <- panel %>% filter(rok == rok_ostatni) %>%
    select(kod_powiatu, all_of(preds), all_of(cechy_statyczne(panel))) %>%
    left_join(coords %>% select(kod, x, y), by = c("kod_powiatu" = "kod"))
  stan_t1 <- stan_t %>% select(kod_powiatu) %>%
    left_join(panel %>% filter(rok == rok_ostatni - 1) %>%
                select(kod_powiatu, all_of(preds)), by = "kod_powiatu")

  zakres <- lapply(setNames(preds, preds), function(nm)
    range(panel[[nm]], na.rm = TRUE))
  predykcja <- function(s_t, s_t1) {
    X <- data.frame(rok = rok_ostatni + 1, x = stan_t$x, y = stan_t$y)
    for (nm in cechy_statyczne(s_t)) X[[nm]] <- s_t[[nm]]
    for (nm in preds) {
      X[[paste0(nm, "_lag1")]] <- pmin(pmax(s_t[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
      X[[paste0(nm, "_lag2")]] <- pmin(pmax(s_t1[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
    }
    przewidz(X)
  }
  baza <- predykcja(stan_t, stan_t1)
  per_powiat <- bind_rows(lapply(names(SCENARIUSZE), function(nazwa) {
    f <- SCENARIUSZE[[nazwa]]
    data.frame(kod_powiatu = stan_t$kod_powiatu, scenariusz = nazwa,
               model = MODELE_DET[[typ]], prognoza_bazowa = baza,
               prognoza_scenariusz = predykcja(f(stan_t), f(stan_t1))) %>%
      mutate(efekt_1000 = prognoza_scenariusz - prognoza_bazowa)
  })) %>% filter(is.finite(efekt_1000))
  podsumowanie <- per_powiat %>%
    group_by(scenariusz, model) %>%
    summarise(
      sredni_efekt_1000_rocznie = mean(efekt_1000),
      mediana_efektu = median(efekt_1000),
      min_efekt = min(efekt_1000),
      max_efekt = max(efekt_1000),
      odsetek_powiatow_z_poprawa = mean(efekt_1000 > 0.05),
      .groups = "drop"
    ) %>%
    arrange(desc(sredni_efekt_1000_rocznie))
  symulator <- NULL
  if (typ == "enet_progi") {
    fit <- attr(przewidz, "fit")
    b <- as.matrix(coef(fit$model, s = fit$s))
    ludnosc <- panel %>% filter(rok == rok_ostatni) %>% select(kod_powiatu, ludnosc)
    symulator <- list(
      rok = rok_ostatni + 1,
      wyraz_wolny = unname(b[1, 1]),
      wspolczynniki = as.list(setNames(b[-1, 1], rownames(b)[-1])),
      progi = attr(przewidz, "progi") %>% select(cecha, prog),
      zakres = lapply(zakres, as.numeric),
      powiaty = stan_t %>% left_join(ludnosc, by = "kod_powiatu") %>%
        mutate(kod_powiatu = as.character(kod_powiatu), prognoza_bazowa = baza),
      powiaty_t1 = stan_t1 %>% mutate(kod_powiatu = as.character(kod_powiatu)))
  }
  list(per_powiat = per_powiat, podsumowanie = podsumowanie, symulator = symulator)
}

# scenariusze dodatkowe
SCENARIUSZE_DODATKOWE <- list(
  `płace +10 pp` = function(df) mutate(df, wage_rel = wage_rel + 10),
  `firmy +30%` = function(df) mutate(df, podmioty_1000 = podmioty_1000 * 1.3),
  `dochody własne +50%` = function(df) mutate(df, doch_wlasne_pc = doch_wlasne_pc * 1.5),
  `pakiet bez dostępności` = function(df) mutate(df,
    lekarze_10tys = lekarze_10tys * 1.2,
    bezrobocie_rejestrowane = pmax(bezrobocie_rejestrowane - 2, 0),
    udzial_wyd_inwest = udzial_wyd_inwest + 0.05,
    kanalizacja_pct = pmin(kanalizacja_pct + 10, 100))
)

# bootstrap scenariuszy
bootstrap_scenariuszy <- function(panel, coords, B = 500, progi_stale = TRUE, seed = 1) {
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  preds <- names(PREDYKTORY_PANEL)
  rok_ostatni <- max(panel$rok)
  stan_t <- panel %>% filter(rok == rok_ostatni) %>%
    select(kod_powiatu, all_of(preds), all_of(cechy_statyczne(panel))) %>%
    left_join(coords %>% select(kod, x, y), by = c("kod_powiatu" = "kod"))
  stan_t1 <- stan_t %>% select(kod_powiatu) %>%
    left_join(panel %>% filter(rok == rok_ostatni - 1) %>%
                select(kod_powiatu, all_of(preds)), by = "kod_powiatu")
  zakres <- lapply(setNames(preds, preds), function(nm) range(panel[[nm]], na.rm = TRUE))
  X_z <- function(s_t, s_t1) {
    X <- data.frame(rok = rok_ostatni + 1, x = stan_t$x, y = stan_t$y)
    for (nm in cechy_statyczne(s_t)) X[[nm]] <- s_t[[nm]]
    for (nm in preds) {
      X[[paste0(nm, "_lag1")]] <- pmin(pmax(s_t[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
      X[[paste0(nm, "_lag2")]] <- pmin(pmax(s_t1[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
    }
    X
  }
  scen <- c(SCENARIUSZE, SCENARIUSZE_DODATKOWE)
  X0 <- X_z(stan_t, stan_t1)
  Xs <- lapply(scen, function(f) X_z(f(stan_t), f(stan_t1)))
  pr_pelne <- progi_ale(P$d, P$cechy)
  efekty <- function(d) {
    pr <- if (progi_stale) pr_pelne else progi_ale(d, P$cechy)
    fit <- enet_dopasuj(dodaj_progi(d, pr), c(P$cechy, paste0("prog_", pr$cecha)))
    b0 <- enet_przewidz(fit, dodaj_progi(X0, pr))
    b <- as.matrix(coef(fit$model, s = fit$s))[-1, 1]
    list(efekt = vapply(Xs, function(X) mean(enet_przewidz(fit, dodaj_progi(X, pr)) - b0, na.rm = TRUE), 0),
         wsp = b)
  }
  punkt <- efekty(P$d)
  powiaty <- unique(P$d$kod_powiatu)
  set.seed(seed)
  rep <- lapply(seq_len(B), function(i) {
    los <- sample(powiaty, replace = TRUE)
    d <- bind_rows(lapply(seq_along(los), function(j)
      P$d[P$d$kod_powiatu == los[j], ] %>% mutate(blok = j)))
    efekty(d)
  })
  E <- do.call(rbind, lapply(rep, `[[`, "efekt"))
  efekty_tab <- data.frame(scenariusz = names(scen), efekt = punkt$efekt,
    dolna_95 = apply(E, 2, quantile, 0.025), gorna_95 = apply(E, 2, quantile, 0.975),
    odsetek_dodatnich = colMeans(E > 0), row.names = NULL) %>%
    mutate(p_bootstrap = pmin(1, 2 * pmin(odsetek_dodatnich, 1 - odsetek_dodatnich)),
           istotny_5 = dolna_95 > 0 | gorna_95 < 0)
  W <- do.call(rbind, lapply(rep, function(r) r$wsp[names(punkt$wsp)]))
  W[is.na(W)] <- 0
  wsp_tab <- data.frame(zmienna = names(punkt$wsp), wspolczynnik = punkt$wsp,
    dolna_95 = apply(W, 2, quantile, 0.025), gorna_95 = apply(W, 2, quantile, 0.975),
    odsetek_niezerowych = colMeans(W != 0), odsetek_dodatnich = colMeans(W > 0),
    odsetek_ujemnych = colMeans(W < 0), row.names = NULL)
  list(efekty = efekty_tab, wspolczynniki = wsp_tab, B = B, progi_stale = progi_stale)
}

# ETAP: scenariusze
etap_scenariusze <- function(dane) {
  panel <- dane$panel; coords <- dane$coords
  scen <- analiza_scenariuszy(panel, coords, "enet_progi")
  scen_x <- analiza_scenariuszy(panel, coords, "xgb")
  scen_en <- analiza_scenariuszy(panel, coords, "enet")
  zapisz(scen$podsumowanie, "scenariusze_podsumowanie.csv")
  zapisz(bind_rows(scen$podsumowanie, scen_x$podsumowanie, scen_en$podsumowanie),
         "scenariusze_porownanie_modeli.csv")
  jsonlite::write_json(scen$symulator, file.path(OUT, "symulator_scenariuszy.json"),
                       digits = NA, auto_unbox = TRUE, dataframe = "rows")
  zapisz(scen$per_powiat, "scenariusze_powiaty.csv")
  bt <- bootstrap_scenariuszy(panel, coords, B = 1000, progi_stale = TRUE)
  bt_p <- bootstrap_scenariuszy(panel, coords, B = 200, progi_stale = FALSE)
  zapisz(bind_rows(bt$efekty %>% mutate(wariant = "progi stałe, B = 1000"),
                   bt_p$efekty %>% mutate(wariant = "progi szacowane w replikacji, B = 200")),
         "scenariusze_bootstrap.csv")
  zapisz(bt$wspolczynniki, "enet_bootstrap_wspolczynniki.csv")
  scen
}

# 6. MAPY I WYKRESY ----------------------------------------------------------

# wykres: trend depopulacji
wykres_trendu <- function(df) {
  tr <- df %>%
    group_by(rok) %>%
    summarise(udzial  = mean(zmiana_ludnosci_1000 < 0, na.rm = TRUE) * 100,
              mediana = median(zmiana_ludnosci_1000, na.rm = TRUE),
              .groups = "drop")

  lo <- min(tr$mediana); rng <- diff(range(tr$mediana))
  to100   <- function(m) (m - lo) / rng * 100
  from100 <- function(p) p / 100 * rng + lo

  p <- ggplot(tr, aes(rok)) +
    geom_col(aes(y = udzial), fill = "#cc4444", alpha = .35) +
    geom_line(aes(y = to100(mediana)), colour = "#222255", linewidth = 1) +
    geom_point(aes(y = to100(mediana)), colour = "#222255") +
    geom_hline(yintercept = to100(0), linetype = "dashed", colour = "grey50") +
    scale_y_continuous(
      "% powiatów ze spadkiem ludności", limits = c(0, 100),
      sec.axis = sec_axis(~ from100(.), name = "mediana zmiany ludności /1000")
    ) +
    labs(x = NULL, title = "Postępująca depopulacja powiatów peryferyjnych, 2011–2024") +
    theme_minimal() +
    theme(axis.title.y.left  = element_text(colour = "#cc4444"),
          axis.title.y.right = element_text(colour = "#222255"))
  ggsave(file.path(OUT, "rys_trend_depopulacji.png"), p,
         width = 9, height = 4.5, dpi = 130)
}

# wykres: ważność EN vs XGBoost
wykres_waznosci_porownanie <- function(tab) {
  dane <- tab %>%
    transmute(cecha = etykieta(cecha), `XGBoost` = udzial_xgb,
              `Elastic net` = udzial_enet) %>%
    tidyr::pivot_longer(-cecha, names_to = "model", values_to = "udzial") %>%
    mutate(cecha = factor(cecha, levels = rev(etykieta(tab$cecha))))
  rho <- attr(tab, "spearman")$rho
  g <- ggplot(dane, aes(udzial, cecha, fill = model)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    scale_x_continuous(labels = function(v) paste0(round(100 * v), "%")) +
    scale_fill_manual(values = c(`Elastic net` = "#2b6cb0", XGBoost = "#dd6b20")) +
    labs(title = "Ważność cech: elastic net vs XGBoost",
         subtitle = sprintf("Model determinantów, permutacja grupowa, lata testowe 2019-2024; Spearman = %.2f",
                            rho),
         x = "udział w łącznym wzroście RMSE", y = NULL, fill = NULL) +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  ggsave(file.path(OUT, "rys_waznosc_enet_vs_xgb.png"), g, width = 8, height = 5, dpi = 150)
}

# wykres: ważność XGBoost
wykres_waznosci_xgb <- function(importance) {
  dane <- importance %>%
    filter(!cecha %in% c("rok", "x", "y")) %>%
    mutate(
      cecha_bazowa = sub("_(lag1|lag2)$", "", cecha),
      etykieta = dplyr::recode(
        cecha_bazowa,
        dep = "zmiana ludności",
        doch_wlasne_pc = "dochody własne pc",
        udzial_wyd_inwest = "udział wyd. inwest.",
        bezrobocie_rejestrowane = "bezrobocie rejestrowane",
        wage_rel = "płace względem kraju",
        podmioty_1000 = "firmy / 1000 mieszk.",
        kanalizacja_pct = "kanalizacja %",
        lekarze_10tys = "lekarze / 10 tys.",
        udzial_65_plus = "udział 65+",
        gestosc_zaludnienia = "gęstość zaludnienia",
        odl_stolica_km = "odległość od miasta woj. (GIS)",
        .default = cecha_bazowa
      ),
      etykieta = paste0(
        etykieta,
        ifelse(grepl("_lag1$", cecha), " — lag 1",
               ifelse(grepl("_lag2$", cecha), " — lag 2", ""))
      )
    ) %>%
    arrange(delta_rmse_srednia) %>%
    mutate(etykieta = factor(etykieta, levels = etykieta))

  p <- ggplot(dane, aes(x = delta_rmse_srednia, y = etykieta,
                        fill = FALSE)) +
    geom_col() +
    scale_fill_manual(
      values = c(`FALSE` = "#4472C4", `TRUE` = "#C00000"),
      guide = "none"
    ) +
    labs(
      title = "Permutation importance — XGBoost strukturalny",
      subtitle = "Wzrost RMSE po przetasowaniu cechy",
      x = "Średnia zmiana RMSE",
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.major.y = element_blank())

  ggsave(
    file.path(OUT, "rys_xgb_permutation_importance.png"),
    p, width = 11, height = 8, dpi = 130
  )
  invisible(p)
}

# wykres: top ryzyka
wykres_top_ryzyka <- function(ranking, n = 20) {
  top <- ranking %>%
    slice_head(n = n) %>%
    mutate(
      etykieta = paste0(ranking_ryzyka, ". ", nazwa_powiatu),
      etykieta = reorder(etykieta, -ranking_ryzyka)
    )
  p <- ggplot(
    top,
    aes(x = etykieta, y = skumulowana_zmiana_2025_2030_pct)
  ) +
    geom_col(width = 0.72, fill = "#b2182b") +
    geom_hline(yintercept = 0, colour = "grey35") +
    coord_flip() +
    labs(
      title = "20 powiatów o największym prognozowanym ubytku ludności",
      subtitle = "Skumulowana zmiana ludności 2025–2030 (elastic net), % stanu z 2024 r.",
      x = NULL, y = "Zmiana ludności 2025–2030 [%]"
    ) +
    theme_minimal(base_size = 10)
  ggsave(
    file.path(OUT, "top20_ryzyka_depopulacji_2030.png"), p,
    width = 10, height = 8, dpi = 150
  )
  invisible(p)
}

# mapy PNG
mapy_statyczne <- function(granice, klasy, ranking, scen) {
  motyw <- theme_void(base_size = 11) +
    theme(legend.position = "right",
          plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))

  g1 <- merge(granice, klasy, by = "kod_powiatu", all.x = TRUE)
  p1 <- ggplot(g1) +
    geom_sf(aes(fill = klasa), colour = "white", linewidth = 0.1) +
    scale_fill_manual(values = c(peryferyjne = "#b2182b",
                                 polperyferyjne = "#f4a582",
                                 rdzeniowe = "#4393c3"),
                      labels = c(peryferyjne = "peryferie",
                                 polperyferyjne = "półperyferie",
                                 rdzeniowe = "rdzeń"),
                      na.value = "grey85", name = NULL) +
    labs(title = "Klasy peryferyjności powiatów",
         subtitle = "Indeks rdzeniowości, średnia 2011–2013, tercyle") +
    motyw
  ggsave(file.path(OUT, "mapa_klasy_peryferyjnosci.png"), p1,
         width = 8, height = 6.5, dpi = 200)

  g2 <- merge(granice, ranking %>% select(kod_powiatu,
                                          skumulowana_zmiana_2025_2030_pct),
              by = "kod_powiatu", all.x = TRUE)
  p2 <- ggplot(g2) +
    geom_sf(aes(fill = skumulowana_zmiana_2025_2030_pct),
            colour = "white", linewidth = 0.1) +
    scale_fill_distiller(palette = "Reds", direction = -1,
                         na.value = "grey90",
                         name = "Zmiana\nludności\n2025–2030\n[%]") +
    labs(title = "Mapa przyszłości: prognoza depopulacji peryferii do 2030",
         subtitle = "Elastic net, prognoza rekurencyjna; szare = poza próbą peryferyjną") +
    motyw
  ggsave(file.path(OUT, "mapa_prognoza_2030.png"), p2,
         width = 8, height = 6.5, dpi = 200)

  if (!is.null(scen)) {
    g3 <- merge(granice,
                scen$per_powiat %>% filter(scenariusz == "pakiet łączny") %>%
                  select(kod_powiatu, efekt_1000),
                by = "kod_powiatu", all.x = TRUE)
    lim <- max(abs(g3$efekt_1000), na.rm = TRUE)
    p3 <- ggplot(g3) +
      geom_sf(aes(fill = efekt_1000), colour = "white", linewidth = 0.1) +
      scale_fill_distiller(palette = "RdBu", direction = 1,
                           limits = c(-lim, lim), na.value = "grey90",
                           name = "Różnica\nzmiany\nludności\n[‰/rok]") +
      labs(title = "Scenariusz „pakiet łączny” – symulowany efekt (elastic net + progi ALE)",
           subtitle = "lekarze +20%, bezrobocie −2 pp, inwestycje +5 pp, kanalizacja +10 pp, odległość −20%") +
      motyw
    ggsave(file.path(OUT, "mapa_scenariusz_pakiet.png"), p3,
           width = 8, height = 6.5, dpi = 200)
  }
}

# etykiety cech
etykieta <- function(x) {
  lab <- c(PREDYKTORY, PREDYKTORY_DEMOGRAFICZNE,
           miasto = "miasto na prawach pow.", rok = "rok (trend)",
           odl_stolica_km = "odległość od miasta woj.")
  unname(lab[x])
}

# wykresy GW-XGBoost
wykresy_gw <- function(loc, granice) {
  loc <- loc %>% mutate(cecha_et = etykieta(cecha))
  tlo <- granice[, "geometry"]
  motyw <- theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold", margin = margin(b = 12)),
          plot.background = element_rect(fill = "white", colour = NA))

  g1 <- merge(granice, loc %>% filter(cecha != "rok") %>%
                select(kod_powiatu = kod, cecha_et, mean_abs_shap),
              by = "kod_powiatu")
  p1 <- ggplot() +
    geom_sf(data = tlo, fill = "grey92", colour = NA) +
    geom_sf(data = g1, aes(fill = mean_abs_shap), colour = NA) +
    scale_fill_viridis_c(option = "magma", direction = -1, trans = "sqrt",
                         name = "|SHAP|") +
    facet_wrap(~cecha_et, ncol = 4) +
    labs(title = "GW-XGBoost: lokalna ważność cech (średnie |SHAP|, skala pierwiastkowa)") +
    motyw
  ggsave(file.path(OUT, "rys_gwxgb_waznosc.png"), p1, width = 12, height = 9, dpi = 150)

  mapa_dominanty <- function(dane, tytul, plik) {
    dom <- dane %>% group_by(kod) %>%
      slice_max(mean_abs_shap, n = 1, with_ties = FALSE) %>% ungroup()
    g <- merge(granice, dom %>% select(kod_powiatu = kod, cecha_et),
               by = "kod_powiatu")
    p <- ggplot() +
      geom_sf(data = tlo, fill = "grey92", colour = "white", linewidth = 0.05) +
      geom_sf(data = g, aes(fill = cecha_et), colour = "white", linewidth = 0.1) +
      scale_fill_brewer(palette = "Set2", name = NULL) +
      labs(title = tytul) + motyw
    ggsave(file.path(OUT, plik), p, width = 8.5, height = 6.5, dpi = 200)
  }
  mapa_dominanty(loc %>% filter(cecha != "rok"),
                 "GW-XGBoost: dominujący czynnik w powiecie",
                 "rys_gwxgb_dominanta.png")
  mapa_dominanty(loc %>% filter(!cecha %in% c("rok", "udzial_65_plus")),
                 "GW-XGBoost: najważniejszy czynnik poza starzeniem (65+)",
                 "rys_gwxgb_dominanta_bez65.png")
}

# wykresy artefaktów granic
wykresy_artefaktow <- function(df) {
  wymagane <- c("rok", "dep_surowe", "dep", "zmiana_granic")
  brakujace <- setdiff(wymagane, names(df))
  if (length(brakujace) > 0) {
    stop("Brak kolumn do wykresów artefaktów: ",
         paste(brakujace, collapse = ", "))
  }

  rozklad <- bind_rows(
    df %>% transmute(wartosc = dep_surowe, wersja = "Przed korektą"),
    df %>% transmute(wartosc = dep, wersja = "Po korekcie")
  ) %>%
    filter(is.finite(wartosc))

  p_rozklad <- ggplot(rozklad, aes(wartosc, fill = wersja)) +
    geom_histogram(bins = 60, alpha = 0.65, colour = "white") +
    facet_wrap(~wersja, ncol = 1, scales = "free_y") +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey35") +
    labs(
      x = "Zmiana ludności na 1000 mieszkańców",
      y = "Liczba obserwacji",
      title = "Rozkład zmiany ludności: przed i po ograniczeniu artefaktów"
    ) +
    theme_minimal() +
    theme(legend.position = "none")
  ggsave(file.path(OUT, "wykres_artefakty_rozkład.png"), p_rozklad,
         width = 9, height = 7, dpi = 130)

  trend <- df %>%
    group_by(rok) %>%
    summarise(
      surowa = median(dep_surowe, na.rm = TRUE),
      oczyszczona = median(dep, na.rm = TRUE),
      n_artefaktow = sum(zmiana_granic, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_longer(c(surowa, oczyszczona),
                 names_to = "wersja", values_to = "mediana") %>%
    mutate(wersja = recode(
      wersja,
      surowa = "Przed korektą",
      oczyszczona = "Po korekcie"
    ))

  p_trend <- ggplot(trend, aes(rok, mediana, colour = wersja)) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey35") +
    labs(
      x = NULL,
      y = "Mediana zmiany ludności / 1000",
      colour = NULL,
      title = "Wpływ korekty artefaktów na trend mediany"
    ) +
    theme_minimal()
  ggsave(file.path(OUT, "wykres_artefakty_trend.png"), p_trend,
         width = 9, height = 4.5, dpi = 130)

  zapisz(trend %>% distinct(rok, n_artefaktow), "artefakty_rocznie.csv")
}

# ETAP: mapy
etap_mapy <- function(dane, prognoza, scenariusze) {
  mapy_statyczne(dane$granice, dane$klasy, prognoza$ranking, scenariusze)
}

# 7. URUCHOMIENIE -----------------------------------------------------------

# cała analiza
main <- function() {
  if (interactive()) {
    on.exit({
      zmienne <- mget(ls(environment()), envir = environment())
      list2env(zmienne, envir = .GlobalEnv)
      message("Zapisano ", length(zmienne), " zmiennych w środowisku globalnym.")
    }, add = TRUE)
  }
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
