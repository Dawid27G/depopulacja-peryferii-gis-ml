#> ==========================================================================
#> OBJAŚNIONA KOPIA SKRYPTU analiza_peryferyjnosc.R
#> Linie zaczynające się od "#>" to objaśnienia po polsku. Kod pod nimi jest
#> identyczny z oryginałem. Objaśnienie zawsze dotyczy linijki (albo bloku)
#> BEZPOŚREDNIO POD nim. Plik służy do nauki: do pracy używaj oryginału.
#> Spis części w RStudio: Ctrl+Shift+O (Mac: Cmd+Shift+O).
#> UWAGA: NIE klikaj w tym pliku Source ani Cmd+A/Cmd+Enter. Przełącznik
#> URUCHOM_ANALIZE poniżej ma wartość TRUE (jak w oryginale), więc uruchomiłaby
#> się cała analiza (ok. 50 min) i nadpisała wyniki w outputs/. Ten plik czytaj.
#> --------------------------------------------------------------------------
#> SŁOWNICZEK, który przyda się w całym pliku:
#>   <-          przypisanie: "nazwa <- wartość" zapisuje wartość pod nazwą.
#>   %>%         "a potem": wynik z lewej trafia jako dane do funkcji z prawej.
#>   function()  definicja funkcji, czyli przepisu do wykonania później.
#>   c(...)      wektor (lista wartości), np. c(1, 2, 3).
#>   list(...)   lista, która może trzymać różne rzeczy (liczby, tabele...).
#>   mutate()    tworzy albo zmienia kolumny tabeli.
#>   filter()    zostawia tylko wiersze spełniające warunek.
#>   select()    wybiera kolumny.
#>   group_by()  grupuje wiersze (np. po powiecie); kolejne kroki liczą się
#>               osobno w każdej grupie, aż do ungroup().
#>   summarise() z każdej grupy robi jeden wiersz (np. średnią).
#>   left_join() dokleja kolumny z drugiej tabeli po wspólnym kluczu.
#>   lag(x, 1)   wartość z poprzedniego wiersza (u nas: z poprzedniego roku).
#>   NA          brak danych.
#>   dep         zmienna zależna: roczna zmiana ludności na 1000 mieszkańców.
#>   _lag1/_lag2 ta sama cecha sprzed roku / sprzed dwóch lat.
#> ==========================================================================
#> Tytuł projektu (sam komentarz, R go nie wykonuje).
# Depopulacja powiatów peryferyjnych: GIS + ML
#> Podpowiedź: skrót otwierający spis części pliku.
# Części pliku: Ctrl+Shift+O

# TRUE = cała analiza, FALSE = tylko funkcje
#> PRZEŁĄCZNIK. TRUE: po wczytaniu pliku uruchomi się cała analiza (ok. 50 min).
#> FALSE: R wczyta tylko funkcje i nic nie policzy (wygodne do nauki/testów).
#> Sprawdzany w ostatniej linijce pliku: if (URUCHOM_ANALIZE) main().
URUCHOM_ANALIZE <- TRUE

#> ######## CZĘŚĆ 0. USTAWIENIA: pakiety, stałe i małe funkcje pomocnicze ########
# 0. USTAWIENIA --------------------------------------------------------------

#> ---- Pakiety ----
# ---- Pakiety ----------------------------------------------------------------
#> Lista wszystkich pakietów potrzebnych w projekcie (wektor tekstów).
POTRZEBNE_PAKIETY <- c("dplyr", "fixest", "ggplot2", "glmnet", "htmltools", "htmlwidgets",
                       "jsonlite", "knitr", "leaflet", "nnet", "plm", "plotly", "ranger",
                       "readxl", "rmarkdown", "sf", "spatialreg", "spdep", "splm", "tidyr",
                       "xgboost")
#> Dla każdego pakietu requireNamespace() sprawdza, czy jest zainstalowany
#> (TRUE/FALSE); vapply robi to dla całej listy. "!" odwraca wynik, więc
#> "brakujace" to pakiety, których NIE ma.
brakujace <- POTRZEBNE_PAKIETY[!vapply(POTRZEBNE_PAKIETY, requireNamespace, logical(1), quietly = TRUE)]
#> Jeśli czegoś brakuje (długość listy > 0)...
if (length(brakujace) > 0) {
  #> ...wypisz komunikat, czego brakuje...
  message("Instaluję brakujące pakiety: ", paste(brakujace, collapse = ", "))
  #> ...i zainstaluj tylko brakujące pakiety z oficjalnego serwera CRAN.
  install.packages(brakujace, repos = "https://cloud.r-project.org")
}
#> Włącz 7 najczęściej używanych pakietów. suppressPackageStartupMessages
#> ucisza komunikaty powitalne. Pozostałe pakiety są wywoływane w kodzie
#> jako pakiet::funkcja (np. glmnet::glmnet), więc nie trzeba ich włączać.
suppressPackageStartupMessages({
  #> readxl: czytanie plików Excela.
  library(readxl)
  #> dplyr: operacje na tabelach (mutate, filter, group_by...).
  library(dplyr)
  #> tidyr: przekształcanie tabel (np. drop_na usuwa wiersze z brakami).
  library(tidyr)
  #> ggplot2: wykresy.
  library(ggplot2)
  #> fixest: szybkie regresje z efektami stałymi (feols).
  library(fixest)
  #> plm: modele panelowe (FE/RE, test Hausmana).
  library(plm)
  #> xgboost: uczenie maszynowe na drzewach decyzyjnych.
  library(xgboost)
})

#> ---- Ścieżki ----
# ---- Ścieżki ----------------------------------------------------------------
#> Folder z danymi: "." = bieżący folder roboczy (folder projektu).
UPLOADS <- "."
#> Folder na wyniki: "./outputs".
OUT     <- file.path(UPLOADS, "outputs")
#> KLUCZ obserwacji: jeden wiersz = jeden powiat w jednym roku.
KEY     <- c("kod_powiatu", "rok")
#> Liczba rdzeni procesora do obliczeń: wszystkie oprócz jednego
#> (max(1, ...) pilnuje, żeby nie wyszło 0 na słabym komputerze).
NTHREAD <- max(1L, parallel::detectCores() - 1L)
#> Utwórz folder outputs, jeśli go nie ma (bez ostrzeżenia, gdy już jest).
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

#> ---- Stałe dotyczące danych i klasyfikacji ----
# ---- Dane i klasyfikacja ----------------------------------------------------
# próg artefaktu granic [‰]
#> Jeśli zmiana ludności różni się od (przyrost naturalny + saldo migracji)
#> o więcej niż 5 promili, uznajemy, że zmieniły się GRANICE powiatu.
PROG_ARTEFAKTU <- 5
# lata bazowe klasyfikacji
#> Lata, na których liczymy, czy powiat jest peryferyjny (przed okresem prognozy).
LATA_BAZOWE <- 2011:2013
# miasta wojewódzkie (TERYT)
#> Kody TERYT 18 miast wojewódzkich (4 cyfry: województwo + powiat).
#> Służą do liczenia odległości powiatu od najbliższej stolicy województwa.
STOLICE_WOJ <- c("0264", "0461", "0463", "0663", "0861", "0862", "1061",
                 "1261", "1465", "1661", "1863", "2061", "2261", "2469", "2661",
                 "2862", "3064", "3262")

#> ---- Predyktory (zmienne objaśniające) ----
# ---- Predyktory -------------------------------------------------------------
#> Wektor nazwany: po lewej nazwa kolumny w danych, po prawej czytelna etykieta
#> do tabel i wykresów. To 9 cech, którymi tłumaczymy depopulację.
PREDYKTORY <- c(
  #> dochody własne powiatu na mieszkańca
  doch_wlasne_pc          = "dochody własne pc",
  #> udział wydatków inwestycyjnych w wydatkach ogółem
  udzial_wyd_inwest       = "udział wyd. inwest.",
  #> stopa bezrobocia rejestrowanego (%)
  bezrobocie_rejestrowane = "bezrobocie rejestr.",
  #> przeciętne wynagrodzenie w relacji do średniej krajowej (Polska = 100)
  wage_rel                = "płace vs kraj",
  #> podmioty gospodarcze (REGON) na 1000 mieszkańców
  podmioty_1000           = "firmy / 1000 mieszk.",
  #> odsetek ludności korzystającej z kanalizacji
  kanalizacja_pct         = "kanalizacja %",
  #> lekarze na 10 tys. mieszkańców
  lekarze_10tys           = "lekarze / 10 tys.",
  #> udział osób w wieku 65+ w ludności (%)
  udzial_65_plus          = "udział 65+",
  #> gęstość zaludnienia (osoby na km2)
  gestosc_zaludnienia     = "gęstość zaludn."
)
# składniki bilansu ludności (nie predyktory)
#> Przyrost naturalny i saldo migracji. Zmiana ludności jest ich sumą, więc
#> użycie ich jako przyczyn byłoby tautologią. Służą tylko do wykrywania
#> zmian granic (bilans ludności) i do opisu.
PREDYKTORY_DEMOGRAFICZNE <- c(
  przyrost_naturalny_1000 = "przyrost naturalny / 1000",
  saldo_migracji_1000    = "saldo migracji / 1000"
)
#> Druga nazwa tej samej listy predyktorów (zostało z wcześniejszej wersji).
PREDYKTORY_PANEL <- PREDYKTORY
# cechy GW-XGBoost
#> Cechy dla GW-XGBoost: 9 predyktorów + odległość od stolicy województwa + rok.
CECHY_GW <- c(names(PREDYKTORY), "odl_stolica_km", "rok")

#> ---- Walidacja ----
# ---- Walidacja --------------------------------------------------------------
#> Lata, na których dobieramy ustawienia XGBoost. Są PRZED latami testowymi
#> (2019-2024), więc strojenie nie "podgląda" danych testowych.
LATA_STROJENIA <- 2017:2018

#> ---- XGBoost ----
# ---- XGBoost ----------------------------------------------------------------
#> Domyślne ustawienia XGBoost (używane m.in. w GW-XGBoost):
XGB_PARAMS <- list(
  #> objective: minimalizujemy kwadrat błędu (zwykła regresja).
  #> eta = 0.05: każde nowe drzewo poprawia wynik tylko o 5% (uczenie ostrożne).
  #> max_depth = 3: drzewo zadaje najwyżej 3 pytania "tak/nie".
  objective = "reg:squarederror", eta = 0.05, max_depth = 3,
  #> subsample = 0.8: każde drzewo widzi losowe 80% wierszy;
  #> colsample_bytree = 0.8: i losowe 80% cech (chroni przed przeuczeniem);
  #> min_child_weight = 1: minimalna "waga" obserwacji w liściu drzewa.
  subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 1,
  #> nthread: liczba rdzeni; seed = 1: ziarno losowości (powtarzalne wyniki).
  nthread = NTHREAD, seed = 1
)
#> Liczba drzew w modelu domyślnym.
XGB_NROUNDS <- 200
# random search
#> Ile losowych kombinacji ustawień sprawdzić.
XGB_RS_N <- 200
#> Maksymalna liczba drzew w jednej próbie.
XGB_RS_MAX_ROUNDS <- 2000
#> Wczesne zatrzymanie: koniec, gdy przez 150 drzew błąd nie spada.
XGB_RS_EARLY_STOP <- 150
# konfiguracje XGBoost (nadpisuje strojenie)
#> new.env() tworzy "szufladę" (środowisko) na trzy zestawy ustawień XGBoost.
#> Środowisko, w przeciwieństwie do zwykłej listy, można zmieniać z wnętrza
#> funkcji, więc strojenie może tu wpisać znalezione ustawienia.
KONFIG_XGB <- new.env()
#> Ustawienia modelu PROGNOSTYCZNEGO (z historią zmian ludności).
KONFIG_XGB$prognoza <- list(
  #> modifyList bierze XGB_PARAMS i podmienia wybrane wartości:
  params = modifyList(XGB_PARAMS, list(
    #> płytsze drzewa (2 pytania) i wolniejsze uczenie (eta 0.03)...
    max_depth = 2, eta = 0.03, subsample = 0.85,
    #> ...80% -> 85% wierszy i cech na drzewo.
    colsample_bytree = 0.85, objective = "reg:squarederror"
  )),
  #> 250 drzew.
  nrounds = 250
)
#> Ustawienia modelu DETERMINANTÓW (bez historii); NULL = jeszcze nie ustalone,
#> wypełnia je strojenie.
KONFIG_XGB$determinanty <- NULL
#> Ustawienia modelu ADDYTYWNEGO (drzewa z jednym pytaniem, do szukania progów).
KONFIG_XGB$addytywny <- NULL

# konfiguracja XGBoost: prognoza
#> Funkcja zwracająca aktualne ustawienia modelu prognostycznego.
cfg_prognoza <- function() KONFIG_XGB$prognoza

# konfiguracja XGBoost: determinanty
#> Ustawienia modelu determinantów; jeśli strojenie ich nie ustaliło (NULL),
#> użyj ustawień prognostycznych.
cfg_det <- function() if (is.null(KONFIG_XGB$determinanty)) KONFIG_XGB$prognoza else KONFIG_XGB$determinanty

# konfiguracja XGBoost: model addytywny
#> Ustawienia modelu addytywnego:
cfg_det_add <- function() {
  #> jeśli strojenie je ustaliło, zwróć je i zakończ funkcję (return)...
  if (!is.null(KONFIG_XGB$addytywny)) return(KONFIG_XGB$addytywny)
  #> ...w przeciwnym razie weź ustawienia determinantów, ustaw max_depth = 1
  #> (każde drzewo pyta tylko o jedną cechę) i tę samą liczbę drzew.
  list(params = modifyList(cfg_det()$params, list(max_depth = 1)), nrounds = cfg_det()$nrounds)
}

#> ---- Elastic net i prognoza ----
# ---- Elastic net i prognoza -------------------------------------------------
#> Siatka wartości alfa do sprawdzenia. Alfa to proporcja dwóch kar:
#> 0 = ridge (zmniejsza wszystkie współczynniki), 1 = lasso (część zeruje),
#> wartości pośrednie to mieszanka.
ENET_ALPHA <- c(0, 0.2, 0.5, 0.8, 1)
#> Alfa i lambda wybieramy na średnim błędzie z 3 ostatnich lat uczących.
ENET_LATA_WALIDACJI <- 3
#> Minimalna liczba lat do uczenia przy doborze parametrów.
ENET_MIN_LAT_UCZACYCH <- 2
# średnia historyczna od 2014 (brak salda migracji wcześniej)
#> Średnią historyczną zmiany ludności liczymy od 2014 r. (wcześniej brak
#> salda migracji, więc nie da się wykryć zmian granic).
ROK_OD_SR_DEP <- 2014
# lata startu kalibracji przedziałów
#> Lata, od których "udajemy" prognozę w przeszłości, żeby zmierzyć, jak rośnie
#> błąd z każdym rokiem horyzontu (z tego są przedziały niepewności prognozy).
LATA_STARTU_KALIBRACJI <- 2017:2023

#> ---- Rysunki ----
# ---- Rysunki ----------------------------------------------------------------
#> Kolory klas na wszystkich wykresach (kody kolorów HEX).
KOLORY_KLAS <- c(peryferyjne = "#b2182b", polperyferyjne = "#f4a582",
                 rdzeniowe = "#4393c3")
#> Polskie nazwy klas do legend.
NAZWY_KLAS <- c(peryferyjne = "peryferie", polperyferyjne = "półperyferie",
                rdzeniowe = "rdzeń")

#> ---- Narzędzia: małe funkcje używane w wielu miejscach ----
# ---- Narzędzia --------------------------------------------------------------
# RMSE
#> RMSE: pierwiastek ze średniego kwadratu błędu (y = prawda, p = prognoza).
#> Mówi, o ile promili średnio myli się model; mocniej karze duże pomyłki.
rmse <- function(y, p) sqrt(mean((y - p)^2))

# MAE
#> MAE: średni błąd bezwzględny; każda pomyłka liczy się tak samo.
mae <- function(y, p) mean(abs(y - p))

# podział na lata uczące i testowe
#> PODSTAWA WALIDACJI KROCZĄCEJ. Argumenty: d = dane, lata_testowe = np.
#> 2019:2024, ocen = funkcja, która dostaje (train, test, rok) i coś liczy.
po_latach_testowych <- function(d, lata_testowe, ocen) {
  #> lapply wykonuje kod osobno dla każdego roku testowego.
  wyniki <- lapply(lata_testowe, function(rok_test) {
    #> Dane uczące: wszystkie lata PRZED rokiem testowym (model nie widzi przyszłości).
    train <- d %>% filter(rok < rok_test)
    #> Dane testowe: tylko rok testowy.
    test <- d %>% filter(rok == rok_test)
    #> Jeśli któraś część jest pusta, zwróć NULL (pomiń ten rok).
    if (nrow(train) == 0 || nrow(test) == 0) return(NULL)
    #> Wywołaj funkcję oceniającą przekazaną z zewnątrz.
    ocen(train, test, rok_test)
  })
  #> Filter(Negate(is.null), ...) usuwa z wyników pominięte lata (NULL).
  Filter(Negate(is.null), wyniki)
}

# walidacja krocząca
#> Walidacja krocząca, gdy ocena zwraca jedną tabelę:
walidacja_kroczaca <- function(d, lata_testowe, ocen) {
  #> uruchom ocenę dla każdego roku i sklej wyniki w jedną tabelę (bind_rows).
  bind_rows(po_latach_testowych(d, lata_testowe, ocen))
}

# walidacja krocząca (kilka tabel)
#> Wersja dla oceny zwracającej KILKA tabel naraz (lista tabel na rok).
walidacja_kroczaca_lista <- function(d, lata_testowe, ocen) {
  #> Wyniki dla wszystkich lat.
  lata <- po_latach_testowych(d, lata_testowe, ocen)
  #> Dla każdej nazwy tabeli sklej jej wersje ze wszystkich lat w jedną.
  lapply(setNames(nm = names(lata[[1]])), function(n) bind_rows(lapply(lata, `[[`, n)))
}

# test Diebolda-Mariano
#> TEST DIEBOLDA-MARIANO: czy model A jest istotnie lepszy od B?
#> "roznica" = różnica błędów (A minus B) dla każdej obserwacji.
test_dm <- function(dane, roznica) {
  #> Dopisz tę różnicę jako kolumnę.
  dane$roznica_dm <- roznica
  #> Regresja różnicy na samą stałą (~ 1): stała = średnia różnica błędów.
  #> cluster = ~kod_powiatu: błędy standardowe uwzględniają, że obserwacje
  #> tego samego powiatu z różnych lat są ze sobą powiązane.
  m <- fixest::feols(roznica_dm ~ 1, data = dane, cluster = ~kod_powiatu)
  #> Zwróć: średnią różnicę (ujemna = A lepszy) i jej p-wartość...
  data.frame(srednia_roznica = unname(coef(m)[1]), p = unname(fixest::pvalue(m)[1]),
             #> ...oraz liczbę lat, w których A miał średnio mniejszy błąd.
             lat_lepszy = sum(tapply(roznica, dane$rok, mean) < 0))
}

# zapis CSV do outputs/
#> Skrót do zapisu tabeli jako CSV w folderze outputs (polskie znaki: UTF-8).
zapisz <- function(df, plik) {
  #> write.csv zapisuje tabelę; row.names = FALSE: bez kolumny z numerami wierszy.
  write.csv(df, file.path(OUT, plik), row.names = FALSE, fileEncoding = "UTF-8")
}

#> ######## CZĘŚĆ 1. DANE: wczytanie, czyszczenie, korekty, klasyfikacja ########
#> Kolejność działania (patrz etap_dane() na końcu tej części):
#> wczytaj_i_oczysc -> dodaj_zmienne -> wzbogac_panel_ml -> odległość od stolic
#> -> klasyfikacja peryferii -> wybór 127 powiatów peryferyjnych.
# 1. DANE --------------------------------------------------------------------

# wczytanie i czyszczenie danych
#> FUNKCJA: wczytuje oba Excele, usuwa duplikaty, poprawia powiaty jednoimienne,
#> łączy dane w jeden panel i usuwa wartości niemożliwe.
#> Argument korekta_jednoimiennych = TRUE: domyślnie korekta BDL jest włączona;
#> FALSE używa funkcja sprawdzająca, co korekta zmieniła.
wczytaj_i_oczysc <- function(korekta_jednoimiennych = TRUE) {
  #> Wczytaj dane ekonomiczne (14 357 wierszy, 61 kolumn) i...
  eko  <- read_excel(file.path(UPLOADS, "dataset.xlsx")) %>%
    #> ...zamień kod powiatu na tekst (as.character) bez spacji na brzegach (trimws).
    #> Kod to identyfikator, a nie liczba do liczenia.
    mutate(kod_powiatu = trimws(as.character(kod_powiatu)))
  #> To samo dla danych demograficznych (5700 wierszy, każda para powiat-rok raz).
  demo <- read_excel(file.path(UPLOADS, "dataset_demografia_depopulacja.xlsx")) %>%
    mutate(kod_powiatu = trimws(as.character(kod_powiatu)))

  #> USUWANIE DUPLIKATÓW: część par powiat-rok występuje 16 lub 32 razy.
  czyste <- eko %>%
    #> Zgrupuj wiersze o tym samym kodzie powiatu i roku (KEY).
    group_by(across(all_of(KEY))) %>%
    #> Z każdej grupy zrób jeden wiersz:
    summarise(
      #> dla każdej kolumny liczbowej (where(is.numeric)) poza dwiema tekstowymi...
      across(where(is.numeric) & !any_of(c("powiat", "miasto_na_prawach")),
             #> ...wykonaj poniższy mini-przepis (.x to wartości kolumny w grupie):
             ~ {
               #> zostaw tylko wartości skończone (bez NA i nieskończoności);
               x <- .x[is.finite(.x)]
               #> jeśli nic nie zostało, wpisz NA, w przeciwnym razie weź MEDIANĘ.
               if (length(x) == 0) NA_real_ else median(x)
             }),
      #> Dla nazwy powiatu weź pierwszą wartość z grupy (w kopiach jest taka sama).
      powiat            = first(powiat),
      #> To samo dla informacji "miasto na prawach powiatu".
      miasto_na_prawach = first(miasto_na_prawach),
      #> .groups = "drop": po summarise zdejmij grupowanie.
      .groups = "drop"
    )

  #> Jeśli korekta jest włączona, podmień pomieszane dane 20 powiatów
  #> jednoimiennych prawdziwymi wartościami z BDL GUS (funkcja niżej).
  if (korekta_jednoimiennych) czyste <- popraw_powiaty_jednoimienne(eko, czyste)

  #> Z danych demograficznych usuń kolumny, które już są w ekonomicznych.
  demo <- demo %>% select(-any_of(c("powiat", "miasto_na_prawach")))
  #> Połącz obie tabele po kluczu powiat + rok. left_join zachowuje wszystkie
  #> wiersze z "czyste" i dokleja do nich kolumny demograficzne.
  panel <- left_join(czyste, demo, by = KEY)
  #> Na połączonym panelu usuń wartości niemożliwe (wynik funkcji = ten panel):
  panel %>%
    mutate(
      #> w każdej kolumnie liczbowej zamień nieskończoności na NA;
      across(where(is.numeric), ~ replace(.x, !is.finite(.x), NA_real_)),
      #> ludność musi być dodatnia, inaczej NA;
      ludnosc_tys = if_else(ludnosc_tys > 0, ludnosc_tys, NA_real_),
      #> kanalizacja to procent, więc musi być między 0 a 100, inaczej NA;
      kanalizacja_pct = if_else(
        !is.na(kanalizacja_pct) &
          kanalizacja_pct >= 0 &
          kanalizacja_pct <= 100,
        kanalizacja_pct, NA_real_),
      #> gęstość nie może być ujemna;
      gestosc_zaludnienia = if_else(
        gestosc_zaludnienia >= 0, gestosc_zaludnienia, NA_real_),
      #> liczba lekarzy nie może być ujemna;
      lekarze_10tys = if_else(lekarze_10tys >= 0, lekarze_10tys, NA_real_),
      #> bezrobocie nie może być ujemne.
      #> (Na obecnych danych ten krok niczego nie zmienia: to zabezpieczenie.)
      bezrobocie_rejestrowane = if_else(
        bezrobocie_rejestrowane >= 0, bezrobocie_rejestrowane, NA_real_)
    )
}

# korekta powiatów jednoimiennych (BDL)
#> FUNKCJA: korekta 20 powiatów o tej samej nazwie (np. dwa brzeskie).
#> W dataset.xlsx ich dane zostały połączone po NAZWIE, więc każdy dostał
#> połowę wierszy swoich i połowę bliźniaka. Ta funkcja wybiera właściwą wersję
#> na podstawie danych z BDL GUS. eko = surowe dane, czyste = po medianie.
popraw_powiaty_jednoimienne <- function(eko, czyste) {
  #> Ścieżka do pliku z poprawnymi wartościami z GUS.
  plik <- file.path(UPLOADS, "korekta_powiaty_jednoimienne_bdl.csv")
  #> Jeśli pliku nie ma...
  if (!file.exists(plik)) {
    #> ...wypisz ostrzeżenie i...
    warning("Brak pliku korekta_powiaty_jednoimienne_bdl.csv: dane 20 powiatów ",
            "jednoimiennych pozostają uśrednione.")
    #> ...zwróć dane bez zmian (zakończ funkcję).
    return(czyste)
  }
  #> Wczytaj plik GUS; kod powiatu jako tekst.
  gus <- read.csv(plik, colClasses = c(kod_powiatu = "character"))
  #> Skróty dla dwóch bardzo długich nazw kolumn: liczba podmiotów REGON...
  regon <- "podmioty_gospodarki_narodowej_wpisane_do_rejestru_regon_razem"
  #> ...i płace względem średniej krajowej.
  wage  <- "wynagrodzenie_brutto_relacja_do_sredniej_krajowej.x"
  #> Pomocnicza funkcja: posortowana lista RÓŻNYCH wartości w grupie
  #> (dla powiatu jednoimiennego są dwie: jego i bliźniaka).
  wersje <- function(x) sort(unique(x[is.finite(x)]))
  #> Pomocnicza funkcja: z tych wersji wybierz najbliższą wartości wzorcowej (ref):
  najblizsza <- function(x, ref) {
    #> weź wersje;
    w <- wersje(x)
    #> jeśli nie ma wersji albo brak wzorca, zwróć NA;
    if (length(w) == 0 || is.na(ref)) return(NA_real_)
    #> which.min(abs(w - ref)): pozycja wersji o najmniejszej różnicy od wzorca.
    w[which.min(abs(w - ref))]
  }

  #> Tabela poprawek "pop":
  pop <- eko %>%
    #> weź surowe wiersze tylko 20 powiatów z pliku GUS;
    filter(kod_powiatu %in% gus$kod_powiatu) %>%
    #> zgrupuj po powiecie, roku i nazwie;
    group_by(kod_powiatu, rok, powiat) %>%
    #> dla każdej grupy policz:
    summarise(
      #> bez_ok: wersję bezrobocia najbliższą wartości z GUS dla tego powiatu i roku
      bez_ok   = najblizsza(bezrobocie_rejestrowane,
                            #> (wyrażenie w nawiasach kwadratowych wyszukuje wiersz GUS o tym samym
                            #> kodzie i roku; [1] bierze pierwszy wynik);
                            gus$bezrobocie_rejestrowane[gus$kod_powiatu == first(kod_powiatu) &
                                                          gus$rok == first(rok)][1]),
      #> wage_ok: to samo dla płac;
      wage_ok  = najblizsza(.data[[wage]],
                            gus$wynagrodzenie_relacja_kraj[gus$kod_powiatu == first(kod_powiatu) &
                                                             gus$rok == first(rok)][1]),
      #> regon_lo: mniejsza z dwóch wersji liczby firm REGON;
      regon_lo = if (length(wersje(.data[[regon]])) > 0) min(wersje(.data[[regon]])) else NA_real_,
      #> regon_hi: większa z dwóch wersji;
      regon_hi = if (length(wersje(.data[[regon]])) > 0) max(wersje(.data[[regon]])) else NA_real_,
      #> ludnosc: liczba mieszkańców (mediana z kopii).
      ludnosc  = median(ludnosc, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    #> Doklej z pliku GUS wskaźnik "podmioty REGON na 10 tys. mieszkańców".
    left_join(gus %>% select(kod_powiatu, rok, podmioty_regon_10tys), by = KEY) %>%
    #> Przelicz go na liczbę podmiotów: wskaźnik * ludność / 10 000.
    mutate(regon_gus = podmioty_regon_10tys * ludnosc / 1e4) %>%
    #> Zgrupuj bliźniacze powiaty (ta sama nazwa i rok)...
    group_by(powiat, rok) %>%
    #> ...i REGON przypisz tak: powiat, który według GUS ma więcej firm, dostaje
    #> większą wersję (regon_hi), drugi mniejszą (regon_lo). To przybliżenie,
    #> bo kolumna REGON w dataset.xlsx nie jest równa wskaźnikowi GUS.
    mutate(regon_ok = ifelse(regon_gus == max(regon_gus), regon_hi, regon_lo)) %>%
    ungroup()

  #> KONTROLA: dla każdego powiatu i roku zestaw wybraną wersję z wartością GUS.
  sprawdz <- eko %>% filter(kod_powiatu %in% gus$kod_powiatu) %>%
    distinct(kod_powiatu, rok) %>% left_join(gus, by = KEY) %>% left_join(pop, by = KEY)
  #> Największa różnica między wybraną wersją a GUS (bezrobocie i płace).
  odch <- max(abs(sprawdz$bez_ok - sprawdz$bezrobocie_rejestrowane),
              abs(sprawdz$wage_ok - sprawdz$wynagrodzenie_relacja_kraj), na.rm = TRUE)
  #> Jeśli przekracza 0,051, coś się nie zgadza: wypisz ostrzeżenie.
  #> (Dane GUS są zaokrąglone do 0,1, stąd tolerancja ok. 0,05.)
  if (odch > 0.051) warning("Korekta powiatów jednoimiennych: wartości z GUS nie pasują ",
                            "do żadnej wersji (max odchylenie ", round(odch, 2), ").")

  #> Wstaw poprawki do tabeli "czyste":
  out <- czyste %>%
    #> doklej kolumny z poprawkami po kluczu powiat + rok;
    left_join(pop %>% select(kod_powiatu, rok, bez_ok, wage_ok, regon_ok), by = KEY) %>%
    mutate(
      #> jeśli jest poprawka (nie NA), weź ją, w przeciwnym razie zostaw starą wartość;
      bezrobocie_rejestrowane = ifelse(is.na(bez_ok), bezrobocie_rejestrowane, bez_ok),
      #> !!wage := ... to sposób na nadanie kolumnie nazwy zapisanej w zmiennej
      #> (tu: bardzo długiej nazwy kolumny płac);
      !!wage  := ifelse(is.na(wage_ok), .data[[wage]], wage_ok),
      #> to samo dla REGON;
      !!regon := ifelse(is.na(regon_ok), .data[[regon]], regon_ok)
    ) %>%
    #> usuń pomocnicze kolumny z poprawkami.
    select(-bez_ok, -wage_ok, -regon_ok)
  #> Komunikat, ilu powiatów dotyczyła korekta (powinno być 20).
  message("Poprawiono dane rynku pracy, płac i REGON dla ",
          n_distinct(pop$kod_powiatu), " powiatów jednoimiennych (BDL GUS).")
  #> Zwróć poprawioną tabelę.
  out
}

# wpływ korekty na klasyfikację
#> FUNKCJA: sprawdza, jak korekta BDL zmieniła klasyfikację peryferii.
#> klasy = klasy po korekcie, coords = współrzędne powiatów.
wplyw_korekty_na_klasy <- function(klasy, coords) {
  #> Zbuduj panel jeszcze raz, ale BEZ korekty (korekta_jednoimiennych = FALSE);
  #> suppressMessages ucisza komunikaty.
  panel_bez <- wzbogac_panel_ml(dodaj_zmienne(suppressMessages(
    wczytaj_i_oczysc(korekta_jednoimiennych = FALSE))))
  #> Jeśli są współrzędne, dołącz odległość od stolicy województwa.
  if (!is.null(coords)) {
    #> Dołącz odległość od stolicy województwa.
    panel_bez <- left_join(panel_bez, odleglosc_od_stolic(coords), by = "kod_powiatu")
  }
  #> Sklasyfikuj powiaty na danych bez korekty.
  klasy_bez <- sklasyfikuj_peryferyjnosc(panel_bez)
  #> Zestaw obie klasyfikacje obok siebie (po korekcie i bez).
  por <- inner_join(klasy %>% select(kod_powiatu, klasa),
                    klasy_bez %>% select(kod_powiatu, klasa_bez = klasa), by = "kod_powiatu")
  #> Tabela wyniku:
  wynik <- data.frame(
    #> liczba powiatów;
    powiaty = nrow(por),
    #> ile zmieniło klasę;
    zmiana_klasy = sum(por$klasa != por$klasa_bez),
    #> ilu jest peryferyjnych po korekcie;
    peryferyjne = sum(por$klasa == "peryferyjne"),
    #> ile weszło do peryferii dzięki korekcie;
    weszly_do_peryferii = sum(por$klasa == "peryferyjne" & por$klasa_bez != "peryferyjne"),
    #> ile z nich wypadło. (Wynik: 14 zmian klasy, 3 weszły i 3 wyszły.)
    wyszly_z_peryferii = sum(por$klasa != "peryferyjne" & por$klasa_bez == "peryferyjne"))
  #> Zapisz tabelę do outputs.
  zapisz(wynik, "korekta_wplyw_na_klasy.csv")
  #> Zwróć wynik.
  wynik
}

# kontrola jakości zmiennych
#> FUNKCJA: raport jakości danych dla każdej kolumny liczbowej.
raport_jakosci_danych <- function(panel) {
  #> Nazwy kolumn liczbowych.
  numeryczne <- names(panel)[vapply(panel, is.numeric, logical(1))]
  #> Dla każdej z nich (lapply) policz podsumowanie, potem sklej (bind_rows):
  podsumowanie <- bind_rows(lapply(numeryczne, function(nm) {
    #> x = wartości kolumny;
    x <- panel[[nm]]
    #> mediana;
    med <- median(x, na.rm = TRUE)
    #> MAD: mediana odległości od mediany (typowe odchylenie, odporne na skrajności);
    mad_x <- mad(x, constant = 1, na.rm = TRUE)
    #> wartość "skrajna" = dalej od mediany niż 6 MAD (i MAD musi być dodatnie).
    out <- is.finite(x) & is.finite(mad_x) & mad_x > 0 &
      abs(x - med) > 6 * mad_x
    #> Jeden wiersz podsumowania:
    data.frame(
      #> nazwa zmiennej;
      zmienna = nm,
      #> liczba obserwacji z danymi;
      n = sum(!is.na(x)),
      #> liczba braków;
      brakujace = sum(is.na(x)),
      #> minimum (suppressWarnings ucisza ostrzeżenie, gdy same braki);
      min = suppressWarnings(min(x, na.rm = TRUE)),
      #> mediana;
      mediana = med,
      #> maksimum;
      max = suppressWarnings(max(x, na.rm = TRUE)),
      #> liczba wartości skrajnych.
      skrajne_mad_6 = sum(out),
      #> stringsAsFactors = FALSE: tekst zostaje tekstem.
      stringsAsFactors = FALSE
    )
  }))
  #> Zapisz do outputs/kontrola_jakosci_zmiennych.csv.
  zapisz(podsumowanie, "kontrola_jakosci_zmiennych.csv")
  #> Zwróć tabelę. Funkcja niczego nie usuwa, tylko raportuje.
  podsumowanie
}

# przyrost naturalny i saldo migracji
#> FUNKCJA: wczytuje przyrost naturalny i saldo migracji z dml_panel_ml.csv.
wczytaj_panel_ml <- function() {
  #> Ścieżka pliku.
  plik <- file.path(UPLOADS, "dml_panel_ml.csv")
  #> Jeśli pliku nie ma, zatrzymaj skrypt z czytelnym błędem (stop).
  if (!file.exists(plik)) {
    #> Zatrzymaj skrypt z komunikatem o braku pliku.
    stop("Brak pliku dml_panel_ml.csv z dodatkowymi zmiennymi demograficznymi.")
  }
  #> Wczytaj CSV; check.names = FALSE zachowuje oryginalne nazwy kolumn.
  read.csv(plik, stringsAsFactors = FALSE, check.names = FALSE) %>%
    #> transmute: zostaw TYLKO 4 kolumny (i ustal ich typy):
    transmute(
      #> kod powiatu jako tekst;
      kod_powiatu = trimws(as.character(kod_powiatu)),
      #> rok jako liczba całkowita;
      rok = as.integer(rok),
      #> przyrost naturalny na 1000 mieszkańców;
      przyrost_naturalny_1000 = as.numeric(przyrost_naturalny_1000),
      #> saldo migracji na 1000 mieszkańców.
      saldo_migracji_1000 = as.numeric(saldo_migracji_1000)
    ) %>%
    #> Usuń ewentualne duplikaty pary powiat-rok.
    distinct(kod_powiatu, rok, .keep_all = TRUE)
}

# dołączenie składników bilansu ludności
#> FUNKCJA: upewnia się, że panel ma przyrost naturalny i saldo migracji.
#> W obecnych danych obie zmienne są już w danych demograficznych, więc funkcja
#> w praktyce tylko to sprawdza i niczego nie dokleja.
wzbogac_panel_ml <- function(panel) {
  #> Nazwy dwóch potrzebnych kolumn.
  potrzebne <- names(PREDYKTORY_DEMOGRAFICZNE)
  #> Wczytaj zapasowe źródło (dml_panel_ml.csv).
  dodatkowe <- wczytaj_panel_ml()

  #> Dla każdej potrzebnej kolumny:
  for (nm in potrzebne) {
    #> możliwe nazwy (przy łączeniu tabel R dopisuje końcówki .x i .y);
    kandydaci <- c(nm, paste0(nm, ".x"), paste0(nm, ".y"))
    #> które z nich są w panelu;
    znalezione <- kandydaci[kandydaci %in% names(panel)]
    #> jeśli żadnej, przejdź do następnej kolumny (next);
    if (length(znalezione) == 0) next
    #> jeśli jest tylko wersja z końcówką...
    if (nm != znalezione[1]) {
      #> ...skopiuj ją pod właściwą nazwę.
      panel[[nm]] <- panel[[znalezione[1]]]
    }
  }

  #> Których kolumn nadal brakuje?
  brakujace <- setdiff(potrzebne, names(panel))
  #> Jeśli czegoś brakuje...
  if (length(brakujace) > 0) {
    #> ...usuń ewentualne wersje .x/.y i doklej kolumny z dml_panel_ml.csv.
    panel <- panel %>%
      select(-any_of(c(paste0(brakujace, ".x"), paste0(brakujace, ".y")))) %>%
      left_join(dodatkowe, by = KEY)
  }

  #> Sprawdź ponownie;
  brakujace <- setdiff(potrzebne, names(panel))
  #> jeśli dalej brakuje, zatrzymaj skrypt z błędem.
  if (length(brakujace) > 0) {
    #> Zatrzymaj skrypt i wypisz brakujące zmienne.
    stop("Brak zmiennych demograficznych w panelu: ",
         paste(brakujace, collapse = ", "))
  }
  #> Na koniec usuń zbędne kolumny z końcówkami .x i .y.
  panel %>% select(-any_of(c(paste0(potrzebne, ".x"),
                              paste0(potrzebne, ".y"))))
}

# zmienne pochodne i zmienna zależna dep
#> FUNKCJA: tworzy nowe zmienne i ZMIENNĄ ZALEŻNĄ dep.
dodaj_zmienne <- function(df) {
  #> Skrót do długiej nazwy kolumny z liczbą podmiotów REGON.
  regon <- "podmioty_gospodarki_narodowej_wpisane_do_rejestru_regon_razem"
  #> Dodaj kolumny:
  df <- df %>%
    mutate(
      #> firmy na 1000 mieszkańców = liczba podmiotów / ludność w tysiącach;
      podmioty_1000 = .data[[regon]] / ludnosc_tys,
      #> płace względem średniej krajowej (krótsza nazwa wage_rel);
      wage_rel      = .data[["wynagrodzenie_brutto_relacja_do_sredniej_krajowej.x"]],
      #> miasto na prawach powiatu jako 0/1 (as.logical -> TRUE/FALSE -> 1/0).
      miasto        = as.integer(as.logical(miasto_na_prawach))
    )

  #> Nazwa kolumny ze zmianą ludności na 1000 mieszkańców.
  y <- "zmiana_ludnosci_1000"
  #> BILANS LUDNOŚCI: sk = przyrost naturalny + saldo migracji.
  #> Tyle powinna wynosić zmiana ludności, jeśli granice się nie zmieniły.
  sk <- df$przyrost_naturalny_1000 + df$saldo_migracji_1000
  #> Artefakt (zmiana granic) = oba wskaźniki są dostępne i różnią się o więcej
  #> niż PROG_ARTEFAKTU (5 promili). Wynik: TRUE/FALSE dla każdego wiersza.
  #> Uwaga: w latach 2011-2013 brak salda migracji, więc tam reguła nie działa.
  artefakt <- !is.na(sk) & !is.na(df[[y]]) & abs(df[[y]] - sk) > PROG_ARTEFAKTU
  #> Dodaj trzy kolumny:
  df %>% mutate(
    #> dep_surowe: oryginalna zmiana ludności (do porównań);
    dep_surowe    = .data[[y]],
    #> zmiana_granic: czy wykryto artefakt;
    zmiana_granic = artefakt,
    #> dep: ZMIENNA ZALEŻNA. Gdy artefakt, bierzemy wartość z bilansu (sk),
    #> w przeciwnym razie oryginalną zmianę ludności. (Artefaktów jest 10.)
    dep           = ifelse(artefakt, sk, .data[[y]])
  )
}

# klasyfikacja peryferyjności (tercyle)
#> FUNKCJA: dzieli powiaty na peryferie, półperyferie i rdzeń.
#> lata = LATA_BAZOWE (2011-2013), czyli okres przed prognozą.
sklasyfikuj_peryferyjnosc <- function(df, lata = LATA_BAZOWE) {
  #> Pomocnicza funkcja z: standaryzacja (odejmij średnią, podziel przez
  #> odchylenie standardowe). Dzięki temu cechy w różnych jednostkach
  #> (zł, %, osoby/km2) da się uśrednić.
  z    <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
  #> Cztery składowe indeksu centralności.
  comp <- c("gestosc_zaludnienia", "wage_rel", "podmioty_1000", "doch_wlasne_pc")

  #> Weź dane:
  df %>%
    #> tylko z lat bazowych;
    filter(rok %in% lata) %>%
    #> dla każdego powiatu...
    group_by(kod_powiatu) %>%
    #> ...średnia każdej składowej z lat 2011-2013 (jeden wiersz na powiat);
    summarise(across(all_of(comp), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
    #> zamień nieskończoności na NA,
    mutate(across(all_of(comp), ~ replace(.x, !is.finite(.x), NA_real_)),
           #> a gęstość zlogarytmuj (Warszawa ma 4000 os./km2, wieś 20; logarytm
           #> zmniejsza dominację wielkich miast).
           gestosc_zaludnienia = log(gestosc_zaludnienia)) %>%
    #> Następnie:
    mutate(
      #> indeks = średnia z czterech standaryzowanych składowych (rowMeans);
      indeks_rdzeniowosci = rowMeans(across(all_of(comp), z), na.rm = TRUE),
      #> ntile(..., 3) dzieli powiaty na 3 równe grupy według indeksu:
      #> 1 = najniższy indeks (peryferie), 3 = najwyższy (rdzeń);
      klasa = factor(ntile(indeks_rdzeniowosci, 3),
                     #> factor nadaje grupom nazwy.
                     labels = c("peryferyjne", "polperyferyjne", "rdzeniowe"))
    ) %>%
    #> Zwróć tylko kod powiatu, klasę i wartość indeksu.
    select(kod_powiatu, klasa, indeks_rdzeniowosci)
}

# centroidy powiatów [km]
#> FUNKCJA: wczytuje środki geometryczne (centroidy) powiatów i przelicza
#> stopnie geograficzne na kilometry.
wczytaj_wspolrzedne <- function() {
  #> Ścieżka pliku.
  plik <- file.path(UPLOADS, "centroidy_powiatow.csv")
  #> Jeśli pliku nie ma, zwróć NULL (analizy przestrzenne zostaną pominięte).
  if (!file.exists(plik)) return(NULL)
  #> Wczytaj: kod powiatu, długość (lon) i szerokość (lat) geograficzna.
  w <- read.csv(plik, stringsAsFactors = FALSE)
  #> Średnia szerokość geograficzna Polski w radianach (potrzebna do przeliczenia).
  lat0 <- mean(w$lat) * pi / 180
  #> Zwróć tabelę:
  #> kod jako tekst,
  data.frame(kod = as.character(w$kod_powiatu),
             #> długość i...
             lon = w$lon,
             #> ...szerokość geograficzna,
             lat = w$lat,
             #> x w km: 1 stopień długości = 111,32 km * cos(szerokości) (im bliżej
             #> bieguna, tym "węższe" stopnie);
             x   = w$lon * cos(lat0) * 111.32,
             #> y w km: 1 stopień szerokości = ok. 110,57 km.
             y   = w$lat * 110.57)
}

# odległość od miasta wojewódzkiego
#> FUNKCJA: odległość każdego powiatu od NAJBLIŻSZEGO miasta wojewódzkiego.
odleglosc_od_stolic <- function(coords) {
  #> Wczytaj tabelę łączącą kody 4-cyfrowe (mapa) z kodami 11-cyfrowymi (dane);
  #> colClasses = "character": wszystko jako tekst.
  mapowanie <- read.csv(file.path(UPLOADS, "powiaty_mapowanie_kodow.csv"),
                        colClasses = "character", fileEncoding = "UTF-8")
  #> Uzupełnij kod 4-cyfrowy zerami z przodu (np. 264 -> "0264").
  mapowanie$JPT_KOD_JE <- sprintf("%04d", as.integer(mapowanie$JPT_KOD_JE))
  #> Kody 11-cyfrowe powiatów, które są miastami wojewódzkimi.
  kody_stolic <- mapowanie$kod_powiatu[mapowanie$JPT_KOD_JE %in% STOLICE_WOJ]
  #> Wybierz ich współrzędne.
  stolice <- coords[coords$kod %in% kody_stolic, ]
  #> Kontrola: jeśli znaleziono mniej niż 15 z 18 miast, coś jest nie tak...
  if (nrow(stolice) < 15) {
    #> ...zatrzymaj skrypt z błędem.
    stop("Nie znaleziono centroidów miast wojewódzkich (", nrow(stolice), ").")
  }
  #> Macierz kwadratów odległości: wiersz = powiat, kolumna = miasto wojewódzkie.
  #> outer liczy różnicę dla każdej pary; (dx)^2 + (dy)^2 = Pitagoras.
  D <- outer(coords$x, stolice$x, "-")^2 + outer(coords$y, stolice$y, "-")^2
  #> Zwróć tabelę:
  data.frame(kod_powiatu = coords$kod,
             #> odległość = pierwiastek z najmniejszego kwadratu odległości w wierszu
             #> (apply(D, 1, min) = minimum w każdym wierszu). Odległość po prostej.
             odl_stolica_km = sqrt(apply(D, 1, min)))
}

# cechy stałe w czasie
#> FUNKCJA: lista cech stałych w czasie obecnych w danych
#> (dziś jedna: odległość od stolicy województwa).
cechy_statyczne <- function(d) intersect("odl_stolica_km", names(d))

# nazwy powiatów
#> FUNKCJA: dokleja nazwy powiatów do rankingu ryzyka.
dolacz_nazwy_powiatow <- function(ranking) {
  #> Ścieżka do tabeli z nazwami.
  plik <- file.path(UPLOADS, "powiaty_mapowanie_kodow.csv")
  #> Jeśli pliku nie ma, zatrzymaj z błędem.
  if (!file.exists(plik)) {
    #> Zatrzymaj skrypt z komunikatem o braku pliku.
    stop("Brak pliku powiaty_mapowanie_kodow.csv.")
  }
  #> Wczytaj tabelę (polskie znaki: UTF-8)...
  mapowanie <- read.csv(
    plik, stringsAsFactors = FALSE, check.names = FALSE,
    fileEncoding = "UTF-8"
  ) %>%
    #> ...zostaw kod i nazwę (kolumna JPT_NAZWA_ z danych GIS);
    transmute(
      kod_powiatu = trimws(as.character(kod_powiatu)),
      nazwa_powiatu = trimws(as.character(`JPT_NAZWA_`))
    ) %>%
    #> usuń puste;
    filter(nzchar(kod_powiatu), nzchar(nazwa_powiatu)) %>%
    #> zostaw jeden wiersz na kod.
    distinct(kod_powiatu, .keep_all = TRUE)

  #> Doklej nazwy do rankingu:
  ranking %>%
    left_join(mapowanie, by = "kod_powiatu") %>%
    #> jeśli nazwy brak, wpisz "kod ..." zamiast niej;
    mutate(
      nazwa_powiatu = if_else(
        is.na(nazwa_powiatu) | !nzchar(nazwa_powiatu),
        paste0("kod ", kod_powiatu),
        nazwa_powiatu
      )
    ) %>%
    #> ustaw kolejność kolumn: miejsce w rankingu, kod, nazwa, potem reszta.
    select(ranking_ryzyka, kod_powiatu, nazwa_powiatu, everything())
}

# granice powiatów
#> FUNKCJA: wczytuje granice powiatów do map.
wczytaj_granice <- function() {
  #> Mapy wymagają pakietu sf (dane przestrzenne); bez niego zatrzymaj z błędem.
  if (!requireNamespace("sf", quietly = TRUE)) {
    #> Zatrzymaj skrypt: bez pakietu sf nie da się rysować map.
    stop("Mapy wymagają pakietu 'sf': install.packages('sf').")
  }
  #> Tabela łącząca kody 4-cyfrowe z 11-cyfrowymi:
  mapowanie <- read.csv(file.path(UPLOADS, "powiaty_mapowanie_kodow.csv"),
                        colClasses = "character", fileEncoding = "UTF-8") %>%
    #> kod 4-cyfrowy z zerami z przodu,
    transmute(JPT_KOD_JE = sprintf("%04d", as.integer(JPT_KOD_JE)),
              #> kod 11-cyfrowy.
              kod_powiatu = trimws(kod_powiatu))
  #> Wczytaj granice (wielokąty) z pliku GeoJSON; quiet = TRUE: bez komunikatów.
  g <- sf::st_read(file.path(UPLOADS, "powiaty.geojson"), quiet = TRUE)
  #> Ujednolić kod 4-cyfrowy w granicach.
  g$JPT_KOD_JE <- sprintf("%04d", as.integer(g$JPT_KOD_JE))
  #> Połącz granice z kodami 11-cyfrowymi (merge = łączenie tabel).
  g <- merge(g, mapowanie, by = "JPT_KOD_JE", all.x = TRUE)
  #> Nazwa powiatu do etykiet.
  g$nazwa <- g$JPT_NAZWA_
  #> st_make_valid naprawia ewentualne błędy geometrii (np. przecinające się
  #> krawędzie). Wynik funkcji = mapa z kodami.
  sf::st_make_valid(g)
}

# audyt pokrycia źródeł
#> FUNKCJA: sprawdza, które pary powiat-rok są w którym źródle danych.
audyt_pokrycia_zrodel <- function() {
  #> Z danych ekonomicznych weź tylko kod i rok...
  eko <- read_excel(file.path(UPLOADS, "dataset.xlsx")) %>%
    transmute(kod_powiatu = trimws(as.character(kod_powiatu)),
              rok = as.integer(rok))
  #> ...to samo z demograficznych...
  demo <- read_excel(file.path(UPLOADS, "dataset_demografia_depopulacja.xlsx")) %>%
    transmute(kod_powiatu = trimws(as.character(kod_powiatu)),
              rok = as.integer(rok))
  #> ...i z dml_panel_ml.csv.
  ml <- wczytaj_panel_ml()

  #> Unikalne pary w danych ekonomicznych;
  klucze_eko <- distinct(eko)
  #> w demograficznych;
  klucze_demo <- distinct(demo)
  #> w dml_panel_ml.
  klucze_ml <- select(ml, all_of(KEY))
  #> full_join (zachowuje WSZYSTKIE pary z obu stron): oznacz, w których
  #> źródłach dana para występuje (obecne_eko, obecne_demo, obecne_ml).
  wszystkie <- full_join(
    distinct(klucze_eko, across(all_of(KEY)), obecne_eko = TRUE),
    distinct(klucze_demo, across(all_of(KEY)), obecne_demo = TRUE),
    by = KEY
  ) %>%
    full_join(
      distinct(klucze_ml, across(all_of(KEY)), obecne_ml = TRUE),
      by = KEY
    ) %>%
    #> Brak w źródle (NA) zamień na FALSE.
    mutate(across(starts_with("obecne_"), ~ replace_na(.x, FALSE)),
           #> Status pary:
           status = case_when(
             #> tylko w demografii;
             !obecne_eko & obecne_demo ~ "tylko_demografia",
             #> tylko w ekonomii;
             obecne_eko & !obecne_demo ~ "tylko_ekonomia",
             #> w obu, ale nie w panelu ML;
             obecne_eko & obecne_demo & !obecne_ml ~ "brak_w_panelu_ml",
             #> we wszystkich (TRUE ~ to "w każdym innym przypadku").
             TRUE ~ "wspolny_klucz"
           ))

  #> Podsumowanie dla każdego pliku:
  podsumowanie <- bind_rows(
    #> nazwa pliku, liczba wierszy, liczba unikalnych par, liczba duplikatów
    #> (wiersze minus unikalne pary; tu widać 16- i 32-krotne kopie).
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
  #> Zapisz podsumowanie.
  zapisz(podsumowanie, "audyt_pokrycia_zrodel.csv")
  #> Zapisz listę par, które nie są we wszystkich źródłach.
  zapisz(filter(wszystkie, status != "wspolny_klucz"), "brakujace_klucze_zrodel.csv")
  #> invisible: zwróć wynik bez wypisywania go w konsoli.
  invisible(podsumowanie)
}

# zakresy zbiorów danych
#> FUNKCJA: zapisuje, ile obserwacji, powiatów i lat ma każdy zbiór danych.
raportuj_zakresy_modeli <- function(panel, d, d_panel) {
  #> Tabela z trzema wierszami (trzy zbiory):
  data.frame(
    #> panel po czyszczeniu, dane do regresji FE, dane do XGBoost;
    zbior = c("panel_clean", "regresja_FE", "modele_panelowe_XGBoost"),
    #> liczba obserwacji w każdym;
    obserwacje = c(nrow(panel), nrow(d), nrow(d_panel)),
    #> liczba powiatów;
    powiaty = c(n_distinct(panel$kod_powiatu),
                n_distinct(d$kod_powiatu),
                n_distinct(d_panel$kod_powiatu)),
    #> pierwszy rok;
    rok_min = c(min(panel$rok), min(d$rok), min(d_panel$rok)),
    #> ostatni rok;
    rok_max = c(max(panel$rok), max(d$rok), max(d_panel$rok)),
    #> uwagi (zbiory są mniejsze, bo opóźnienia "zjadają" pierwsze lata,
    #> a wiersze z brakami są usuwane: complete-case = tylko pełne wiersze).
    uwaga = c(
      "Po agregacji duplikatów; bez imputacji.",
      "Complete-case dla zmiennych regresji; główny wynik.",
      "Complete-case po utworzeniu opóźnień; pierwsze dwa lata odpadają."
    )
  ) %>%
    #> Zapisz do outputs.
    zapisz("zakresy_modeli.csv")
}

# ETAP: dane
#> ETAP 1 (uruchamiany z main): spina wszystkie funkcje tej części.
etap_dane <- function() {
  #> Wczytaj i oczyść dane, dodaj zmienne i dep, sprawdź składniki bilansu.
  #> Czytaj od środka: wczytaj_i_oczysc -> dodaj_zmienne -> wzbogac_panel_ml.
  panel <- wzbogac_panel_ml(dodaj_zmienne(wczytaj_i_oczysc()))
  #> Współrzędne powiatów w km.
  coords <- wczytaj_wspolrzedne()
  #> Jeśli są...
  if (!is.null(coords)) {
    #> ...dołącz odległość od najbliższego miasta wojewódzkiego.
    panel <- left_join(panel, odleglosc_od_stolic(coords), by = "kod_powiatu")
  }
  #> Klasyfikacja na wszystkich 380 powiatach (lata 2011-2013).
  klasy <- sklasyfikuj_peryferyjnosc(panel)
  #> Sprawdź wpływ korekty BDL na klasy (zapis do outputs).
  wplyw_korekty_na_klasy(klasy, coords)
  #> Zapisz klasy.
  zapisz(klasy, "klasy_peryferyjnosci.csv")
  #> panel_all: wszystkie powiaty z dołączoną klasą, od 2011 r.
  #> (rok 2010 ma błędne dane o zmianie ludności, więc odpada).
  panel_all <- left_join(panel, klasy, by = "kod_powiatu") %>% filter(rok >= 2011)
  #> panel: tylko 127 powiatów peryferyjnych. To główna próba analizy.
  #> droplevels usuwa nieużywane poziomy klasy.
  panel <- panel_all %>% filter(klasa == "peryferyjne") %>% droplevels()
  #> Granice powiatów do map.
  granice <- wczytaj_granice()
  #> Audyt źródeł danych.
  audyt_pokrycia_zrodel()
  #> Raport jakości danych peryferii.
  raport_jakosci_danych(panel)
  #> Wykresy artefaktów zmian granic (funkcja w części 6).
  wykresy_artefaktow(panel)
  #> Zapisz oczyszczony panel.
  zapisz(panel, "panel_clean.csv")
  #> Macierz do regresji: opóźnione i standaryzowane predyktory (część 2).
  m <- przygotuj_macierz(panel)
  #> Zapisz zakresy zbiorów.
  raportuj_zakresy_modeli(panel, m$d, przygotuj_dane_xgb_panel(panel, coords = NULL)$d)
  #> Analiza wrażliwości na brak danych o lekarzach w 2012 r. (część 2).
  analiza_wrazliwosci_lekarze(panel)
  #> Zwróć wszystko w jednej liście, z której korzystają kolejne etapy:
  #> panel (peryferie), panel_all (wszystkie), coords, klasy, granice,
  #> d i zpreds (dane do regresji i nazwy standaryzowanych predyktorów).
  list(panel = panel, panel_all = panel_all, coords = coords, klasy = klasy,
       granice = granice, d = m$d, zpreds = m$zpreds)
}

#> ######## CZĘŚĆ 2. EKONOMETRIA: OLS, FE, Hausman i modele przestrzenne ########
#> Pytanie tej części: które cechy wiążą się z odpływem ludności i jak silnie?
# 2. EKONOMETRIA -------------------------------------------------------------

# macierz regresji (t-1, standaryzacja)
#> FUNKCJA: przygotowuje dane do regresji: predyktory z poprzedniego roku (t-1)
#> i standaryzowane, żeby współczynniki dało się porównać między sobą.
przygotuj_macierz <- function(df) {
  #> Weź dane...
  d <- df %>%
    #> ...posortuj po powiecie i roku (ważne dla lag: poprzedni wiersz = poprzedni rok);
    arrange(kod_powiatu, rok) %>%
    #> grupuj po powiecie (żeby lag nie brał wartości z innego powiatu);
    group_by(kod_powiatu) %>%
    #> zlogarytmuj gęstość zaludnienia (silnie prawoskośna: kilka wielkich miast);
    mutate(gestosc_zaludnienia = log(gestosc_zaludnienia),
           #> wszystkie 9 predyktorów zastąp ich wartością z POPRZEDNIEGO roku (lag 1).
           #> Powód: sytuacja z zeszłego roku wpływa na decyzje o wyjeździe w tym roku.
           #> Poza tym gęstość, firmy na 1000 itd. są liczone na mieszkańca, więc
           #> bieżąca zmiana ludności zmieniałaby je "z definicji" w tym samym roku.
           across(all_of(names(PREDYKTORY_PANEL)), ~ dplyr::lag(.x, 1))) %>%
    #> zdejmij grupowanie;
    ungroup() %>%
    #> zostaw: predyktory, dep, kod, rok, miasto;
    select(all_of(c(names(PREDYKTORY_PANEL), "dep", "kod_powiatu", "rok", "miasto"))) %>%
    #> drop_na usuwa wiersze z jakimkolwiek brakiem (pierwszy rok każdego powiatu
    #> odpada, bo nie ma dla niego wartości z poprzedniego roku).
    drop_na()
  #> Dla każdego predyktora utwórz wersję standaryzowaną (końcówka _z):
  #> scale() = (x - średnia) / odchylenie standardowe. Współczynnik przy _z
  #> mówi: o ile promili zmienia się dep, gdy cecha rośnie o 1 odchylenie
  #> standardowe. Dzięki temu efekty cech w różnych jednostkach są porównywalne.
  for (nm in names(PREDYKTORY_PANEL)) d[[paste0(nm, "_z")]] <- as.numeric(scale(d[[nm]]))
  #> Zwróć dane (d) i listę nazw standaryzowanych predyktorów (zpreds).
  list(d = d, zpreds = paste0(names(PREDYKTORY_PANEL), "_z"))
}

# pooled OLS
#> FUNKCJA: POOLED OLS. Pytanie: dlaczego jedne powiaty tracą więcej niż inne?
#> Wszystkie obserwacje traktowane razem (porównanie MIĘDZY powiatami).
regresja_laczna <- function(d, zpreds) {
  #> Prawa strona równania: predyktory; jeśli w danych są i miasta, i powiaty
  #> ziemskie, dodaj zmienną miasto (w samych peryferiach miast nie ma).
  rhs <- if (n_distinct(d$miasto) > 1) c(zpreds, "miasto") else zpreds
  #> Zbuduj formułę jako tekst, np. "dep ~ x1_z + x2_z + ... | rok".
  #> "| rok" = efekty stałe roku: odejmują wspólne dla wszystkich powiatów
  #> wstrząsy danego roku (np. COVID w 2020-2021).
  f <- as.formula(paste("dep ~", paste(rhs, collapse = " + "), "| rok"))
  #> feols oszacuje model. cluster = ~kod_powiatu: błędy standardowe odporne
  #> na to, że obserwacje jednego powiatu z różnych lat są powiązane.
  #> (Wynik: R2 = 0,75; najsilniejszy efekt: udział 65+.)
  feols(f, data = d, cluster = ~kod_powiatu)
}

# panel FE + test Hausmana
#> FUNKCJA: MODEL FE (efekty stałe) i TEST HAUSMANA.
#> Pytanie FE: gdy w danym powiecie cecha się zmienia, czy zmienia się odpływ?
modele_panelowe <- function(d, zpreds) {
  #> Prawa strona: wszystkie standaryzowane predyktory połączone znakiem "+".
  rhs <- paste(zpreds, collapse = " + ")

  #> FE dwukierunkowy: "| kod_powiatu + rok". Efekt stały powiatu usuwa wszystko,
  #> co w powiecie stałe (położenie, historia, kultura); efekt roku usuwa
  #> wspólne wstrząsy. Zostaje tylko zmienność W CZASIE wewnątrz powiatu.
  #> (Wynik: R2 within = 0,08; istotne: udział 65+, gęstość, inwestycje.)
  fe <- feols(as.formula(paste("dep ~", rhs, "| kod_powiatu + rok")),
              data = d, cluster = ~kod_powiatu)

  #> Do testu Hausmana potrzebny jest pakiet plm i jego format danych:
  #> pdata.frame mówi, które kolumny to jednostka i czas.
  pd   <- pdata.frame(as.data.frame(d), index = c("kod_powiatu", "rok"))
  #> Formuła z latami jako zmiennymi 0/1 (factor(rok)).
  f_pl <- as.formula(paste("dep ~", rhs, "+ factor(rok)"))
  #> Model FE w plm ("within").
  fe_p <- plm(f_pl, data = pd, model = "within")
  #> Model RE (efekty losowe): zakłada, że cechy powiatu niezależne od jego
  #> stałych, nieobserwowanych właściwości.
  re_p <- plm(f_pl, data = pd, model = "random")
  #> phtest = test Hausmana: czy FE i RE dają istotnie różne wyniki?
  #> Jeśli tak (niska p-wartość), założenie RE nie działa i właściwy jest FE.
  #> Zwróć model FE i wynik testu.
  list(fe = fe, haus = phtest(fe_p, re_p))
}

# prognoza FE
#> FUNKCJA: prognoza modelem FE (używana do porównań z modelami ML).
predykcja_fe <- function(train, test, cechy) {
  #> Usuń cechy stałe w czasie (współrzędne, odległość): w FE i tak znikają,
  #> bo pochłania je efekt stały powiatu.
  cechy_fe <- setdiff(cechy, c("x", "y", "odl_stolica_km"))
  #> Formuła: dep ~ cechy | kod_powiatu.
  formula_fe <- as.formula(paste(
    "dep ~", paste(cechy_fe, collapse = " + "), "| kod_powiatu"
  ))
  #> Oszacuj FE na danych uczących.
  model <- fixest::feols(formula_fe, data = train)
  #> Przewiduj dla danych testowych (każdy powiat ma swoją stałą).
  as.numeric(predict(model, newdata = test))
}

# macierz sąsiedztwa (queen)
#> FUNKCJA: macierz sąsiedztwa: kto z kim graniczy.
sasiedztwo_graniczne <- function(kody, granice) {
  #> Wybierz granice powiatów w kolejności "kody" i przelicz na układ
  #> współrzędnych 2180 (polski PUWG 1992, w metrach); popraw geometrię.
  g <- sf::st_make_valid(sf::st_transform(
    granice[match(kody, granice$kod_powiatu), ], 2180))
  #> poly2nb: sąsiedzi = powiaty, które się stykają. queen = TRUE: wystarczy
  #> wspólny punkt (jak ruch hetmana w szachach). snap = 10: tolerancja 10 m
  #> na drobne niedokładności granic.
  nb <- spdep::poly2nb(g, queen = TRUE, snap = 10)
  #> Powiaty bez żadnego sąsiada (np. miasto otoczone, ale z błędem granicy).
  bez_sasiadow <- which(spdep::card(nb) == 0)
  #> Jeśli takie są...
  if (length(bez_sasiadow) > 0) {
    #> ...znajdź dla nich najbliższy powiat po centroidach (k = 1)...
    knn <- spdep::knn2nb(spdep::knearneigh(sf::st_coordinates(
      sf::st_centroid(sf::st_geometry(g))), k = 1))
    #> ...i ustaw go jako sąsiada.
    for (i in bez_sasiadow) nb[[i]] <- knn[[i]]
  }
  #> nb2listw: wagi sąsiadów; style = "W": wagi w wierszu sumują się do 1,
  #> czyli "cecha sąsiadów" = średnia cechy sąsiadów.
  lw <- spdep::nb2listw(nb, style = "W")
  #> Zwróć: listę sąsiadów, wagi i tę samą macierz wag w zwykłej postaci (Wm).
  list(nb = nb, lw = lw, Wm = spdep::listw2mat(lw))
}

# cechy sąsiadów W·X, W·y
#> FUNKCJA: cechy sąsiadów (W·X i W·y) do modeli ML: średnia każdej cechy
#> u sąsiadów z poprzedniego roku.
cechy_sdm <- function(panel_all, granice) {
  #> Kody powiatów obecnych i w danych, i na mapie (posortowane).
  kody <- sort(intersect(unique(panel_all$kod_powiatu), granice$kod_powiatu))
  #> Macierz 0/1: 1 = powiaty graniczą.
  A <- (sasiedztwo_graniczne(kody, granice)$Wm > 0) * 1
  #> Zmienne: 9 predyktorów i dep.
  zmienne <- c(names(PREDYKTORY_PANEL), "dep")
  #> Wszystkie lata w danych.
  lata <- sort(unique(panel_all$rok))
  #> Dla każdego roku r:
  wynik <- bind_rows(lapply(lata, function(r) {
    #> dane z roku r;
    dr <- panel_all %>% filter(rok == r)
    #> wynik zapisujemy jako cechę roku r+1 (wartość sąsiadów sprzed roku);
    out <- data.frame(kod_powiatu = kody, rok = r + 1)  # wartość z r -> cecha dla r+1
    #> dla każdej zmiennej:
    for (v in zmienne) {
      #> wartości w kolejności kodów;
      x <- dr[[v]][match(kody, dr$kod_powiatu)]
      #> które są dostępne;
      ok <- is.finite(x)
      #> braki zamień na 0 (żeby nie psuły sumy);
      x0 <- ifelse(ok, x, 0)
      #> A %*% x0 = suma wartości sąsiadów; dzielona przez liczbę sąsiadów z danymi
      #> = ŚREDNIA u sąsiadów (pmax(..., 1) chroni przed dzieleniem przez 0);
      out[[paste0("W_", v, "_lag1")]] <- as.numeric(A %*% x0) / pmax(as.numeric(A %*% ok), 1)
      #> gdy żaden sąsiad nie ma danych, wpisz NA.
      out[[paste0("W_", v, "_lag1")]][as.numeric(A %*% ok) == 0] <- NA_real_
    }
    out
  }))
  #> Zwróć tabelę cech sąsiadów dla wszystkich lat.
  wynik
}

# ekonometria przestrzenna: LM, SAR, SEM, SDM, SDEM
#> FUNKCJA: EKONOMETRIA PRZESTRZENNA na wszystkich 380 powiatach.
#> Pytanie: czy sąsiedzi mają znaczenie i jak duży jest efekt "przelewania się"?
ekonometria_przestrzenna <- function(panel_all, granice) {
  #> Te same dane co w regresji (t-1, standaryzowane).
  m <- przygotuj_macierz(panel_all)
  #> Same dane (m to lista: dane + nazwy predyktorów).
  d <- m$d
  #> Lata w danych.
  lata <- sort(unique(d$rok))
  #> Zostaw powiaty z kompletem lat (modele przestrzenne wymagają pełnego panelu).
  pelne <- d %>% count(kod_powiatu) %>% filter(n == length(lata)) %>% pull(kod_powiatu)
  #> I tylko te, które są na mapie.
  kody <- sort(intersect(pelne, granice$kod_powiatu))
  #> Posortuj najpierw po roku, potem po kodzie (wymóg pakietu splm).
  d <- d %>% filter(kod_powiatu %in% kody) %>% arrange(rok, kod_powiatu) %>%
    as.data.frame()

  #> Macierz sąsiedztwa dla tych powiatów.
  S <- sasiedztwo_graniczne(kody, granice)
  #> Rozpakuj jej elementy do krótszych nazw.
  nb <- S$nb; lw <- S$lw; Wm <- S$Wm

  #> Nazwy cech sąsiadów: W_ + nazwa predyktora.
  wx <- paste0("W_", m$zpreds)
  #> Dla każdego predyktora...
  for (j in seq_along(m$zpreds)) {
    #> ...utwórz pustą kolumnę...
    d[[wx[j]]] <- NA_real_
    #> ...i dla każdego roku...
    for (r in lata) {
      #> ...wybierz wiersze tego roku...
      i <- which(d$rok == r)
      #> ...policz średnią u sąsiadów (macierz wag razy wektor cechy).
      d[[wx[j]]][i] <- as.numeric(Wm %*% d[[m$zpreds[j]]][i])
    }
  }

  #> Formuła bez cech sąsiadów (dla SAR, SEM, SARAR).
  f <- as.formula(paste("dep ~", paste(m$zpreds, collapse = " + ")))
  #> Formuła z cechami sąsiadów (dla SDM, SDEM).
  f_wx <- as.formula(paste("dep ~", paste(c(m$zpreds, wx), collapse = " + ")))
  #> Kolumny indeksu panelu.
  idx <- c("kod_powiatu", "rok")

  #> Model FE (bez przestrzeni) jako punkt odniesienia...
  fe <- feols(as.formula(paste("dep ~", paste(m$zpreds, collapse = " + "),
                               "| kod_powiatu + rok")), data = d)
  #> ...i jego reszty (błędy).
  d$reszta_fe <- resid(fe)
  #> Test Morana dla reszt FE w każdym roku: czy błędy sąsiadów są podobne?
  #> Jeśli tak, FE pomija coś przestrzennego.
  moran_fe <- bind_rows(lapply(lata, function(r) {
    t <- spdep::moran.test(d$reszta_fe[d$rok == r], lw, alternative = "two.sided")
    #> Zapisz statystykę I Morana i p-wartość.
    data.frame(rok = r, moran_i = unname(t$estimate[1]), p = t$p.value)
  }))

  #> Testy LM: który model przestrzenny jest potrzebny?
  #> lml = opóźnienie przestrzenne (SAR), lme = błąd przestrzenny (SEM),
  #> rlml/rlme = ich wersje odporne (wiarygodniejsze, gdy oba sygnały naraz).
  lm_testy <- bind_rows(lapply(c("lml", "lme", "rlml", "rlme"), function(tt) {
    #> tryCatch: jeśli test się wysypie, nie przerywaj skryptu, tylko zwróć NA.
    r <- tryCatch(splm::slmtest(f, data = d, listw = lw, test = tt,
                                model = "within", effect = "twoways",
                                index = idx),
                  error = function(e) NULL)
    if (is.null(r)) return(data.frame(test = tt, statystyka = NA, p = NA))
    #> Zapisz statystykę i p-wartość testu.
    data.frame(test = tt, statystyka = unname(r$statistic), p = r$p.value)
  })) %>%
    #> Dodaj czytelny opis każdego testu.
    mutate(opis = c(lml = "LM-lag (SAR)", lme = "LM-error (SEM)",
                    rlml = "odporny LM-lag", rlme = "odporny LM-error")[test])

  #> Pięć modeli przestrzennych (wszystkie z efektami stałymi powiatu i roku):
  spec <- list(
    #> SAR: odpływ zależy od odpływu u sąsiadów (W·y);
    SAR   = list(f = f,    lag = TRUE,  err = "none"),
    #> SEM: błędy sąsiadów są skorelowane (pominięte czynniki regionalne);
    SEM   = list(f = f,    lag = FALSE, err = "b"),
    #> SARAR: jedno i drugie;
    SARAR = list(f = f,    lag = TRUE,  err = "b"),
    #> SDM: W·y plus cechy sąsiadów (W·X);
    SDM   = list(f = f_wx, lag = TRUE,  err = "none"),
    #> SDEM: cechy sąsiadów plus skorelowane błędy.
    SDEM  = list(f = f_wx, lag = FALSE, err = "b"))
  #> Oszacuj każdy model funkcją spml (pakiet splm).
  modele <- lapply(spec, function(s)
    splm::spml(s$f, data = d, index = idx, listw = lw, model = "within",
               effect = "twoways", lag = s$lag, spatial.error = s$err))
  #> Zbierz współczynniki wszystkich modeli w jedną tabelę:
  wsp <- bind_rows(lapply(names(modele), function(nm) {
    #> tabela współczynników z podsumowania modelu;
    ct <- summary(modele[[nm]])$CoefTable
    #> model, nazwa zmiennej (bez _z), beta, błąd standardowy, p-wartość.
    data.frame(model = nm, zmienna = sub("_z$", "", rownames(ct)),
               beta = ct[, 1], se = ct[, 2], p = ct[, 4], row.names = NULL)
  })) %>%
    #> Popraw nazwy parametrów przestrzennych: w splm "lambda" oznacza
    #> opóźnienie przestrzenne, a "rho" błąd przestrzenny (odwrotnie niż w
    #> wielu podręcznikach), więc nadajemy im jednoznaczne opisy.
    mutate(zmienna = case_when(
      zmienna == "lambda" ~ "rho_W_y (opóźnienie przestrzenne)",
      zmienna == "rho" ~ "lambda_W_e (błąd przestrzenny)",
      TRUE ~ sub("^W_(.*)_z$", "W_\\1", zmienna)))
  #> Dodaj na początek tabeli współczynniki zwykłego FE (do porównania).
  wsp <- bind_rows(
    data.frame(model = "FE", zmienna = sub("_z$", "", names(coef(fe))),
               beta = unname(coef(fe)), se = unname(se(fe)), p = unname(pvalue(fe))),
    wsp)

  #> TEST WALDA dla SDM: czy cechy sąsiadów (W·X) są łącznie istotne?
  #> Jeśli nie, wystarczyłby prostszy SAR. (Wynik: istotne, p < 0,001.)
  wald <- tryCatch({
    #> Model SDM;
    mod <- modele$SDM
    #> jego współczynniki i macierz kowariancji;
    b <- mod$coefficients; V <- as.matrix(mod$vcov)
    #> dopasuj nazwy wierszy/kolumn macierzy do współczynników;
    nm_v <- if (nrow(V) == length(b)) names(b) else setdiff(names(b), "lambda")
    dimnames(V) <- list(nm_v, nm_v)
    #> wybierz tylko współczynniki cech sąsiadów (theta);
    th <- intersect(wx, nm_v)
    #> statystyka Walda: theta' * V^-1 * theta (solve = odwrotność macierzy);
    stat <- as.numeric(t(b[th]) %*% solve(V[th, th]) %*% b[th])
    #> tabela wyniku: chi2, liczba stopni swobody i p-wartość.
    data.frame(test = "Wald: theta (WX) = 0, SDM -> SAR", chi2 = stat,
               df = length(th), p = pchisq(stat, length(th), lower.tail = FALSE))
  #> W razie błędu wypisz komunikat i zwróć NULL.
  }, error = function(e) { message("Wald SDM: ", conditionMessage(e)); NULL })

  #> EFEKTY BEZPOŚREDNIE I POŚREDNIE. W modelu z W·y zmiana cechy w powiecie
  #> wpływa na sąsiadów, a to wraca do powiatu, więc beta nie jest pełnym efektem.
  #> Bezpośredni = wpływ cechy powiatu na ten powiat;
  #> pośredni = wpływ przez sąsiadów; całkowity = suma.
  efekty <- function(nazwa) {
    #> Współczynniki modelu;
    ct <- summary(modele[[nazwa]])$CoefTable
    #> pozycja parametru przestrzennego;
    i_rho <- which(rownames(ct) == "lambda")
    #> pozycje predyktorów;
    i_b <- match(m$zpreds, rownames(ct))
    #> pozycje cech sąsiadów;
    i_t <- match(wx, rownames(ct))
    #> czy model ma cechy sąsiadów (SDM tak, SAR nie).
    ma_theta <- all(!is.na(i_t))
    #> Funkcja licząca efekty dla danych parametrów:
    licz <- function(rho, beta, theta) {
      #> S = (I - rho*W)^-1: "mnożnik przestrzenny", który sumuje wszystkie
      #> odbicia efektu między sąsiadami;
      S <- solve(diag(nrow(Wm)) - rho * Wm)
      #> średnia przekątnej S i S*W (efekt na sam powiat);
      dS <- mean(diag(S)); dSW <- mean(diag(S %*% Wm))
      #> brak cech sąsiadów = theta równe 0;
      if (is.null(theta)) theta <- 0 * beta
      #> efekt bezpośredni;
      bezp <- beta * dS + theta * dSW
      #> efekt całkowity = (beta + theta) / (1 - rho);
      tot <- (beta + theta) / (1 - rho)
      #> pośredni = całkowity minus bezpośredni.
      cbind(bezposredni = bezp, posredni = tot - bezp, calkowity = tot)
    }
    #> Losowanie parametrów z ich rozkładu (średnia = oszacowanie, odchylenie = SE).
    los <- function(i) rnorm(length(i), ct[i, 1], ct[i, 2])
    #> Efekty dla oszacowanych parametrów.
    est <- licz(ct[i_rho, 1], ct[i_b, 1], if (ma_theta) ct[i_t, 1] else NULL)
    #> Ziarno losowości (powtarzalność).
    set.seed(1)
    #> 500 symulacji efektów z wylosowanymi parametrami (Monte Carlo).
    sym <- replicate(500, licz(los(i_rho), los(i_b), if (ma_theta) los(i_t) else NULL))
    #> p-wartość z symulacji: jak często efekt ma przeciwny znak (dwustronnie).
    p_mc <- apply(sym, c(1, 2), function(x) min(1, 2 * min(mean(x > 0), mean(x < 0))))
    #> Tabela: model, zmienna, efekty i ich p-wartości.
    data.frame(model = nazwa, zmienna = sub("_z$", "", m$zpreds), est,
               p_bezposredni = p_mc[, 1], p_posredni = p_mc[, 2],
               p_calkowity = p_mc[, 3], row.names = NULL)
  }
  #> Policz efekty dla SAR i SDM (w razie błędu: komunikat i NULL).
  imp <- tryCatch(bind_rows(efekty("SAR"), efekty("SDM")),
                  error = function(e) { message("Impacts: ", conditionMessage(e)); NULL })

  #> Zapisz wszystkie wyniki do outputs:
  #> test Morana reszt FE;
  zapisz(moran_fe, "przestrzenne_moran_reszt_FE.csv")
  #> testy LM;
  zapisz(lm_testy, "przestrzenne_testy_LM.csv")
  #> współczynniki modeli;
  zapisz(wsp, "przestrzenne_modele_SAR_SEM.csv")
  #> test Walda (jeśli się udał);
  if (!is.null(wald)) zapisz(wald, "przestrzenne_test_Walda_SDM.csv")
  #> efekty bezpośrednie i pośrednie (jeśli się udały).
  if (!is.null(imp)) zapisz(imp, "przestrzenne_impacts.csv")
  #> Zwróć wyniki oraz liczbę powiatów i średnią liczbę sąsiadów.
  list(moran = moran_fe, lm = lm_testy, wsp = wsp, wald = wald, imp = imp,
       n_powiatow = length(kody), sasiedzi_sr = mean(spdep::card(nb)))
}

# interpolacja braków: lekarze
#> FUNKCJA: uzupełnia brakujące dane o lekarzach (cały 2012 r.) interpolacją
#> liniową: wartość z 2012 = punkt na prostej między 2011 a 2013.
imputuj_lekarzy_interpolacja <- function(panel) {
  #> Weź panel, posortuj, grupuj po powiecie i:
  panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(
      #> zapamiętaj, gdzie był brak;
      lekarze_10tys_brak = is.na(lekarze_10tys),
      #> nowa wartość lekarzy:
      lekarze_10tys = {
        #> które lata mają dane;
        ok <- !is.na(lekarze_10tys)
        #> jeśli powiat ma co najmniej 2 lata z danymi:
        if (sum(ok) >= 2) {
          #> kopia wartości;
          wartosc <- lekarze_10tys
          #> "brak wewnątrz" = brak, ale z danymi rok wcześniej i rok później
          #> (lag = poprzedni, lead = następny rok); nie wydłużamy szeregu na zewnątrz;
          wewnatrz <- is.na(wartosc) &
            !is.na(dplyr::lag(wartosc)) &
            !is.na(dplyr::lead(wartosc))
          #> jeśli takie braki są...
          if (any(wewnatrz)) {
            #> ...approx: interpolacja liniowa; rule = 1: tylko wewnątrz zakresu danych;
            wartosc[wewnatrz] <- approx(
              x = rok[ok], y = wartosc[ok], xout = rok[wewnatrz],
              rule = 1
            )$y
          }
          #> zwróć uzupełnione wartości;
          wartosc
        #> w przeciwnym razie...
        } else {
          #> ...zostaw bez zmian.
          lekarze_10tys
        }
      },
      #> Oznacz, które wartości zostały uzupełnione.
      lekarze_10tys_imputed = lekarze_10tys_brak &
        !is.na(lekarze_10tys)
    ) %>%
    ungroup() %>%
    #> Usuń pomocniczą kolumnę.
    select(-lekarze_10tys_brak)
}

# wrażliwość FE na braki: lekarze
#> FUNKCJA: czy uzupełnienie lekarzy zmienia wyniki FE? (analiza wrażliwości)
analiza_wrazliwosci_lekarze <- function(panel) {
  #> Panel z uzupełnionymi lekarzami.
  panel_imp <- imputuj_lekarzy_interpolacja(panel)
  #> Dane do regresji bez uzupełnienia...
  m0 <- przygotuj_macierz(panel)
  #> ...i z uzupełnieniem.
  m1 <- przygotuj_macierz(panel_imp)
  #> Model FE bez uzupełnienia...
  model0 <- feols(
    as.formula(paste("dep ~", paste(m0$zpreds, collapse = " + "),
                     "| kod_powiatu + rok")),
    data = m0$d, cluster = ~kod_powiatu
  )
  #> ...i z uzupełnieniem.
  model1 <- feols(
    as.formula(paste("dep ~", paste(m1$zpreds, collapse = " + "),
                     "| kod_powiatu + rok")),
    data = m1$d, cluster = ~kod_powiatu
  )
  #> Tabela porównania:
  porownanie <- data.frame(
    #> nazwy wariantów;
    wariant = c("bez imputacji", "interpolacja lekarzy"),
    #> liczba obserwacji (z uzupełnieniem więcej, bo 2012 nie odpada);
    obserwacje = c(nrow(m0$d), nrow(m1$d)),
    #> pierwszy rok;
    rok_min = c(min(m0$d$rok), min(m1$d$rok)),
    #> ostatni rok;
    rok_max = c(max(m0$d$rok), max(m1$d$rok)),
    #> ile wartości uzupełniono;
    lekarze_imputowane = c(0L,
                           sum(panel_imp$lekarze_10tys_imputed, na.rm = TRUE)),
    #> współczynnik przy lekarzach w obu wariantach;
    beta_lekarze = c(coef(model0)[["lekarze_10tys_z"]],
                     coef(model1)[["lekarze_10tys_z"]]),
    #> jego p-wartość w obu wariantach.
    p_lekarze = c(pvalue(model0)[["lekarze_10tys_z"]],
                  pvalue(model1)[["lekarze_10tys_z"]])
  )
  #> Zapisz do outputs.
  zapisz(porownanie, "analiza_wrazliwosci_lekarze.csv")
  #> Zwróć bez wypisywania.
  invisible(porownanie)
}

# zapis współczynników OLS i FE
#> FUNKCJA: zapisuje współczynniki OLS i FE do jednej tabeli.
zapisz_wspolczynniki <- function(pooled, fe) {
  #> Pomocnicza funkcja: model -> tabela (model, zmienna, beta, SE, p, R2).
  wsp_tab <- function(model, nazwa, r2) data.frame(
    model = nazwa, zmienna = sub("_z$", "", names(coef(model))),
    beta = unname(coef(model)), se = unname(se(model)),
    p = unname(pvalue(model)), r2 = r2)
  #> Sklej tabele obu modeli i zapisz.
  #> Dla OLS zapisujemy zwykłe R2 ("r2"), dla FE R2 within ("wr2"), czyli
  #> jaką część zmienności w czasie wewnątrz powiatów wyjaśnia model.
  zapisz(rbind(wsp_tab(pooled, "pooled OLS", r2(pooled, "r2")),
               wsp_tab(fe, "FE (powiat + rok)", r2(fe, "wr2"))),
         "wspolczynniki_regresji.csv")
}

# ETAP: ekonometria
#> ETAP 2 (z main): ekonometria na peryferiach.
etap_ekonometria <- function(dane) {
  #> Pooled OLS.
  pooled <- regresja_laczna(dane$d, dane$zpreds)
  #> FE i test Hausmana.
  pan <- modele_panelowe(dane$d, dane$zpreds)
  #> Wykres trendu depopulacji (część 6).
  wykres_trendu(dane$panel)
  #> Zapis współczynników.
  zapisz_wspolczynniki(pooled, pan$fe)
  #> Zwróć modele i test.
  list(pooled = pooled, fe = pan$fe, hausman = pan$haus)
}

# ETAP: ekonometria przestrzenna
#> ETAP (z main): ekonometria przestrzenna na wszystkich 380 powiatach
#> (model przestrzenny potrzebuje ciągłej mapy sąsiadów, a peryferie
#> to rozproszone wyspy).
etap_ekonometria_przestrzenna <- function(dane) {
  #> Wywołaj ekonometrię przestrzenną na wszystkich powiatach.
  ekonometria_przestrzenna(dane$panel_all, dane$granice)
}

#> ######## CZĘŚĆ 3. UCZENIE MASZYNOWE (ML) ########
#> Pytania tej części: który model najlepiej PRZEWIDUJE odpływ ludności,
#> które cechy są ważne, czy zależności są nieliniowe (progi) i czy
#> różnią się w przestrzeni. Wszystkie oceny: walidacja krocząca 2019-2024.
#> DWA RODZAJE MODELI w tej części:
#>   model PROGNOSTYCZNY: zna historię zmian ludności powiatu (dep_lag1,
#>     dep_lag2), więc dobrze przewiduje, ale opiera się głównie na "bezwładności";
#>   model DETERMINANTÓW: bez historii, więc pokazuje, co dają same cechy
#>     powiatu (bezrobocie, starzenie...). Służy do wniosków o czynnikach.
# 3. UCZENIE MASZYNOWE -------------------------------------------------------

# GW-XGBoost: dane
#> FUNKCJA: dane do GW-XGBoost (XGBoost ważony geograficznie: osobny model
#> dla każdego powiatu, w którym bliscy sąsiedzi mają większą wagę).
przygotuj_gw <- function(panel, coords) {
  #> Weź panel, posortuj, grupuj po powiecie...
  d <- panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    #> ...predyktory z poprzedniego roku (lag 1);
    mutate(across(all_of(names(PREDYKTORY)), ~ dplyr::lag(.x, 1))) %>%
    ungroup() %>%
    #> zostaw kod, cechy GW i dep;
    select(all_of(c("kod_powiatu", CECHY_GW, "dep"))) %>%
    #> usuń wiersze z brakami;
    drop_na() %>%
    #> kod jako tekst (do łączenia);
    mutate(kod = as.character(kod_powiatu)) %>%
    #> doklej współrzędne (inner_join: tylko powiaty, które mają współrzędne).
    inner_join(coords, by = "kod")

  #> Jeden wiersz na powiat: kod i współrzędne.
  cent <- distinct(d, kod, x, y)
  #> Macierz odległości między wszystkimi parami powiatów (dist liczy Pitagorasa).
  D    <- as.matrix(dist(cent[, c("x", "y")]))
  #> Numer powiatu (pozycja w "cent") dla każdego wiersza danych.
  d$pidx <- match(d$kod, cent$kod)
  #> Zwróć dane, centroidy i macierz odległości.
  list(d = d, cent = cent, D = D)
}

# GW-XGBoost: wagi jądra bisquare
#> FUNKCJA: wagi "jądra" bisquare dla jednego powiatu.
#> odl = odległości od tego powiatu do wszystkich; k = liczba sąsiadów (pasmo).
wagi_jadra <- function(odl, k) {
  #> k = Inf oznacza model globalny: wszyscy mają wagę 1.
  if (is.infinite(k)) return(rep(1, length(odl)))  # model globalny
  #> h = odległość do k-tego najbliższego powiatu (promień pasma);
  #> k + 1, bo najbliższy jest sam powiat (odległość 0).
  h <- sort(odl)[min(k + 1, length(odl))]
  #> Waga = (1 - (odl/h)^2)^2 dla bliższych niż h, 0 dla dalszych.
  #> Sam powiat ma wagę 1, a waga spada płynnie do 0 na granicy pasma.
  ifelse(odl < h, (1 - (odl / h)^2)^2, 0)
}

# GW-XGBoost: model lokalny
#> FUNKCJA: lokalny model XGBoost dla powiatu i.
#> wylacz_focal = TRUE: bez obserwacji samego powiatu (do sprawdzianu).
dopasuj_lokalnie <- function(G, i, k, wylacz_focal = FALSE) {
  #> Wagi wszystkich powiatów względem powiatu i.
  w_pow <- wagi_jadra(G$D[i, ], k)
  #> Przy sprawdzianie waga samego powiatu = 0 (model go "nie widzi").
  if (wylacz_focal) w_pow[i] <- 0
  #> Przepisz wagę powiatu na każdy jego wiersz (każdy rok).
  w   <- w_pow[G$d$pidx]
  #> Uczymy tylko na wierszach z dodatnią wagą.
  keep <- w > 0
  #> xgb.DMatrix: format danych XGBoost; weight = wagi obserwacji.
  dtr <- xgb.DMatrix(as.matrix(G$d[keep, CECHY_GW]),
                     label = G$d$dep[keep], weight = w[keep])
  #> Naucz XGBoost z domyślnymi ustawieniami (XGB_PARAMS, 200 drzew).
  xgb.train(params = XGB_PARAMS, data = dtr, nrounds = XGB_NROUNDS, verbose = 0)
}

# GW-XGBoost: CV leave-location-out
#> FUNKCJA: sprawdzian przestrzenny "leave-location-out" dla pasma k.
#> Dla 40 losowych powiatów: naucz model BEZ tego powiatu i sprawdź,
#> jak dobrze go przewiduje.
cv_przestrzenne <- function(G, k, n_focal = 40, seed = 1) {
  #> Ziarno: dla każdego k losujemy te same 40 powiatów (uczciwe porównanie).
  set.seed(seed)  # te same powiaty dla każdego k
  #> Wylosuj powiaty testowe.
  idx <- sample(nrow(G$cent), min(n_focal, nrow(G$cent)))
  #> Dla każdego z nich:
  bl <- lapply(idx, function(i) {
    #> model lokalny bez tego powiatu;
    m    <- dopasuj_lokalnie(G, i, k, wylacz_focal = TRUE)
    #> jego wiersze to dane testowe;
    test <- G$d$pidx == i
    #> prawda (y) i prognoza (p).
    data.frame(y = G$d$dep[test],
               p = as.numeric(predict(m, as.matrix(G$d[test, CECHY_GW]))))
  })
  #> Sklej wyniki wszystkich 40 powiatów.
  bl <- bind_rows(bl)
  #> Zwróć RMSE (średni błąd) dla tego pasma.
  sqrt(mean((bl$y - bl$p)^2))
}

# GW-XGBoost: wybór pasma k
#> FUNKCJA: wybór szerokości pasma k (ilu sąsiadów bierze model lokalny).
#> Siatka: 30, 60, 100, 150 sąsiadów albo Inf (model globalny).
wybierz_pasmo <- function(G, siatka = c(30, 60, 100, 150, Inf)) {
  #> Dla każdego k policz RMSE sprawdzianu.
  wyn <- data.frame(k = siatka,
                    rmse_cv = vapply(siatka, function(k) cv_przestrzenne(G, k),
                                     numeric(1)))
  #> Zapisz wyniki (najlepsze k = najmniejszy RMSE).
  zapisz(wyn, "gwxgb_cv_pasmo.csv")
  #> Zwróć tabelę.
  wyn
}

# dane XGBoost: model prognostyczny
#> FUNKCJA: dane dla MODELU PROGNOSTYCZNEGO (z historią zmian ludności).
przygotuj_dane_xgb_panel <- function(panel, coords = NULL) {
  #> Upewnij się, że panel ma składniki bilansu.
  panel <- wzbogac_panel_ml(panel)

  #> Posortuj, grupuj po powiecie i dodaj:
  d <- panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(
      #> dep_lag1: zmiana ludności sprzed roku;
      dep_lag1 = dplyr::lag(dep, 1),
      #> dep_lag2: sprzed dwóch lat;
      dep_lag2 = dplyr::lag(dep, 2),
      #> każdy predyktor w dwóch wersjach: _lag1 i _lag2 (sprzed roku i dwóch lat).
      #> Zapis list(lag1 = ..., lag2 = ...) tworzy kolumny z tymi końcówkami.
      across(all_of(names(PREDYKTORY_PANEL)),
             list(lag1 = ~dplyr::lag(.x, 1), lag2 = ~dplyr::lag(.x, 2)))
    ) %>%
    #> Zdejmij grupowanie.
    ungroup()

  #> Jeśli podano współrzędne...
  if (!is.null(coords)) {
    #> ...doklej x i y (położenie powiatu w km) jako cechy;
    d <- d %>% left_join(coords %>% select(kod, x, y),
                          by = c("kod_powiatu" = "kod"))
  #> w przeciwnym razie...
  } else {
    #> ...wpisz 0 (cecha bez znaczenia).
    d$x <- 0
    #> y = 0 (bez współrzędnych położenie nie gra roli).
    d$y <- 0
  }

  #> Lista cech modelu:
  cechy <- c(
    #> rok, współrzędne, odległość od stolicy, historia zmian ludności,
    "rok", "x", "y", cechy_statyczne(d), "dep_lag1", "dep_lag2",
    #> i 18 kolumn: 9 predyktorów x 2 opóźnienia.
    #> outer(..., paste0) tworzy wszystkie kombinacje nazwa + końcówka.
    as.vector(outer(names(PREDYKTORY_PANEL), c("_lag1", "_lag2"), paste0))
  )
  #> Zostaw potrzebne kolumny...
  d <- d %>%
    select(kod_powiatu, rok, dep, klasa,
           all_of(names(PREDYKTORY_PANEL)), all_of(cechy)) %>%
    #> ...i tylko wiersze bez braków w dep i w żadnej cesze (if_all).
    #> Przez dep_lag2 pierwsze dwa lata każdego powiatu odpadają.
    filter(if_all(all_of(c("dep", cechy)), ~ !is.na(.x)))
  #> Zwróć dane i listę cech.
  list(d = d, cechy = cechy)
}

# dane XGBoost: model determinantów
#> FUNKCJA: dane dla MODELU DETERMINANTÓW (bez historii zmian ludności).
#> Tak samo jak wyżej, ale BEZ dep_lag1 i dep_lag2.
przygotuj_dane_xgb_determinanty <- function(panel, coords = NULL) {
  #> Składniki bilansu.
  panel <- wzbogac_panel_ml(panel)
  #> Posortuj, grupuj i...
  d <- panel %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    #> ...utwórz _lag1 i _lag2 dla 9 predyktorów.
    mutate(across(all_of(names(PREDYKTORY_PANEL)),
                  list(lag1 = ~ dplyr::lag(.x, 1),
                       lag2 = ~ dplyr::lag(.x, 2)))) %>%
    ungroup()

  #> Współrzędne jak wyżej...
  if (!is.null(coords)) {
    #> Doklej współrzędne x, y po kodzie powiatu.
    d <- d %>% left_join(coords %>% select(kod, x, y),
                          by = c("kod_powiatu" = "kod"))
  #> ...albo zera.
  } else {
    #> Bez współrzędnych: x = 0...
    d$x <- 0
    #> ...i y = 0.
    d$y <- 0
  }

  #> Cechy: rok, współrzędne, odległość i 18 opóźnionych predyktorów.
  cechy <- c(
    "rok", "x", "y", cechy_statyczne(d),
    as.vector(outer(names(PREDYKTORY_PANEL), c("_lag1", "_lag2"), paste0))
  )
  #> Wybierz kolumny i usuń wiersze z brakami.
  d <- d %>%
    select(kod_powiatu, rok, dep, klasa, all_of(cechy)) %>%
    filter(if_all(all_of(c("dep", cechy)), ~ !is.na(.x)))
  #> Zwróć dane i listę cech.
  list(d = d, cechy = cechy)
}

# AUC
#> FUNKCJA: AUC (pole pod krzywą ROC). Mówi, jak dobrze model ODRÓŻNIA dwie
#> grupy: 1 = idealnie, 0,5 = jak rzut monetą. y = prawda 0/1, score = wynik.
auc_rank <- function(y, score) {
  #> Prawda jako liczby całkowite.
  y <- as.integer(y)
  #> Tylko obserwacje bez braków.
  ok <- is.finite(score) & !is.na(y)
  #> Zostaw tylko dostępne prawdziwe wartości...
  y <- y[ok]
  #> ...i odpowiadające im wyniki.
  score <- score[ok]
  #> Liczba "jedynek" (np. powiatów ze spadkiem)...
  n1 <- sum(y == 1L)
  #> ...i "zer".
  n0 <- sum(y == 0L)
  #> Jeśli którejś grupy brak, AUC nie istnieje: zwróć NA.
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  #> Rangi wyników (1 = najmniejszy); remisy dostają średnią rangę.
  r <- rank(score, ties.method = "average")
  #> Wzór Manna-Whitneya: odsetek par (jedynka, zero), w których jedynka
  #> ma wyższy wynik niż zero. To jest właśnie AUC.
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# metryki klasyfikacji spadku ludności
#> FUNKCJA: model przewiduje liczbę, ale można też zapytać prościej:
#> czy powiat straci ludność (tak/nie)? Ta funkcja liczy miary trafności
#> tej odpowiedzi. y = prawda, p = prognoza, prog = 0 (spadek = poniżej 0).
metryki_klasyfikacji_depopulacji <- function(y, p, prog = 0) {
  #> Prawda: 1 = spadek ludności.
  y_bin <- as.integer(y < 0)
  #> Prognoza: 1 = model przewidział spadek.
  pred_bin <- as.integer(p < prog)
  #> TP: spadek był i model go przewidział;
  tp <- sum(y_bin == 1 & pred_bin == 1)
  #> TN: spadku nie było i model go nie przewidział;
  tn <- sum(y_bin == 0 & pred_bin == 0)
  #> FP: model przewidział spadek, którego nie było (fałszywy alarm);
  fp <- sum(y_bin == 0 & pred_bin == 1)
  #> FN: spadek był, a model go przeoczył.
  fn <- sum(y_bin == 1 & pred_bin == 0)
  #> Precyzja: jaki odsetek alarmów był trafny;
  precision <- if ((tp + fp) > 0) tp / (tp + fp) else NA_real_
  #> czułość (recall): jaki odsetek spadków model wykrył;
  recall <- if ((tp + fn) > 0) tp / (tp + fn) else NA_real_
  #> swoistość: jaki odsetek powiatów bez spadku model poprawnie uznał za bezpieczne;
  specificity <- if ((tn + fp) > 0) tn / (tn + fp) else NA_real_
  #> F1: średnia harmoniczna precyzji i czułości (jedna liczba dla obu).
  f1 <- if (is.finite(precision) && is.finite(recall) &&
            precision + recall > 0) {
    #> F1 = 2 * precyzja * czułość / (precyzja + czułość).
    2 * precision * recall / (precision + recall)
  #> W przeciwnym razie (gdy nie da się policzyć)...
  } else {
    #> ...NA.
    NA_real_
  }
  #> Tabela wyników:
  data.frame(
    #> AUC (z minusem przy p, bo NIŻSZA prognoza = większa szansa spadku);
    auc = auc_rank(y_bin, -p),
    #> trafność: odsetek poprawnych odpowiedzi;
    accuracy = mean(y_bin == pred_bin),
    #> zbalansowana trafność: średnia czułości i swoistości. Ważniejsza od zwykłej,
    #> bo ok. 95% obserwacji to spadki: model mówiący zawsze "spadek" miałby
    #> 95% trafności, ale nic by nie wiedział;
    balanced_accuracy = mean(c(recall, specificity), na.rm = TRUE),
    #> pozostałe miary z wyliczeń powyżej;
    sensitivity = recall,
    specificity = specificity,
    precision = precision,
    f1 = f1,
    #> odsetek spadków w danych.
    prevalence = mean(y_bin),
    stringsAsFactors = FALSE
  )
}

# uczenie XGBoost
#> FUNKCJA: naucz XGBoost na danych z podanymi cechami i ustawieniami (cfg).
xgb_dopasuj <- function(dane, cechy, cfg) {
  #> Dane zamienione na macierz; label = to, co przewidujemy (dep).
  xgb.train(params = cfg$params, data = xgb.DMatrix(as.matrix(dane[, cechy]), label = dane$dep),
            nrounds = cfg$nrounds, verbose = 0)
}

# prognoza XGBoost
#> FUNKCJA: prognoza nauczonym modelem XGBoost; as.numeric zamienia wynik na
#> zwykły wektor liczb. drop = FALSE: nawet przy jednej cesze zostaje macierz.
xgb_przewidz <- function(model, dane, cechy) {
  #> Prognoza modelu, zamieniona na zwykły wektor liczb.
  as.numeric(predict(model, as.matrix(dane[, cechy, drop = FALSE])))
}

# XGBoost: uczenie + prognoza
#> FUNKCJA: naucz i od razu przewiduj (najczęściej używany skrót).
#> Domyślnie ustawienia modelu prognostycznego.
predykcja_xgb <- function(train, test, cechy, cfg = cfg_prognoza()) {
  #> Najpierw naucz (xgb_dopasuj), potem przewiduj (xgb_przewidz).
  xgb_przewidz(xgb_dopasuj(train, cechy, cfg), test, cechy)
}

# random search XGBoost
#> FUNKCJA: RANDOM SEARCH, czyli losowe przeszukiwanie ustawień XGBoost.
#> Losujemy 200 kombinacji ustawień i sprawdzamy każdą na latach 2017-2018.
xgb_random_search <- function(d, cechy, lata = LATA_STROJENIA, n = XGB_RS_N, seed = 2026,
                              plik = NULL) {
  #> Ziarno: te same losowania przy każdym uruchomieniu.
  set.seed(seed)
  #> Losowanie "log-jednostajne" między a i b: równie często małe i duże rzędy
  #> wielkości (np. eta między 0,005 a 0,1).
  lu <- function(a, b) exp(runif(n, log(a), log(b)))
  #> Tabela 200 losowych kombinacji:
  siatka <- data.frame(
    #> głębokość drzewa 1-6 pytań;
    max_depth = sample(1:6, n, replace = TRUE),
    #> tempo uczenia eta;
    eta = signif(lu(0.005, 0.1), 3),
    #> minimalna waga liścia (większa = prostsze drzewa);
    min_child_weight = signif(lu(1, 50), 3),
    #> odsetek wierszy na drzewo (50-100%);
    subsample = round(runif(n, 0.5, 1), 2),
    #> odsetek cech na drzewo (10-100%);
    colsample_bytree = round(runif(n, 0.1, 1), 2),
    #> kara L2 za duże wartości w liściach (lambda);
    lambda = signif(lu(0.01, 50), 3),
    #> kara L1 (alpha): w połowie prób 0, w połowie losowa;
    alpha = ifelse(runif(n) < 0.5, 0, signif(lu(0.01, 10), 3)),
    #> gamma: minimalna poprawa wymagana do dalszego podziału (w połowie prób 0).
    gamma = ifelse(runif(n) < 0.5, 0, round(runif(n, 0, 2), 2))
  )
  #> Nazwy ustawień.
  hp <- names(siatka)
  #> Przygotuj dane dla każdego roku walidacji (2017 i 2018):
  dm <- lapply(lata, function(r) {
    #> uczące = lata wcześniejsze, testowe = ten rok;
    tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
    #> w formacie XGBoost.
    list(tr = xgb.DMatrix(as.matrix(tr[, cechy]), label = tr$dep),
         te = xgb.DMatrix(as.matrix(te[, cechy]), label = te$dep))
  })
  #> Dla każdej z 200 kombinacji:
  wyn <- t(vapply(seq_len(n), function(i) {
    #> co 20 kombinacji wypisz postęp i godzinę;
    if (i %% 20 == 0) message("random search XGBoost: ", i, "/", n, "  ", format(Sys.time(), "%H:%M:%S"))
    #> ustawienia = domyślne podmienione wylosowanymi;
    params <- modifyList(XGB_PARAMS, as.list(siatka[i, hp]))
    #> dla każdego roku walidacji:
    krzywe <- vapply(dm, function(z) {
      #> naucz do 2000 drzew, śledząc błąd na roku walidacji (evals)
      #> i zatrzymując się, gdy przez 150 drzew nie spada (early stopping);
      m <- xgb.train(params = params, data = z$tr, nrounds = XGB_RS_MAX_ROUNDS,
                     evals = list(valid = z$te), early_stopping_rounds = XGB_RS_EARLY_STOP,
                     verbose = 0)
      #> odczytaj historię błędu (evaluation_log; dwa warianty dla różnych wersji
      #> pakietu);
      lg <- attributes(m)$evaluation_log; if (is.null(lg)) lg <- m$evaluation_log
      #> błąd walidacji po każdej liczbie drzew;
      r <- as.numeric(lg$valid_rmse)
      #> dopełnij brakiem (NA) do 2000 pozycji (po wczesnym zatrzymaniu).
      c(r, rep(NA_real_, XGB_RS_MAX_ROUNDS - length(r)))
    }, numeric(XGB_RS_MAX_ROUNDS))
    #> Średni błąd z obu lat po każdej liczbie drzew.
    sr <- rowMeans(krzywe)
    #> Najlepsza liczba drzew i odpowiadający jej błąd.
    c(nrounds = which.min(sr), rmse_walidacja = min(sr, na.rm = TRUE))
  }, numeric(2)))
  #> Dopisz wyniki do tabeli kombinacji.
  siatka <- cbind(siatka, wyn)
  #> Posortuj od najlepszej (najmniejszy błąd).
  siatka <- siatka[order(siatka$rmse_walidacja), ]
  #> Zapisz tabelę, jeśli podano nazwę pliku.
  if (!is.null(plik)) zapisz(siatka, plik)
  #> Najlepsza kombinacja.
  best <- siatka[1, ]
  #> Zwróć jej ustawienia, liczbę drzew i całą tabelę.
  list(params = modifyList(XGB_PARAMS, as.list(best[hp])), nrounds = as.integer(best$nrounds),
       siatka = siatka)
}

# strojenie XGBoost (2017-2018)
#> FUNKCJA: prostsze strojenie modelu prognostycznego: 4 gotowe warianty
#> ustawień zamiast 200 losowych.
strojenie_xgb_panel <- function(panel, coords = NULL) {
  #> Dane prognostyczne...
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> ...osobno dane...
  d <- P$d
  #> ...i lista cech.
  cechy <- P$cechy
  #> Uczenie na latach do 2016...
  train <- d %>% filter(rok <= 2016)
  #> ...sprawdzian na 2017-2018 (przed latami testowymi).
  valid <- d %>% filter(rok %in% 2017:2018)
  #> Jeśli czegoś brakuje, zatrzymaj z błędem.
  if (nrow(train) == 0 || nrow(valid) == 0) {
    #> Zatrzymaj z błędem.
    stop("Brak danych do strojenia XGBoost.")
  }
  #> Cztery warianty ustawień:
  kandydaci <- list(
    #> bazowy: drzewa z 2 pytaniami, 250 drzew;
    bazowy = list(max_depth = 2, eta = 0.03,
                  min_child_weight = 1, subsample = 0.85,
                  colsample_bytree = 0.85, nrounds = 250),
    #> płytszy: drzewa z 1 pytaniem (model addytywny), 300 drzew;
    plytszy = list(max_depth = 1, eta = 0.03,
                   min_child_weight = 1, subsample = 0.9,
                   colsample_bytree = 0.9, nrounds = 300),
    #> regularized: wolniej i z większą minimalną wagą liścia (mniej przeuczenia);
    regularized = list(max_depth = 2, eta = 0.02,
                       min_child_weight = 5, subsample = 0.9,
                       colsample_bytree = 0.9, nrounds = 350),
    #> wolniejszy: głębsze drzewa (3 pytania), wolne uczenie.
    wolniejszy = list(max_depth = 3, eta = 0.02,
                      min_child_weight = 5, subsample = 0.8,
                      colsample_bytree = 0.8, nrounds = 350)
  )
  #> Dla każdego wariantu:
  wyniki <- lapply(names(kandydaci), function(nazwa) {
    #> jego ustawienia;
    cfg <- kandydaci[[nazwa]]
    #> naucz model na latach do 2016 (nrounds osobno, reszta jako params);
    model <- xgb_dopasuj(train, cechy, list(
      params = modifyList(XGB_PARAMS, cfg[setdiff(names(cfg), "nrounds")]), nrounds = cfg$nrounds))
    #> przewiduj lata 2017-2018;
    pred <- as.numeric(predict(model, as.matrix(valid[, cechy])))
    #> tabela: nazwa, RMSE, MAE i ustawienia.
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
  #> Sklej i posortuj od najlepszego.
  }) %>% bind_rows() %>% arrange(rmse_walidacja)
  #> Wybrany = wariant z najmniejszym RMSE.
  wybrany <- kandydaci[[wyniki$wariant[1]]]
  #> Zwróć tabelę wyników i ustawienia wybranego wariantu.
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
#> FUNKCJA: czy XGBoost się PRZEUCZA? Porównuje błąd na danych uczących
#> (które model widział) z błędem na danych testowych (których nie widział).
#> Duża różnica = model "wykuł na pamięć" dane, zamiast się ich nauczyć.
walidacja_antyprzeuczeniowa_xgb <- function(panel, coords = NULL,
                                             lata_testowe = 2019:2024) {
  #> Dane prognostyczne...
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Same dane...
  d <- P$d
  #> ...i lista cech.
  cechy <- P$cechy
  #> Walidacja krocząca; dla każdego roku testowego:
  foldy <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    #> prognoza dla danych uczących (te same dane, na których się uczył);
    pred_train <- predykcja_xgb(train, train, cechy)
    #> prognoza dla roku testowego;
    pred_test <- predykcja_xgb(train, test, cechy)
    #> miary "czy będzie spadek" dla roku testowego;
    klasy <- metryki_klasyfikacji_depopulacji(test$dep, pred_test)
    #> jeden wiersz wyników:
    data.frame(
      #> rok testowy, liczba obserwacji uczących i testowych;
      rok_test = rok_test,
      n_train = nrow(train),
      n_test = nrow(test),
      #> RMSE na danych uczących i testowych;
      rmse_train = rmse(train$dep, pred_train),
      rmse_test = rmse(test$dep, pred_test),
      #> MAE na danych uczących i testowych;
      mae_train = mae(train$dep, pred_train),
      mae_test = mae(test$dep, pred_test),
      #> bias: średnio za wysoko (+) czy za nisko (-) przewiduje;
      bias_test = mean(pred_test - test$dep),
      #> luka = błąd testowy minus uczący (miara przeuczenia);
      luka_rmse = rmse(test$dep, pred_test) -
        rmse(train$dep, pred_train),
      #> plus miary klasyfikacji spadku.
      klasy,
      stringsAsFactors = FALSE
    )
  })
  #> Jeśli nie ma żadnego roku, zatrzymaj z błędem.
  if (nrow(foldy) == 0) {
    #> Zatrzymaj z błędem.
    stop("Brak foldów do walidacji antyprzeuczeniowej XGBoost.")
  }
  #> Podsumowanie: średnie wszystkich miar z 6 lat testowych.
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
  #> Zwróć wyniki roczne i podsumowanie.
  list(foldy = foldy, podsumowanie = podsumowanie)
}

# porównanie bazowe: XGBoost, FE, naiwna
#> FUNKCJA: pierwsze, podstawowe porównanie: XGBoost vs FE vs "jak w zeszłym
#> roku" vs XGBoost z korektą lokalną.
ocena_modeli_panelowych <- function(panel, coords = NULL,
                                    lata_testowe = 2019:2024) {
  #> Dane prognostyczne.
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Same dane...
  d <- P$d
  #> ...i lista cech.
  cechy <- P$cechy
  #> Bez współrzędnych: x i y = 0.
  if (is.null(coords)) {
    #> x = 0...
    d$x <- 0
    #> ...i y = 0.
    d$y <- 0
  }

  #> Walidacja krocząca; dla każdego roku testowego:
  surowe <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    #> prognoza naiwna: tegoroczna zmiana = zeszłoroczna (dep_lag1);
    p_naive <- test$dep_lag1
    #> prognoza FE;
    p_fe <- predykcja_fe(train, test, cechy)
    #> prognoza XGBoost.
    p_xgb <- predykcja_xgb(train, test, cechy)

    #> Hybryda "XGBoost + korekta lokalna": start od prognozy XGBoost...
    p_hyb <- p_xgb
    #> ...i jeśli są współrzędne:
    if (!is.null(coords)) {
      #> ostatni rok uczący;
      ostatni_tr <- max(train$rok)
      #> jego dane;
      tr_ost <- train %>% filter(rok == ostatni_tr)
      #> reszty (błędy) XGBoost w tym roku dla każdego powiatu, z modelu uczonego
      #> na latach wcześniejszych (żeby błąd był "uczciwy");
      reszty_pow <- tr_ost %>%
        mutate(reszta = dep - predykcja_xgb(train %>% filter(rok < ostatni_tr),
                                             tr_ost, cechy)) %>%
        select(kod_powiatu, x, y, reszta)
      #> dla każdego powiatu testowego:
      for (i in seq_len(nrow(test))) {
        #> inne powiaty (bez niego samego);
        inne <- reszty_pow$kod_powiatu != test$kod_powiatu[i]
        #> kwadraty odległości do nich;
        d2 <- (reszty_pow$x[inne] - test$x[i])^2 +
          (reszty_pow$y[inne] - test$y[i])^2
        #> 8 najbliższych;
        naj <- order(d2)[seq_len(min(8L, length(d2)))]
        #> prognoza = XGBoost + średni błąd 8 najbliższych sąsiadów (jeśli sąsiedzi
        #> byli niedoszacowani, poprawiamy w górę). (Wynik: ta korekta pogarsza model.)
        p_hyb[i] <- p_xgb[i] + mean(reszty_pow$reszta[inne][naj])
      }
    }

    #> Które powiaty testowe są peryferyjne.
    peryferyjne <- !is.na(test$klasa) & test$klasa == "peryferyjne"
    #> Lista czterech prognoz pod czytelnymi nazwami.
    predykcje <- list(
      `XGBoost globalny` = p_xgb,
      `FE panelowy` = p_fe,
      `poprzedni rok` = p_naive,
      `XGBoost + korekta lokalna` = p_hyb
    )
    #> Dla każdej prognozy policz RMSE (wszystkie i tylko peryferie).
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
  #> Podsumowanie: średnie RMSE każdego modelu z 6 lat i jego zmienność (sd).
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
  #> attr: doczep do tabeli wyniki roczne (jako "metkę" obiektu).
  attr(tabela, "wyniki_roczne") <- surowe
  #> Zwróć tabelę.
  tabela
}

# modele determinantów
#> Słownik nazw trzech modeli determinantów (krótki kod -> pełna nazwa):
#> xgb = XGBoost, enet = elastic net, enet_progi = elastic net z progami z XGBoost.
MODELE_DET <- c(xgb = "XGBoost determinantów (bez dep_lag)",
                enet = "Elastic net determinantów (bez dep_lag)",
                enet_progi = "Hybryda: elastic net + progi z ALE (XGBoost)")

# progi z krzywych ALE
#> FUNKCJA: szuka PROGÓW (miejsc, gdzie zależność się "łamie") na krzywych ALE.
progi_ale <- function(train, cechy) {
  #> Naucz XGBoost addytywny (drzewa z 1 pytaniem: każda cecha działa osobno).
  m <- xgb_dopasuj(train, cechy, cfg_det_add())
  #> Dane uczące jako tabela.
  X <- as.data.frame(train[, cechy])
  #> Cechy do zbadania: 9 predyktorów i odległość od stolicy.
  zmienne <- c(names(PREDYKTORY_PANEL), cechy_statyczne(train))
  #> Dla każdej: policz krzywą ALE (jak prognoza zmienia się z wartością cechy)
  #> i dopasuj do niej linię łamaną (funkcje opisane niżej w tej części).
  bind_rows(lapply(zmienne, function(v) ocena_nieliniowosci(ale_cecha(m, X, v)))) %>%
    #> Zostaw tylko cechy wyraźnie nieliniowe (prosta tłumaczy < 90% krzywej)
    #> z istotnym efektem (zakres efektu > 0,5 promila).
    filter(r2_liniowe < 0.9, zakres_efektu > 0.5)
}

# cechy łamane max(x - próg, 0)
#> FUNKCJA: dodaje cechy "łamane": max(x - próg, 0). Taka cecha jest równa 0
#> poniżej progu i rośnie powyżej. Razem z samym x pozwala modelowi
#> liniowemu mieć INNE nachylenie przed progiem i po nim.
dodaj_progi <- function(D, progi) {
  #> Dla każdego znalezionego progu:
  for (i in seq_len(nrow(progi))) {
    #> nazwa cechy;
    v <- progi$cecha[i]
    #> kolumna w danych (sama nazwa albo z końcówką _lag1);
    k <- if (v %in% names(D)) v else paste0(v, "_lag1")
    #> nowa kolumna prog_<cecha> = max(x - próg, 0).
    D[[paste0("prog_", v)]] <- pmax(D[[k]] - progi$prog[i], 0)
  }
  #> Zwróć dane z nowymi kolumnami.
  D
}

# model determinantów: XGBoost / EN / hybryda
#> FUNKCJA: uczy jeden z trzech modeli determinantów i zwraca FUNKCJĘ
#> przewidującą (podajesz jej nowe dane, dostajesz prognozy).
dopasuj_det <- function(train, cechy, typ = c("xgb", "enet", "enet_progi")) {
  #> match.arg: sprawdź, że typ to jedna z trzech dozwolonych wartości.
  typ <- match.arg(typ)
  #> Elastic net:
  if (typ == "enet") {
    #> naucz (funkcja z części 4)...
    fit <- enet_dopasuj(train, cechy)
    #> ...zwróć funkcję przewidującą.
    return(function(X) enet_przewidz(fit, X))
  }
  #> Hybryda (elastic net + progi):
  if (typ == "enet_progi") {
    #> znajdź progi na danych uczących;
    pr <- progi_ale(train, cechy)
    #> naucz elastic net na cechach + cechach łamanych;
    fit <- enet_dopasuj(dodaj_progi(train, pr), c(cechy, paste0("prog_", pr$cecha)))
    #> funkcja przewidująca: najpierw doda cechy łamane do nowych danych;
    f <- function(X) enet_przewidz(fit, dodaj_progi(X, pr))
    #> doczep do niej znalezione progi...
    attr(f, "progi") <- pr
    #> ...i nauczony model (przydają się później);
    attr(f, "fit") <- fit
    #> zwróć funkcję.
    return(f)
  }
  #> W pozostałym przypadku (xgb): naucz XGBoost determinantów...
  m <- xgb_dopasuj(train, cechy, cfg_det())
  #> ...i zwróć funkcję przewidującą.
  function(X) xgb_przewidz(m, X, cechy)
}

# konfiguracja XGBoost: interakcje
#> FUNKCJA: ustawienia XGBoost do szukania INTERAKCJI. Interakcja wymaga drzew
#> z co najmniej 2 pytaniami (efekt jednej cechy zależy od drugiej).
xgb_cfg_interakcje <- function() {
  #> Jeśli dostrojone drzewa mają już co najmniej 2 pytania, użyj ich...
  if (cfg_det()$params$max_depth >= 2) return(cfg_det())
  #> ...w przeciwnym razie użyj drzew z 3 pytaniami, wolnego uczenia, 350 drzew.
  list(params = modifyList(cfg_det()$params, list(max_depth = 3, eta = 0.02,
         min_child_weight = 5, subsample = 0.8, colsample_bytree = 0.8)), nrounds = 350)
}

# ranking interakcji (SHAP)
#> FUNKCJA: ranking par cech według siły interakcji (z wartości SHAP).
#> SHAP rozkłada każdą prognozę na wkład poszczególnych cech; wersja
#> "interakcyjna" pokazuje też wkład wspólny każdej pary cech.
ranking_interakcji <- function(train, cechy) {
  #> Ustawienia;
  cfg <- xgb_cfg_interakcje()
  #> naucz XGBoost;
  m <- xgb_dopasuj(train, cechy, cfg)
  #> wartości SHAP interakcji: tablica 3D (obserwacja x cecha x cecha);
  I <- predict(m, xgb.DMatrix(as.matrix(train[, cechy])), predinteraction = TRUE)
  #> zostaw tylko nasze cechy;
  I <- I[, cechy, cechy, drop = FALSE]
  #> g: nazwa cechy bez końcówki _lag1/_lag2 (oba opóźnienia = ta sama cecha);
  #> G: lista unikalnych cech bez roku i współrzędnych.
  g <- sub("_lag[12]$", "", cechy); G <- unique(g[!g %in% c("rok", "x", "y")])
  #> Pusta lista na wyniki.
  wiersze <- list()
  #> Dla każdej pary różnych cech (i < j: każda para raz):
  for (i in seq_along(G)) for (j in seq_along(G)) if (i < j) {
    #> kolumny pierwszej i drugiej cechy (oba opóźnienia);
    a <- which(g == G[i]); b <- which(g == G[j])
    #> suma interakcji dla każdej obserwacji; * 2, bo SHAP dzieli efekt pary
    #> po połowie między (a,b) i (b,a);
    s <- apply(I[, a, b, drop = FALSE], 1, sum) * 2  # phi_ab + phi_ba
    #> siła interakcji = średnia wartość bezwzględna.
    wiersze[[length(wiersze) + 1]] <- data.frame(cecha_a = G[i], cecha_b = G[j], sila = mean(abs(s)))
  }
  #> Siła efektów głównych (każda cecha "sama z siebie"), do porównania.
  glowne <- vapply(G, function(v) { a <- which(g == v); mean(abs(apply(I[, a, a, drop = FALSE], 1, sum))) }, 0)
  #> Tabela par od najsilniejszej.
  r <- bind_rows(wiersze) %>% arrange(desc(sila))
  #> Doczep: jaki odsetek całego efektu to interakcje.
  attr(r, "udzial_interakcji") <- sum(r$sila) / (sum(r$sila) + sum(glowne))
  #> Zwróć ranking.
  r
}

# hybryda + interakcje
#> FUNKCJA: hybryda + K najsilniejszych interakcji jako dodatkowe cechy.
dopasuj_enet_interakcje <- function(train, cechy, K = 3) {
  #> Pomocnicza: nazwa kolumny cechy w danych.
  kol <- function(D, v) if (v %in% names(D)) v else paste0(v, "_lag1")
  #> Progi.
  pr <- progi_ale(train, cechy)
  #> K najsilniejszych par cech.
  pary <- head(ranking_interakcji(train, cechy), K)
  #> Kolumny użyte w tych parach.
  uzyte <- unique(c(vapply(pary$cecha_a, function(v) kol(train, v), ""),
                    vapply(pary$cecha_b, function(v) kol(train, v), "")))
  #> Ich średnie (do wyśrodkowania).
  sr <- vapply(uzyte, function(v) mean(train[[v]]), 0)
  #> Funkcja dodająca nowe cechy:
  prz <- function(D) {
    #> cechy łamane;
    D <- dodaj_progi(D, pr)
    #> dla każdej pary...
    for (k in seq_len(nrow(pary))) {
      #> ...nazwy kolumn...
      a <- kol(D, pary$cecha_a[k]); b <- kol(D, pary$cecha_b[k])
      #> ...cecha interakcji = (a - średnia a) * (b - średnia b). Wyśrodkowanie
      #> sprawia, że interakcja nie dubluje efektów głównych.
      D[[paste0("int_", k)]] <- (D[[a]] - sr[[a]]) * (D[[b]] - sr[[b]])
    }
    #> Zwróć dane z nowymi cechami.
    D
  }
  #> Naucz elastic net na: cechach + progach + interakcjach.
  fit <- enet_dopasuj(prz(train), c(cechy, paste0("prog_", pr$cecha), paste0("int_", seq_len(nrow(pary)))))
  #> Funkcja przewidująca (sama dodaje nowe cechy).
  f <- function(X) enet_przewidz(fit, prz(X))
  #> Doczep listę par.
  attr(f, "pary") <- pary
  #> Zwróć funkcję.
  f
}

# ocena interakcji
#> FUNKCJA: czy dodanie interakcji poprawia model? (K = 1, 3 albo 5 par)
ocena_interakcji <- function(panel, coords = NULL, lata_testowe = 2019:2024, K = c(1, 3, 5)) {
  #> Dane determinantów.
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> Ranking interakcji na wszystkich danych (do opisu w raporcie).
  ranking <- ranking_interakcji(P$d, P$cechy)
  #> Walidacja krocząca; dla każdego roku testowego:
  wal <- walidacja_kroczaca_lista(P$d, lata_testowe, function(train, test, rok_test) {
    #> model bez interakcji (hybryda)...
    modele <- list(enet_progi = dopasuj_det(train, P$cechy, "enet_progi"))
    #> ...i z 1, 3 i 5 interakcjami;
    for (k in K) modele[[paste0("enet_progi_int", k)]] <- dopasuj_enet_interakcje(train, P$cechy, k)
    #> model z największą liczbą par (do zapisu, które pary wybrano);
    pr3 <- modele[[paste0("enet_progi_int", max(K))]]
    #> prognozy wszystkich modeli;
    pred <- lapply(modele, function(m) m(test))
    #> zwróć trzy tabele:
    list(
      #> RMSE każdego modelu w tym roku;
      wyniki = bind_rows(lapply(names(modele), function(nm)
        data.frame(rok = rok_test, model = nm, rmse = rmse(test$dep, pred[[nm]])))),
      #> kwadraty błędów każdej obserwacji (do testu Diebolda-Mariano);
      bledy = bind_rows(lapply(names(modele), function(nm)
        data.frame(kod_powiatu = test$kod_powiatu, rok = rok_test, model = nm,
                   e2 = (test$dep - pred[[nm]])^2))),
      #> pary wybrane w tym roku.
      pary = attr(pr3, "pary") %>% mutate(rok_testowy = rok_test))
  })
  #> RMSE ze wszystkich lat.
  W <- wal$wyniki
  #> Błędy w układzie szerokim: jedna kolumna na model.
  E <- wal$bledy %>% tidyr::pivot_wider(names_from = model, values_from = e2)
  #> Porównania: każdy model z interakcjami vs model bez nich.
  porown <- setNames(rep("enet_progi", length(K)), paste0("enet_progi_int", K))
  #> Test Diebolda-Mariano dla każdego porównania.
  dm <- bind_rows(lapply(names(porown), function(a) {
    cbind(data.frame(model_a = a, model_b = porown[[a]]), test_dm(E, E[[a]] - E[[porown[[a]]]]))
  }))
  #> Tabela: średnie RMSE + wynik testu.
  tab <- W %>% group_by(model) %>% summarise(rmse_srednie = mean(rmse), .groups = "drop") %>%
    left_join(dm %>% select(model = model_a, wzgledem = model_b, srednia_roznica, p, lat_lepszy), by = "model")
  #> Zwróć wszystko.
  list(ranking = ranking, udzial = attr(ranking, "udzial_interakcji"), walidacja = tab,
       pary_okna = wal$pary, roczne = W)
}

# porównanie modeli determinantów
#> FUNKCJA: porównuje trzy modele determinantów (XGBoost, elastic net, hybryda).
ocena_xgb_determinantow <- function(panel, coords = NULL,
                                    lata_testowe = 2019:2024) {
  #> Dane determinantów.
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> Same dane.
  d <- P$d
  #> Walidacja krocząca; dla każdego roku:
  wal <- walidacja_kroczaca_lista(d, lata_testowe, function(train, test, rok_test) {
    #> naucz trzy modele;
    modele <- lapply(setNames(nm = names(MODELE_DET)), function(typ) dopasuj_det(train, P$cechy, typ))
    #> prognozy;
    pred <- lapply(modele, function(f) f(test))
    #> zwróć: RMSE, kwadraty błędów i progi znalezione w tym roku.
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
  #> Wyniki roczne.
  surowe <- wal$wyniki
  #> Średnie RMSE każdego modelu, od najlepszego.
  tabela <- surowe %>%
    group_by(model) %>%
    summarise(
      rmse_srednie = mean(rmse, na.rm = TRUE),
      rmse_sd = sd(rmse, na.rm = TRUE),
      lata_testowe = n(),
      .groups = "drop"
    ) %>%
    arrange(rmse_srednie)
  #> Błędy w układzie szerokim.
  E <- wal$bledy %>% tidyr::pivot_wider(names_from = typ, values_from = e2)
  #> Trzy porównania parami...
  pary <- list(c("enet", "xgb"), c("enet_progi", "enet"), c("enet_progi", "xgb"))
  #> ...test Diebolda-Mariano dla każdego (doczepiony do tabeli jako "dm").
  attr(tabela, "dm") <- bind_rows(lapply(pary, function(pr) {
    cbind(data.frame(model_a = MODELE_DET[[pr[1]]], model_b = MODELE_DET[[pr[2]]]),
          test_dm(E, E[[pr[1]]] - E[[pr[2]]]))
  }))
  #> Doczep progi z każdego roku (do sprawdzenia, czy są stabilne)...
  attr(tabela, "progi") <- wal$progi
  #> ...i wyniki roczne.
  attr(tabela, "wyniki_roczne") <- surowe
  #> Zwróć tabelę z doczepionymi wynikami.
  tabela
}

# ważność cech: EN vs XGBoost
#> FUNKCJA: porównuje WAŻNOŚĆ CECH w XGBoost i elastic net.
#> Metoda permutacyjna: "popsuj" cechę (wymieszaj jej wartości między
#> powiatami) i zobacz, o ile wzrośnie błąd. Duży wzrost = cecha ważna.
#> n_permutacji = 5: każdą cechę mieszamy 5 razy i uśredniamy.
porownanie_waznosci_modeli <- function(panel, coords = NULL,
                                       lata_testowe = 2019:2024,
                                       n_permutacji = 5) {
  #> Dane determinantów.
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> Same dane.
  d <- P$d
  #> Nazwy 9 predyktorów.
  preds <- names(PREDYKTORY_PANEL)
  #> Grupy kolumn mieszanych RAZEM: oba opóźnienia tej samej cechy (_lag1, _lag2)
  #> naraz, bo są prawie identyczne; gdyby mieszać tylko jedno, model
  #> "ratowałby się" drugim i ważność wyszłaby zaniżona.
  grupy <- c(setNames(lapply(preds, function(nm) paste0(nm, c("_lag1", "_lag2"))), preds),
             #> Plus odległość od stolicy jako osobna grupa.
             setNames(as.list(cechy_statyczne(d)), cechy_statyczne(d)))
  #> Ziarno losowości.
  set.seed(20261104)
  #> Dla obu modeli (XGBoost i elastic net) walidacja krocząca:
  wyniki <- bind_rows(lapply(c("xgb", "enet"), function(typ)
    walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
      #> naucz model na latach uczących;
      przewidz <- dopasuj_det(train, P$cechy, typ)
      #> błąd bazowy na roku testowym (bez mieszania);
      base <- rmse(test$dep, przewidz(test))
      #> dla każdej grupy cech:
      bind_rows(lapply(names(grupy), function(g) {
        #> 5 razy:
        delty <- replicate(n_permutacji, {
          #> losowa kolejność wierszy; kopia danych testowych;
          idx <- sample(nrow(test)); tp <- test
          #> wymieszaj kolumny tej grupy;
          for (k in grupy[[g]]) tp[[k]] <- test[[k]][idx]
          #> wzrost błędu po wymieszaniu.
          rmse(test$dep, przewidz(tp)) - base
        })
        #> Średni wzrost błędu dla tej cechy w tym roku.
        data.frame(typ = typ, rok = rok_test, cecha = g, delta_rmse = mean(delty))
      }))
    })))
  #> Podsumowanie:
  tab <- wyniki %>%
    #> dla każdego modelu i cechy...
    group_by(typ, cecha) %>%
    #> ...średnia z 6 lat;
    summarise(delta = mean(delta_rmse), .groups = "drop") %>%
    #> układ szeroki: kolumna XGBoost i kolumna elastic net;
    tidyr::pivot_wider(names_from = typ, values_from = delta) %>%
    #> czytelne nazwy kolumn;
    rename(waznosc_xgb = xgb, waznosc_enet = enet) %>%
    #> udział cechy w łącznej ważności (ujemne liczone jako 0);
    mutate(udzial_xgb = pmax(waznosc_xgb, 0) / sum(pmax(waznosc_xgb, 0)),
           udzial_enet = pmax(waznosc_enet, 0) / sum(pmax(waznosc_enet, 0)),
           #> ranga cechy w każdym modelu (1 = najważniejsza);
           ranga_xgb = rank(-waznosc_xgb), ranga_enet = rank(-waznosc_enet)) %>%
    #> posortuj według rang elastic net.
    arrange(ranga_enet)
  #> Korelacja Spearmana rang: czy oba modele uznają te same cechy za ważne?
  #> (1 = identyczna kolejność.)
  sp <- suppressWarnings(cor.test(tab$waznosc_xgb, tab$waznosc_enet,
                                  method = "spearman"))
  #> Doczep wynik korelacji do tabeli.
  attr(tab, "spearman") <- data.frame(rho = unname(sp$estimate), p = sp$p.value,
                                      n_cech = nrow(tab))
  #> Zwróć tabelę.
  tab
}

# ważność permutacyjna XGBoost
#> FUNKCJA: ważność permutacyjna KAŻDEJ kolumny XGBoost determinantów osobno
#> (3 permutacje), do testu istotności bootstrapem (funkcja niżej).
ocena_permutacyjna_determinantow <- function(panel, coords = NULL,
                                             lata_testowe = 2019:2024,
                                             n_permutacji = 3) {
  #> Dane i...
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> Same dane.
  d <- P$d
  #> ...lista cech.
  cechy <- P$cechy
  #> Ziarno.
  set.seed(20261024)
  #> Walidacja krocząca; dla każdego roku:
  surowe <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    #> naucz XGBoost determinantów;
    model <- xgb_dopasuj(train, cechy, cfg_det())
    #> dane testowe jako macierz;
    x_test <- as.matrix(test[, cechy])
    #> błąd bazowy;
    rmse_base <- rmse(test$dep, as.numeric(predict(model, x_test)))
    #> dla każdej kolumny:
    bind_rows(lapply(cechy, function(cecha) {
      #> 3 razy:
      delty <- vapply(seq_len(n_permutacji), function(j) {
        #> kopia danych;
        x_perm <- x_test
        #> wymieszaj tę kolumnę;
        x_perm[, cecha] <- sample(x_perm[, cecha], replace = FALSE)
        #> wzrost błędu.
        rmse(test$dep, as.numeric(predict(model, x_perm))) - rmse_base
      }, numeric(1))
      #> Wiersz wyniku (kolumny "peryferyjne" puste: zostały z wcześniejszej wersji).
      data.frame(rok = rok_test, model = "XGBoost determinantów (bez dep_lag)", cecha = cecha,
                 delta_rmse = mean(delty), delta_rmse_peryferyjne = NA_real_,
                 rmse_bazowe = rmse_base, rmse_bazowe_peryferyjne = NA_real_,
                 n_permutacji = n_permutacji)
    }))
  })
  #> Podsumowanie: średni i zmienność wzrostu błędu każdej cechy z 6 lat;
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
    #> posortuj od najważniejszej;
    arrange(model, desc(delta_rmse_srednia)) %>%
    #> structure doczepia wyniki roczne do tabeli.
    structure(wyniki_roczne = surowe)
}

# bootstrap ważności cech
#> FUNKCJA: czy ważność cechy jest ISTOTNA? Bootstrap blokowy po latach.
#> Losujemy ze zwracaniem lata testowe (np. 2019, 2019, 2021, 2022, 2024, 2024)
#> i liczymy średnią ważność; powtarzamy 1000 razy. Jeśli prawie zawsze
#> wychodzi powyżej 0, ważność jest stabilna.
#> Uwaga: lat jest tylko 6, więc ten test ma ograniczoną dokładność.
bootstrap_istotnosci_importance <- function(importance_roczna,
                                            n_boot = 1000,
                                            seed = 20261024) {
  #> Sprawdź, czy tabela ma potrzebne kolumny...
  wymagane <- c("rok", "model", "cecha", "delta_rmse")
  #> Których kolumn brakuje?
  brakujace <- setdiff(wymagane, names(importance_roczna))
  #> ...jeśli nie, zatrzymaj z błędem.
  if (length(brakujace) > 0) {
    #> Zatrzymaj z błędem i wypisz brakujące.
    stop("Brak kolumn bootstrapu importance: ",
         paste(brakujace, collapse = ", "))
  }
  #> Jedna wartość na rok, model i cechę (blok = rok).
  bloki <- importance_roczna %>%
    group_by(rok, model, cecha) %>%
    summarise(delta = mean(delta_rmse, na.rm = TRUE), .groups = "drop")
  #> Ziarno.
  set.seed(seed)
  #> Dla każdej pary model + cecha:
  wyniki <- lapply(split(bloki, interaction(bloki$model, bloki$cecha,
                                             drop = TRUE)), function(d) {
    #> lata;
    lata <- unique(d$rok)
    #> oszacowanie = średnia ważność;
    est <- mean(d$delta, na.rm = TRUE)
    #> 1000 razy:
    boot <- replicate(n_boot, {
      #> losuj lata ze zwracaniem;
      probka <- sample(lata, length(lata), replace = TRUE)
      #> średnia ważność w wylosowanej próbie.
      mean(d$delta[match(probka, d$rok)], na.rm = TRUE)
    })
    #> p-wartość: jak często średnia wypada po "złej" stronie zera (dwustronnie).
    p_emp <- 2 * min(mean(boot <= 0), mean(boot >= 0))
    #> Wiersz wyniku: model, cecha, ważność, 95% przedział (kwantyle 2,5% i 97,5%
    #> z 1000 losowań), p-wartość, liczba bloków i losowań.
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
  #> Sklej wyniki...
  bind_rows(wyniki) %>%
    group_by(model) %>%
    #> ...korekta Benjaminiego-Hochberga (FDR): przy wielu testach naraz część
    #> "istotnych" wyników byłaby przypadkowa; korekta to ogranicza;
    mutate(p_fdr = p.adjust(p_bootstrap, method = "BH")) %>%
    ungroup() %>%
    #> posortuj.
    arrange(model, p_fdr, desc(delta_rmse_srednia))
}

# dane XGBoost z lagami przestrzennymi
#> FUNKCJA: dane do XGBoost z cechami SĄSIADÓW ("lagi przestrzenne"):
#> średnia każdej cechy u 8 najbliższych powiatów.
przygotuj_dane_xgb_przestrzenny <- function(panel, coords, k = 8) {
  #> Bez współrzędnych nie da się: zatrzymaj z błędem.
  if (is.null(coords)) {
    #> Zatrzymaj z błędem.
    stop("Przestrzenny XGBoost wymaga centroidow_powiatow.csv.")
  }
  #> Dane prognostyczne.
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Same dane.
  d <- P$d
  #> Lista powiatów z położeniem (jeden wiersz na powiat).
  coords_d <- d %>%
    distinct(kod_powiatu, x, y) %>%
    arrange(kod_powiatu)
  #> Macierz 8 najbliższych sąsiadów (funkcja niżej).
  W <- macierz_knn(coords_d, k)
  #> Cechy bazowe.
  cechy_bazowe <- P$cechy
  #> Cechy, dla których liczymy średnią sąsiadów (bez roku i położenia).
  cechy_lagowane <- setdiff(cechy_bazowe, c("rok", "x", "y", "odl_stolica_km"))
  #> Nazwy nowych kolumn: sp_lag_ + nazwa.
  cechy_przestrzenne <- paste0("sp_lag_", cechy_lagowane)
  #> Utwórz je puste.
  for (cecha in cechy_przestrzenne) d[[cecha]] <- NA_real_

  #> Dla każdej cechy:
  for (j in seq_along(cechy_lagowane)) {
    #> Nazwa bieżącej cechy.
    cecha <- cechy_lagowane[j]
    #> podziel wartości według roku;
    wartosci <- split(d[[cecha]], d$rok)
    #> dla każdego roku:
    for (rok in names(wartosci)) {
      #> wiersze tego roku;
      idx <- which(d$rok == as.numeric(rok))
      #> ich pozycje w liście powiatów;
      kolejnosc <- match(d$kod_powiatu[idx], coords_d$kod_powiatu)
      #> wektor wartości w kolejności powiatów;
      vals <- rep(NA_real_, nrow(coords_d))
      #> Wpisz wartości powiatów na ich pozycje.
      vals[kolejnosc] <- d[[cecha]][idx]
      #> jeśli w danym roku brakuje któregoś powiatu, zatrzymaj z błędem;
      if (any(!is.finite(vals))) {
        #> Zatrzymaj z błędem (który rok i która cecha).
        stop("Niekompletne dane do przestrzennego laga: ", cecha,
             ", rok ", rok)
      }
      #> średnia u sąsiadów = macierz wag razy wektor wartości.
      d[[cechy_przestrzenne[j]]][idx] <- as.numeric(W %*% vals)[kolejnosc]
    }
  }
  #> Usuń wiersze z brakami w nowych cechach.
  d <- d %>% filter(if_all(all_of(cechy_przestrzenne), is.finite))
  #> Zwróć dane, pełną listę cech, macierz i listę powiatów.
  list(
    d = d,
    cechy = c(cechy_bazowe, cechy_przestrzenne),
    W = W,
    coords = coords_d
  )
}

# XGBoost bazowy vs przestrzenny
#> FUNKCJA: czy cechy sąsiadów poprawiają XGBoost? (bazowy vs przestrzenny)
ocena_xgb_przestrzennego <- function(panel, coords,
                                     lata_testowe = 2019:2024,
                                     k = 8) {
  #> Bez współrzędnych zatrzymaj z błędem.
  if (is.null(coords)) {
    #> Zatrzymaj z błędem.
    stop("Ocena przestrzennego XGBoost wymaga centroidow_powiatow.csv.")
  }
  #> Dane bez cech sąsiadów...
  P0 <- przygotuj_dane_xgb_panel(panel, coords)
  #> ...i z nimi.
  P1 <- przygotuj_dane_xgb_przestrzenny(panel, coords, k)
  #> Puste listy na wyniki.
  wyniki <- list()
  #> Pusta lista na prognozy.
  predykcje <- list()
  #> Dla każdego roku testowego (tu pętla for zamiast walidacja_kroczaca):
  for (rok_test in lata_testowe) {
    #> uczące i testowe bez cech sąsiadów;
    train0 <- P0$d %>% filter(rok < rok_test)
    #> Rok testowy (bez cech sąsiadów).
    test0 <- P0$d %>% filter(rok == rok_test)
    #> uczące i testowe z cechami sąsiadów;
    train1 <- P1$d %>% filter(rok < rok_test)
    #> Rok testowy (z cechami sąsiadów).
    test1 <- P1$d %>% filter(rok == rok_test)
    #> jeśli czegoś brak, pomiń rok (next).
    if (nrow(train0) == 0 || nrow(test0) == 0 ||
        nrow(train1) == 0 || nrow(test1) == 0) next

    #> Prognoza modelu bazowego...
    pred0 <- predykcja_xgb(train0, test0, P0$cechy)
    #> ...i przestrzennego.
    pred1 <- predykcja_xgb(train1, test1, P1$cechy)
    #> Które powiaty są peryferyjne.
    peryferyjne <- !is.na(test0$klasa) &
      test0$klasa == "peryferyjne"
    #> Dla każdego wariantu:
    for (spec in c("XGBoost bazowy", "XGBoost przestrzenny")) {
      #> jego prognoza;
      pred <- if (spec == "XGBoost bazowy") pred0 else pred1
      #> RMSE (wszystkie i peryferie);
      wyniki[[length(wyniki) + 1L]] <- data.frame(
        rok = rok_test,
        model = spec,
        rmse = rmse(test0$dep, pred),
        rmse_peryferyjne = if (any(peryferyjne))
          rmse(test0$dep[peryferyjne], pred[peryferyjne]) else NA_real_,
        n_test = nrow(test0),
        n_peryferyjne = sum(peryferyjne)
      )
      #> prognozy (do dalszych analiz).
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
  #> Wyniki roczne.
  surowe <- bind_rows(wyniki)
  #> Średnie RMSE i zmienność, od najlepszego.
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
  #> Doczep wyniki roczne i prognozy.
  attr(tabela, "wyniki_roczne") <- surowe
  #> Doczep prognozy.
  attr(tabela, "predykcje") <- bind_rows(predykcje)
  #> Zwróć tabelę.
  tabela
}

# q90 błędu XGBoost
#> FUNKCJA: 90. percentyl błędu bezwzględnego XGBoost (do przedziału 90%:
#> 9 na 10 pomyłek jest mniejszych niż ta wartość).
q90_bledow_xgb <- function(panel, coords = NULL, lata_testowe = 2019:2024, poziom = 0.90) {
  #> Dane prognostyczne.
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Same dane.
  d <- P$d
  #> Walidacja krocząca: błąd bezwzględny każdej prognozy.
  bledy <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test)
    data.frame(blad_abs = abs(test$dep - predykcja_xgb(train, test, P$cechy))))
  #> 90. percentyl wszystkich błędów (type = 8: jedna ze standardowych metod
  #> liczenia kwantyla).
  unname(quantile(bledy$blad_abs, probs = poziom, na.rm = TRUE, type = 8))
}

# Moran I (test permutacyjny)
#> FUNKCJA: I MORANA, miara autokorelacji przestrzennej: czy powiaty blisko
#> siebie mają podobne wartości? I > 0: podobne (skupiska), I < 0: różne,
#> I = 0: brak wzoru. Istotność z testu permutacyjnego (199 losowań).
moran_i <- function(z, W, n_permutacji = 199, seed = 1) {
  #> Wartości jako liczby.
  z <- as.numeric(z)
  #> Które są dostępne...
  ok <- is.finite(z)
  #> ...zostaw tylko je...
  z <- z[ok]
  #> ...i odpowiadające im wiersze/kolumny macierzy wag.
  W <- W[ok, ok, drop = FALSE]
  #> Za mało danych albo brak sąsiadów: zwróć NA.
  if (length(z) < 3 || sum(W) == 0) {
    #> Zwróć pusty wynik (NA).
    return(data.frame(moran_i = NA_real_, p_permutacyjne = NA_real_,
                      n = length(z)))
  }
  #> Wartości wyśrodkowane (minus średnia).
  zc <- z - mean(z)
  #> Suma kwadratów (mianownik).
  den <- sum(zc^2)
  #> Wzór na I Morana: (n / suma wag) * suma(w_ij * z_i * z_j) / suma(z^2).
  #> Licznik jest duży, gdy sąsiedzi mają odchylenia tego samego znaku.
  observed <- length(z) / sum(W) * sum(W * outer(zc, zc)) / den
  #> Ziarno.
  set.seed(seed)
  #> 199 razy:
  simulated <- replicate(n_permutacji, {
    #> wymieszaj wartości losowo między powiatami (niszczy wzór przestrzenny)...
    zp <- sample(z)
    zpc <- zp - mean(zp)
    #> ...i policz I Morana. To rozkład I, gdy wzoru NIE ma.
    length(zp) / sum(W) * sum(W * outer(zpc, zpc)) / sum(zpc^2)
  })
  #> Wynik:
  data.frame(
    #> zaobserwowane I;
    moran_i = observed,
    #> p-wartość: jak często losowe I jest co najmniej tak skrajne jak prawdziwe;
    p_permutacyjne = (1 + sum(abs(simulated) >= abs(observed))) /
      (n_permutacji + 1),
    #> liczba powiatów.
    n = length(z)
  )
}

# macierz k najbliższych sąsiadów
#> FUNKCJA: macierz k najbliższych sąsiadów (po odległości centroidów).
macierz_knn <- function(coords, k = 8) {
  #> Współrzędne w km.
  xy <- as.matrix(coords[, c("x", "y")])
  #> Odległości między wszystkimi parami.
  D <- as.matrix(dist(xy))
  #> Pusta macierz zer (powiaty x powiaty).
  W <- matrix(0, nrow = nrow(coords), ncol = nrow(coords))
  #> Dla każdego powiatu:
  for (i in seq_len(nrow(W))) {
    #> k+1 najbliższych (pierwszy to on sam)...
    sasiedzi <- order(D[i, ])[seq_len(min(k + 1L, nrow(W)))]
    #> ...usuń jego samego;
    sasiedzi <- sasiedzi[sasiedzi != i]
    #> każdy sąsiad dostaje wagę 1/k (wagi w wierszu sumują się do 1).
    if (length(sasiedzi) > 0) W[i, sasiedzi] <- 1 / length(sasiedzi)
  }
  #> Zwróć macierz.
  W
}

# autokorelacja reszt XGBoost
#> FUNKCJA: czy błędy XGBoost mają wzór przestrzenny? Jeśli reszty sąsiadów
#> są podobne, model pomija coś regionalnego.
ocena_autokorelacji_przestrzennej <- function(panel, coords = NULL,
                                               lata_testowe = 2019:2024,
                                               k = 8,
                                               n_permutacji = 199) {
  #> Bez współrzędnych zatrzymaj z błędem.
  if (is.null(coords)) {
    #> Zatrzymaj z błędem.
    stop("Diagnostyka przestrzenna wymaga centroidy_powiatow.csv.")
  }
  #> Dane prognostyczne.
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Same dane.
  d <- P$d
  #> Jeden wariant modelu (struktura listy zostawia miejsce na kolejne).
  warianty <- list("XGBoost prognostyczny" = P$cechy)
  #> Lista powiatów i macierz 8 sąsiadów.
  coords_d <- d %>%
    distinct(kod_powiatu, x, y) %>%
    arrange(kod_powiatu)
  #> Macierz 8 najbliższych sąsiadów.
  W <- macierz_knn(coords_d, k)
  #> Pusta lista na wyniki.
  wyniki <- list()

  #> Dla każdego roku testowego:
  for (rok_test in lata_testowe) {
    #> dane uczące;
    train <- d %>% filter(rok < rok_test)
    #> dane testowe w pełnym układzie powiatów (right_join), posortowane;
    test <- d %>%
      filter(rok == rok_test) %>%
      right_join(coords_d %>% select(kod_powiatu), by = "kod_powiatu") %>%
      arrange(kod_powiatu)
    #> jeśli brakuje danych dla któregoś powiatu, pomiń rok;
    if (nrow(train) == 0 || nrow(test) == 0 ||
        anyNA(test$dep)) next

    #> dla każdego wariantu:
    for (nazwa in names(warianty)) {
      #> Cechy tego wariantu.
      cechy <- warianty[[nazwa]]
      #> prognoza;
      pred <- predykcja_xgb(train, test, cechy)
      #> I Morana dla samej zmiennej dep (czy odpływ tworzy skupiska);
      diagnostyka_celu <- moran_i(test$dep, W, n_permutacji,
                                  seed = 1000 + rok_test)
      #> I Morana dla błędów (czy błędy tworzą skupiska);
      diagnostyka_reszt <- moran_i(test$dep - pred, W, n_permutacji,
                                   seed = 2000 + rok_test)
      #> wiersz wyniku.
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
  #> Sklej wyniki.
  bind_rows(wyniki)
}

# XGBoost: test na ostatnim roku
#> FUNKCJA: prosty sprawdzian XGBoost na jednym podziale czasowym:
#> uczenie do 2021, kontrola liczby drzew na 2022-2023, test na 2024.
uruchom_xgb_panel <- function(panel, coords = NULL) {
  #> Dane prognostyczne...
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Same dane...
  d <- P$d
  #> ...i lista cech.
  cechy <- P$cechy

  #> ...wiersze uczące (do 2021),
  train <- d$rok <= 2021
  #> kontrolne (2022-2023),
  valid <- d$rok %in% 2022:2023
  #> testowe (2024).
  test  <- d$rok >= 2024
  #> Jeśli którejś części brak, zatrzymaj z błędem.
  if (!any(train) || !any(valid) || !any(test)) {
    #> Zatrzymaj z błędem.
    stop("Brak danych dla podziału czasowego 2021/2022-2023/2024+.")
  }

  #> Dane uczące i kontrolne w formacie XGBoost.
  x_train <- xgb.DMatrix(as.matrix(d[train, cechy]), label = d$dep[train])
  #> Dane kontrolne w formacie XGBoost.
  x_valid <- xgb.DMatrix(as.matrix(d[valid, cechy]), label = d$dep[valid])
  #> Naucz XGBoost:
  model <- xgb.train(
    #> ustawienia modelu prognostycznego;
    params = cfg_prognoza()$params,
    data = x_train,
    #> do 1000 drzew (albo więcej, jeśli ustawienia mówią więcej)...
    nrounds = max(1000L, cfg_prognoza()$nrounds),
    #> ...śledząc błąd na danych kontrolnych...
    evals = list(train = x_train, valid = x_valid),
    #> ...i zatrzymując się, gdy przez 50 drzew nie spada.
    early_stopping_rounds = 50,
    verbose = 0
  )

  #> Prognoza dla 2024.
  pred <- as.numeric(predict(model, as.matrix(d[test, cechy])))
  #> Tabela wyników: kod, rok, prawda, klasa, zeszłoroczna zmiana.
  wynik <- d[test, c("kod_powiatu", "rok", "dep", "klasa", "dep_lag1")]
  #> Prognoza XGBoost.
  wynik$pred_xgb <- pred
  #> Prognoza naiwna (jak w zeszłym roku).
  wynik$pred_persistence <- wynik$dep_lag1

  #> Prognoza FE (uczona na tych samych latach).
  wynik$pred_fe <- predykcja_fe(d[train, ], d[test, ], cechy)

  #> Które powiaty są peryferyjne.
  peryferyjne <- !is.na(wynik$klasa) & wynik$klasa == "peryferyjne"
  #> Tabela RMSE trzech modeli (wszystkie powiaty i peryferie).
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
  #> RMSE XGBoost.
  xgb_rmse <- ocena$rmse[ocena$model == "XGBoost panelowy"]
  #> O ile procent XGBoost jest lepszy od FE...
  poprawa_fe <- 100 * (ocena$rmse[ocena$model == "FE panelowy"] -
                         xgb_rmse) /
    ocena$rmse[ocena$model == "FE panelowy"]
  #> ...i od prognozy naiwnej.
  poprawa_naive <- 100 *
    (ocena$rmse[ocena$model == "poprzedni rok"] - xgb_rmse) /
    ocena$rmse[ocena$model == "poprzedni rok"]
  #> Wpisz te procenty tylko w wierszu XGBoost.
  ocena$poprawa_vs_fe_pct <- ifelse(
    ocena$model == "XGBoost panelowy", poprawa_fe, NA_real_
  )
  #> O ile procent lepszy od naiwnej (tylko w wierszu XGBoost).
  ocena$poprawa_vs_poprzedni_rok_pct <- ifelse(
    ocena$model == "XGBoost panelowy", poprawa_naive, NA_real_
  )
  #> 90. percentyl błędu XGBoost w 2024.
  q90 <- unname(quantile(abs(wynik$dep - wynik$pred_xgb),
                         probs = 0.90, na.rm = TRUE))
  #> Zwróć model, ocenę, prognozy i q90.
  list(model = model, ocena = ocena, predykcje = wynik, q90 = q90)
}

# GW-XGBoost: lokalne SHAP
#> FUNKCJA: lokalne wartości SHAP z GW-XGBoost: dla każdego powiatu,
#> jak bardzo każda cecha wpływa na prognozę W TYM MIEJSCU.
gwxgb_lokalne <- function(G, k) {
  #> Dla każdego powiatu:
  bind_rows(lapply(seq_len(nrow(G$cent)), function(i) {
    #> jego model lokalny (pasmo k);
    m    <- dopasuj_lokalnie(G, i, k)
    #> jego wiersze;
    test <- G$d$pidx == i
    #> SHAP: wkład każdej cechy w każdą prognozę (predcontrib = TRUE);
    sh   <- predict(m, as.matrix(G$d[test, CECHY_GW]), predcontrib = TRUE)
    #> tylko nasze cechy (bez wyrazu wolnego);
    sh   <- sh[, CECHY_GW, drop = FALSE]
    #> wiersz wyniku dla każdej cechy:
    tibble(kod = G$cent$kod[i], x = G$cent$x[i], y = G$cent$y[i],
           cecha = CECHY_GW,
           #> średnia wartość bezwzględna SHAP (jak SILNIE cecha działa)...
           mean_abs_shap = colMeans(abs(sh)),
           #> ...i średnia SHAP (w którą STRONĘ: + podnosi, - obniża prognozę).
           mean_shap     = colMeans(sh))
  }))
}

# GW-XGBoost: lokalne testy permutacyjne
#> FUNKCJA: lokalny test istotności GW-XGBoost: czy cecha jest naprawdę
#> ważna w tym powiecie? 99 permutacji na parę powiat-cecha.
gwxgb_lokalne_permutacje <- function(G, k, n_permutacji = 99,
                                     seed = 20261024) {
  #> Ziarno.
  set.seed(seed)
  #> Dla każdego powiatu:
  bind_rows(lapply(seq_len(nrow(G$cent)), function(i) {
    #> model lokalny;
    m <- dopasuj_lokalnie(G, i, k)
    #> wiersze powiatu;
    test <- G$d$pidx == i
    #> ich cechy...
    dtest <- G$d[test, CECHY_GW, drop = FALSE]
    #> ...i prawda;
    y <- G$d$dep[test]
    #> za mało lat (mniej niż 3): pomiń;
    if (nrow(dtest) < 3) return(NULL)
    #> prognoza bez mieszania...
    pred_base <- as.numeric(predict(m, as.matrix(dtest)))
    #> ...i jej błąd;
    rmse_base <- rmse(y, pred_base)
    #> dla każdej cechy:
    bind_rows(lapply(CECHY_GW, function(cecha) {
      #> 99 razy:
      delty <- replicate(n_permutacji, {
        #> kopia danych...
        x_perm <- dtest
        #> ...z wymieszaną cechą...
        x_perm[[cecha]] <- sample(x_perm[[cecha]], replace = FALSE)
        #> ...i wzrost błędu;
        rmse(y, as.numeric(predict(m, as.matrix(x_perm)))) - rmse_base
      })
      #> wiersz wyniku: średni wzrost błędu, 95% przedział, p-wartość
      #> (odsetek permutacji, w których błąd NIE wzrósł).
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
    #> Korekta FDR wszystkich testów naraz. (Wynik: żaden nie jest istotny.)
    mutate(p_fdr = p.adjust(p_permutacyjne, method = "BH"))
}

# random search XGBoost (test odporności)
#> FUNKCJA: random search dla modelu prognostycznego z zapisem tabeli.
strojenie_xgb_losowe <- function(d, cechy) {
  #> Uruchom random search i zapisz tabelę do pliku.
  xgb_random_search(d, cechy, plik = "strojenie_xgb_losowe.csv")
}

# sieć neuronowa MLP
#> FUNKCJA: SIEĆ NEURONOWA (MLP: perceptron wielowarstwowy) z jedną warstwą
#> ukrytą. size = liczba neuronów, decay = kara za duże wagi (jak ridge).
mlp_dopasuj <- function(train, test, cechy, size, decay, n_startow = 5) {
  #> Średnie i odchylenia cech z danych UCZĄCYCH...
  mu <- colMeans(train[, cechy]); sdv <- apply(train[, cechy], 2, sd)
  #> ...(odchylenie 0 albo brak zamień na 1, żeby nie dzielić przez 0);
  sdv[!is.finite(sdv) | sdv == 0] <- 1
  #> funkcja standaryzująca dane (sieci wymagają cech w podobnej skali);
  sk <- function(df) scale(as.matrix(df[, cechy]), center = mu, scale = sdv)
  #> średnia i odchylenie dep;
  my <- mean(train$dep); sy <- sd(train$dep)
  #> standaryzuj dane uczące i testowe tymi samymi parametrami.
  xtr <- sk(train); xte <- sk(test)
  #> Sieć zaczyna od losowych wag i bywa niestabilna, więc uczymy ją
  #> 5 razy z różnych startów i uśredniamy prognozy (rowMeans):
  rowMeans(sapply(seq_len(n_startow), function(s) {
    #> ziarno startu;
    set.seed(s)
    #> naucz sieć na standaryzowanym dep; linout = TRUE: wyjście liniowe
    #> (regresja); maxit = do 1000 kroków; MaxNWts: limit liczby wag;
    m <- nnet::nnet(xtr, (train$dep - my) / sy, size = size, decay = decay,
                    linout = TRUE, maxit = 1000, trace = FALSE, MaxNWts = 5000)
    #> prognoza przeliczona z powrotem na promile.
    as.numeric(predict(m, xte)) * sy + my
  }))
}

# strojenie MLP
#> FUNKCJA: strojenie sieci: 20 losowych kombinacji (neurony, kara).
strojenie_mlp <- function(d, cechy, n_konfiguracji = 20, seed = 2026) {
  #> Ziarno.
  set.seed(seed)
  #> Losowe kombinacje: 1-12 neuronów, kara między 0,001 a 10 (log-jednostajnie).
  siatka <- data.frame(size = sample(1:12, n_konfiguracji, replace = TRUE),
                       decay = signif(exp(runif(n_konfiguracji, log(0.001), log(10))), 2))
  #> Dla każdej kombinacji: średni błąd na latach 2017 i 2018
  siatka$rmse_walidacja <- vapply(seq_len(nrow(siatka)), function(i) {
    mean(vapply(LATA_STROJENIA, function(r) {
      #> (uczenie na latach wcześniejszych; 3 starty dla szybkości).
      tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
      rmse(te$dep, mlp_dopasuj(tr, te, cechy, siatka$size[i], siatka$decay[i], 3))
    }, numeric(1)))
  }, numeric(1))
  #> Zwróć najlepszą kombinację.
  siatka[which.min(siatka$rmse_walidacja), ]
}

# Random Forest
#> FUNKCJA: RANDOM FOREST (las losowy): wiele drzew uczonych na losowych
#> próbkach, prognoza = średnia drzew.
rf_dopasuj <- function(train, test, cechy, cfg, n_drzew = 500) {
  #> ranger: szybka implementacja; 500 drzew;
  m <- ranger::ranger(x = as.data.frame(train[, cechy]), y = train$dep,
                      #> mtry: ile losowych cech drzewo rozważa przy każdym podziale;
                      num.trees = n_drzew, mtry = min(cfg$mtry, length(cechy)),
                      #> min.node.size: minimalna liczba obserwacji w liściu;
                      min.node.size = cfg$min_node_size,
                      #> sample.fraction: odsetek danych na drzewo;
                      sample.fraction = cfg$sample_fraction,
                      #> ziarno i liczba rdzeni.
                      seed = 1, num.threads = NTHREAD)
  #> Prognoza.
  as.numeric(predict(m, as.data.frame(test[, cechy]))$predictions)
}

# strojenie Random Forest
#> FUNKCJA: strojenie Random Forest: 20 losowych kombinacji ustawień.
strojenie_rf <- function(d, cechy, n_konfiguracji = 20, seed = 2026) {
  #> Ziarno.
  set.seed(seed)
  #> Liczba cech.
  p <- length(cechy)
  #> Losowe kombinacje mtry, rozmiaru liścia i odsetka danych.
  siatka <- data.frame(
    mtry = sample(seq(2, p), n_konfiguracji, replace = TRUE),
    min_node_size = sample(c(1, 3, 5, 10, 20, 40), n_konfiguracji, replace = TRUE),
    sample_fraction = round(runif(n_konfiguracji, 0.5, 1), 2))
  #> Średni błąd każdej kombinacji na latach 2017-2018 (300 drzew dla szybkości).
  siatka$rmse_walidacja <- vapply(seq_len(nrow(siatka)), function(i) {
    mean(vapply(LATA_STROJENIA, function(r) {
      tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
      rmse(te$dep, rf_dopasuj(tr, te, cechy, siatka[i, ], n_drzew = 300))
    }, numeric(1)))
  }, numeric(1))
  #> Zwróć najlepszą.
  siatka[which.min(siatka$rmse_walidacja), ]
}

# strojenie Geographical RF
#> FUNKCJA: strojenie Geographical Random Forest (las lokalny + globalny).
strojenie_grf <- function(d, cechy, n_konfiguracji = 10, seed = 2026) {
  #> Ziarno.
  set.seed(seed)
  #> 10 losowych kombinacji: liczba sąsiadów k, waga modelu lokalnego,
  #> rozmiar liścia.
  siatka <- data.frame(
    k = sample(c(15, 20, 30, 50, 80), n_konfiguracji, replace = TRUE),
    waga_lokalna = sample(c(0.25, 0.5, 0.75), n_konfiguracji, replace = TRUE),
    min_node_size = sample(c(3, 5, 10, 20), n_konfiguracji, replace = TRUE))
  #> Średni błąd na latach 2017-2018.
  siatka$rmse_walidacja <- vapply(seq_len(nrow(siatka)), function(i) {
    mean(vapply(LATA_STROJENIA, function(r) {
      tr <- d[d$rok < r, ]; te <- d[d$rok == r, ]
      rmse(te$dep, grf_predykcja(tr, te, cechy, k = siatka$k[i],
                                 waga_lokalna = siatka$waga_lokalna[i],
                                 min_node_size = siatka$min_node_size[i]))
    }, numeric(1)))
  }, numeric(1))
  #> Zwróć najlepszą.
  siatka[which.min(siatka$rmse_walidacja), ]
}

# XGBoost within (hybryda FE)
#> FUNKCJA: XGBoost "WITHIN": łączy ideę FE z XGBoost. Od każdej zmiennej
#> odejmujemy średnią powiatu, więc model uczy się tylko odchyleń od
#> "normy" powiatu, a stały poziom powiatu dodajemy na końcu.
xgb_within <- function(train, test, cechy, cfg) {
  #> Zmienne do odchylania (bez roku, położenia, odległości i średniej historycznej).
  zmienne <- setdiff(cechy, c("rok", "x", "y", "odl_stolica_km", "sr_dep_hist"))
  #> Średnie każdej zmiennej i dep w każdym powiecie (z danych UCZĄCYCH).
  srednie <- train %>% group_by(kod_powiatu) %>%
    summarise(across(all_of(c("dep", zmienne)), mean, .names = "m_{.col}"),
              .groups = "drop")
  #> Funkcja odchylająca: dołącz średnie i odejmij je od wartości.
  odchyl <- function(df) {
    #> Dołącz średnie powiatów.
    df <- left_join(df, srednie, by = "kod_powiatu")
    #> Od każdej zmiennej odejmij średnią jej powiatu.
    for (v in zmienne) df[[v]] <- df[[v]] - df[[paste0("m_", v)]]
    #> Zwróć odchylone dane.
    df
  }
  #> Odchyl dane uczące i testowe.
  tr <- odchyl(train); te <- odchyl(test)
  #> dep też jako odchylenie od średniej powiatu.
  tr$dep <- tr$dep - tr$m_dep
  #> Cechy: rok i odchylenia.
  cechy_w <- c("rok", zmienne)
  #> Prognoza = średnia powiatu + przewidziane odchylenie.
  te$m_dep + xgb_przewidz(xgb_dopasuj(tr, cechy_w, cfg), te, cechy_w)
}

# Geographical Random Forest
#> FUNKCJA: GEOGRAPHICAL RANDOM FOREST: średnia ważona lasu globalnego
#> (wszystkie powiaty) i lokalnego (k najbliższych powiatów).
grf_predykcja <- function(train, test, cechy, k = 30, waga_lokalna = 0.5,
                          min_node_size = 5) {
  #> Pomocnicza funkcja: las losowy z n drzewami.
  rf <- function(df, n) ranger::ranger(x = as.data.frame(df[, cechy]), y = df$dep,
                                       num.trees = n, min.node.size = min_node_size,
                                       seed = 1, num.threads = NTHREAD)
  #> Las globalny (500 drzew)...
  glob <- rf(train, 500)
  #> ...i jego prognoza.
  p_glob <- as.numeric(predict(glob, as.data.frame(test[, cechy]))$predictions)
  #> Położenie powiatów uczących.
  cent <- train %>% distinct(kod_powiatu, x, y)
  #> Start: prognoza lokalna = globalna.
  p_lok <- p_glob
  #> Dla każdego powiatu testowego:
  for (kod in unique(test$kod_powiatu)) {
    #> jego wiersze;
    ti <- which(test$kod_powiatu == kod)
    #> kwadraty odległości do powiatów uczących;
    d2 <- (cent$x - test$x[ti[1]])^2 + (cent$y - test$y[ti[1]])^2
    #> k najbliższych powiatów;
    sasiedzi <- cent$kod_powiatu[order(d2)[seq_len(min(k, nrow(cent)))]]
    #> las lokalny tylko na nich (200 drzew);
    lok <- rf(train[train$kod_powiatu %in% sasiedzi, ], 200)
    #> prognoza lokalna.
    p_lok[ti] <- as.numeric(predict(lok, as.data.frame(test[ti, cechy]))$predictions)
  }
  #> Wynik = waga * lokalna + (1 - waga) * globalna.
  waga_lokalna * p_lok + (1 - waga_lokalna) * p_glob
}

# odporność wyboru modelu
#> FUNKCJA: czy WYBÓR modelu jest odporny? Symuluje uczciwą procedurę:
#> w każdym roku wybieramy model, który był najlepszy W LATACH WCZEŚNIEJSZYCH,
#> i sprawdzamy, jak sobie radzi. pred = prognozy wszystkich modeli.
ocena_wyboru_modelu <- function(pred) {
  #> Kod jako tekst i kwadrat błędu każdej prognozy.
  pred <- pred %>% mutate(kod_powiatu = as.character(kod_powiatu), e2 = (dep - pred)^2)
  #> RMSE każdego modelu w każdym roku.
  roczne <- pred %>% group_by(model, rok) %>% summarise(rmse = sqrt(mean(e2)), .groups = "drop")
  #> Lata.
  lata <- sort(unique(pred$rok))
  #> Dla każdego roku poza pierwszym:
  wybor <- bind_rows(lapply(lata[-1], function(r) {
    #> średni błąd modeli w latach wcześniejszych, od najlepszego;
    h <- roczne %>% filter(rok < r) %>% group_by(model) %>% summarise(rmse_hist = mean(rmse), .groups = "drop") %>%
      arrange(rmse_hist)
    #> zapisz wybrany model i jego błąd w tym roku.
    data.frame(rok = r, wybrany = h$model[1], rmse_lat_wczesniejszych = h$rmse_hist[1],
               rmse_w_roku = roczne$rmse[roczne$model == h$model[1] & roczne$rok == r])
  }))
  #> Prognozy "procedury" = prognozy modelu wybranego w danym roku.
  proc <- bind_rows(lapply(seq_len(nrow(wybor)), function(i)
    pred %>% filter(rok == wybor$rok[i], model == wybor$wybrany[i]))) %>%
    mutate(model = "Procedura: wybór zagnieżdżony")
  #> Połącz prognozy procedury z prognozami wszystkich modeli.
  E <- bind_rows(pred %>% filter(rok %in% wybor$rok), proc)
  #> Układ szeroki: kolumna na model.
  W <- E %>% select(kod_powiatu, rok, model, e2) %>% tidyr::pivot_wider(names_from = model, values_from = e2)
  #> Pomocnicza funkcja: test Diebolda-Mariano A vs B.
  dm <- function(a, b, dane) {
    #> Test Diebolda-Mariano na różnicy kwadratów błędów A i B.
    t <- test_dm(dane, dane[[a]] - dane[[b]])
    #> Zwróć średnią różnicę i p-wartość.
    c(roznica = t$srednia_roznica, p = t$p)
  }
  #> Średni roczny RMSE każdego modelu i procedury.
  tab_z <- E %>% group_by(model, rok) %>% summarise(r = sqrt(mean(e2)), .groups = "drop") %>%
    group_by(model) %>% summarise(rmse = mean(r), .groups = "drop") %>% arrange(rmse)
  #> Test: procedura vs FE...
  d_fe <- dm("Procedura: wybór zagnieżdżony", "FE panelowy", W)
  #> ...i procedura vs elastic net.
  #> (Wynik: procedura jest ISTOTNIE GORSZA od obu. Uczciwy wybór "na bieżąco"
  #> nie dorównuje modelowi, który wygrywa dopiero z perspektywy wszystkich lat.)
  d_en <- dm("Procedura: wybór zagnieżdżony", "Elastic net", W)
  #> Tabela tych testów.
  attr_z <- data.frame(porownanie = c("procedura vs FE panelowy", "procedura vs Elastic net"),
                       srednia_roznica = c(d_fe[1], d_en[1]), p = c(d_fe[2], d_en[2]))
  #> Drugi sprawdzian (holdout): wybierz model na latach 2019-2022...
  sel <- roczne %>% filter(rok <= 2022) %>% group_by(model) %>% summarise(rmse_2019_2022 = mean(rmse), .groups = "drop")
  #> ...i sprawdź go na odłożonych latach 2023-2024.
  ho <- roczne %>% filter(rok >= 2023) %>% group_by(model) %>% summarise(rmse_2023_2024 = mean(rmse), .groups = "drop")
  #> Tabela: błąd w obu okresach dla każdego modelu.
  holdout <- left_join(sel, ho, by = "model") %>% arrange(rmse_2019_2022)
  #> Błędy z lat 2023-2024 w układzie szerokim.
  W2 <- pred %>% filter(rok >= 2023) %>% select(kod_powiatu, rok, model, e2) %>%
    tidyr::pivot_wider(names_from = model, values_from = e2)
  #> Test: najlepszy na 2019-2022 (elastic net) vs FE na latach 2023-2024.
  #> (Wynik: elastic net istotnie GORSZY od FE w 2023-2024.)
  d_ho <- dm(holdout$model[1], "FE panelowy", W2)
  #> Zapisz wybory,
  zapisz(wybor, "wybor_modelu_zagniezdzony.csv")
  #> tabelę RMSE,
  zapisz(tab_z, "wybor_modelu_zagniezdzony_rmse.csv")
  #> testy...
  zapisz(rbind(attr_z, data.frame(porownanie = paste(holdout$model[1], "vs FE panelowy (2023-2024)"),
                                     srednia_roznica = d_ho[1], p = d_ho[2])), "wybor_modelu_testy.csv")
  #> ...i tabelę holdout.
  zapisz(holdout, "wybor_modelu_holdout_2023_2024.csv")
  #> Zwróć wyniki bez wypisywania.
  invisible(list(wybor = wybor, zagniezdzony = tab_z, holdout = holdout))
}

# test odporności: 13 modeli vs FE
#> FUNKCJA: GŁÓWNE PORÓWNANIE 13 MODELI z FE (test odporności wyboru modelu).
#> sdm = cechy sąsiadów (W·X, W·y); jeśli podane, dochodzą 2 modele z nimi.
porownanie_modeli_ml <- function(panel, coords, lata_testowe = 2019:2024,
                                 sdm = NULL) {
  #> Dane prognostyczne...
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> ...z dodaną średnią historyczną zmiany ludności powiatu (sr_dep_hist,
  #> liczona tylko z lat WCZEŚNIEJSZYCH, od 2014 r.).
  d <- dodaj_sr_dep_hist(P$d, panel)
  #> Cechy podstawowe...
  cechy <- P$cechy
  #> ...i z dodaną średnią historyczną.
  cechy_sr <- c(cechy, "sr_dep_hist")
  #> Na start brak cech sąsiadów.
  cechy_w <- character(0)
  #> Jeśli podano cechy sąsiadów:
  if (!is.null(sdm)) {
    #> ich nazwy;
    cechy_w <- setdiff(names(sdm), c("kod_powiatu", "rok"))
    #> dołącz je i usuń wiersze z brakami.
    d <- d %>% left_join(sdm, by = c("kod_powiatu", "rok")) %>%
      filter(if_all(all_of(cechy_w), is.finite))
  }

  #> STROJENIE każdego modelu (wyłącznie na latach 2017-2018):
  #> XGBoost (random search, 200 kombinacji);
  cfg_xgb <- strojenie_xgb_losowe(d, cechy)
  #> sieć neuronowa;
  cfg_mlp <- strojenie_mlp(d, cechy_sr)
  #> wypisz wybrane ustawienia sieci;
  message(sprintf("MLP: size = %d, decay = %g", cfg_mlp$size, cfg_mlp$decay))
  #> Random Forest;
  cfg_rf <- strojenie_rf(d, cechy_sr)
  #> Geographical Random Forest;
  cfg_grf <- strojenie_grf(d, cechy_sr)
  #> elastic net uczony na latach do 2018 (tylko do zapisu wybranych alfa/lambda).
  en_s <- enet_dopasuj(d %>% filter(rok <= max(LATA_STROJENIA)), cechy_sr)
  #> Tabela strojenia: model, metoda, liczba sprawdzonych konfiguracji,
  #> wybrane ustawienia (sprintf wstawia liczby do tekstu, np. %d = liczba
  #> całkowita, %.2f = 2 miejsca po przecinku) i błąd walidacyjny.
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
  #> Zapisz tabelę strojenia.
  zapisz(strojenie_tab, "strojenie_modeli_ml.csv")

  #> Skróty: prognoza XGBoost z podanymi ustawieniami...
  xgb_cfg <- function(train, test, cechy, cfg) {
    #> Prognoza XGBoost z podanymi ustawieniami.
    predykcja_xgb(train, test, cechy, cfg)
  }
  #> ...Random Forest z dostrojonymi ustawieniami...
  pred_rf <- function(train, test, cechy) rf_dopasuj(train, test, cechy, cfg_rf)
  #> ...elastic net (naucz i przewiduj)...
  pred_enet <- function(train, test, cechy) enet_przewidz(enet_dopasuj(train, cechy), test)
  #> ...dane determinantów (do progów hybrydy)...
  d_det <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> ...hybryda: progi szukane na latach przed rokiem testowym, potem elastic
  #> net z cechami łamanymi.
  pred_hybryda <- function(train, test, cechy, rok_test) {
    #> Progi z lat przed rokiem testowym (bez wycieku z przyszłości).
    pr <- progi_ale(d_det$d %>% filter(rok < rok_test), d_det$cechy)
    #> Elastic net na cechach z dodanymi cechami łamanymi.
    pred_enet(dodaj_progi(train, pr), dodaj_progi(test, pr),
              c(cechy, paste0("prog_", pr$cecha)))
  }

  #> WALIDACJA KROCZĄCA 2019-2024; dla każdego roku prognozy wszystkich modeli:
  pred <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test) {
    #> FE;
    p_fe <- predykcja_fe(train, test, cechy)
    #> XGBoost ze średnią historyczną (używany też w ensemble);
    p_xgb_sr <- predykcja_xgb(train, test, cechy_sr)
    p <- list(
      #> lista prognoz:
      #> FE panelowy;
      `FE panelowy` = p_fe,
      #> XGBoost z ustawieniami domyślnymi;
      `XGBoost` = predykcja_xgb(train, test, cechy),
      #> XGBoost dostrojony random searchem;
      `XGBoost dostrojony (random search)` = xgb_cfg(train, test, cechy, cfg_xgb),
      #> XGBoost + średnia historyczna powiatu;
      `XGBoost + średnia powiatu` = p_xgb_sr,
      #> XGBoost within (odchylenia od średniej powiatu);
      `XGBoost within (hybryda FE)` = xgb_within(train, test, cechy, cfg_xgb),
      #> sieć neuronowa;
      `Sieć neuronowa MLP` = mlp_dopasuj(train, test, cechy_sr,
                                         cfg_mlp$size, cfg_mlp$decay),
      #> Random Forest;
      `Random Forest` = pred_rf(train, test, cechy_sr),
      #> Geographical Random Forest;
      `Geographical Random Forest` = grf_predykcja(train, test, cechy_sr, k = cfg_grf$k,
                                                   waga_lokalna = cfg_grf$waga_lokalna,
                                                   min_node_size = cfg_grf$min_node_size),
      #> ELASTIC NET (wynik: najlepszy średnio);
      `Elastic net` = pred_enet(train, test, cechy_sr),
      #> hybryda elastic net + progi;
      `Hybryda: elastic net + progi z ALE` = pred_hybryda(train, test, cechy_sr, rok_test),
      #> ensemble: średnia FE i XGBoost;
      `Ensemble (FE + XGBoost)/2` = (p_fe + p_xgb_sr) / 2,
      #> naiwna: jak w zeszłym roku.
      `poprzedni rok` = test$dep_lag1
    )
    #> Jeśli są cechy sąsiadów, dodaj:
    if (length(cechy_w) > 0) {
      #> XGBoost z cechami sąsiadów;
      p[["XGBoost + cechy SDM (W·X, W·y)"]] <-
        predykcja_xgb(train, test, c(cechy_sr, cechy_w))
      #> elastic net z cechami sąsiadów.
      p[["Elastic net + cechy SDM (W·X, W·y)"]] <-
        pred_enet(train, test, c(cechy_sr, cechy_w))
    }
    #> Tabela: każda prognoza każdego modelu (powiat, rok, prawda, model, prognoza).
    bind_rows(lapply(names(p), function(nm)
      data.frame(kod_powiatu = test$kod_powiatu, rok = rok_test,
                 dep = test$dep, model = nm, pred = p[[nm]])))
  })
  #> Zapisz wszystkie prognozy.
  zapisz(pred, "porownanie_modeli_ml_predykcje.csv")

  #> Prognozy FE (punkt odniesienia).
  ref <- pred %>% filter(model == "FE panelowy") %>%
    select(kod_powiatu, rok, p_fe = pred)
  #> TEST DIEBOLDA-MARIANO każdego modelu względem FE:
  dm <- pred %>% filter(model != "FE panelowy") %>%
    left_join(ref, by = c("kod_powiatu", "rok")) %>%
    #> różnica kwadratów błędów (model minus FE) dla każdej obserwacji;
    mutate(roznica = (dep - pred)^2 - (dep - p_fe)^2) %>%
    #> osobno dla każdego modelu...
    group_by(model) %>%
    #> ...test (group_modify wykonuje kod dla każdej grupy);
    group_modify(~ {
      t <- test_dm(.x, .x$roznica)
      data.frame(dm_srednia_roznica = t$srednia_roznica, dm_p = t$p)
    }) %>% ungroup() %>%
    #> KOREKTA HOLMA: testujemy wiele modeli naraz, więc p-wartości zostają
    #> odpowiednio podniesione, żeby przypadkowe "wygrane" nie przeszły.
    mutate(dm_p_holm = p.adjust(dm_p, method = "holm"))
  #> Osobne porównanie: hybryda vs zwykły elastic net (czy progi pomagają?).
  hyb <- pred %>% filter(model %in% c("Elastic net", "Hybryda: elastic net + progi z ALE")) %>%
    select(kod_powiatu, rok, dep, model, pred) %>%
    tidyr::pivot_wider(names_from = model, values_from = pred)
  #> Różnica kwadratów błędów...
  hyb$roznica <- (hyb$dep - hyb[["Hybryda: elastic net + progi z ALE"]])^2 -
    (hyb$dep - hyb[["Elastic net"]])^2
  #> ...test...
  t_h <- test_dm(hyb, hyb$roznica)
  #> ...i zapis.
  zapisz(data.frame(porownanie = "Hybryda vs elastic net (prognoza)",
                    srednia_roznica = t_h$srednia_roznica, p = t_h$p, lat_lepsza = t_h$lat_lepszy),
         "prognoza_dm_hybryda_vs_enet.csv")

  #> RMSE każdego modelu w każdym roku.
  roczne <- pred %>% group_by(model, rok) %>%
    summarise(r = rmse(dep, pred), .groups = "drop")
  #> RMSE FE w każdym roku.
  r_fe <- roczne %>% filter(model == "FE panelowy") %>% select(rok, r_fe = r)
  #> Tabela końcowa:
  tabela <- roczne %>% left_join(r_fe, by = "rok") %>%
    group_by(model) %>%
    #> średnie RMSE z 6 lat, jego zmienność i w ilu latach model był lepszy od FE;
    summarise(rmse_srednie = mean(r), rmse_sd = sd(r),
              lat_lepszy_od_FE = sum(r < r_fe), .groups = "drop") %>%
    #> dołącz wyniki testów;
    left_join(dm, by = "model") %>%
    #> posortuj od najlepszego.
    arrange(rmse_srednie)
  #> Zapisz (to tabela z porównaniem 13 modeli w raporcie).
  zapisz(tabela, "porownanie_modeli_ml.csv")
  #> Sprawdź odporność wyboru modelu (procedura i holdout, funkcja wyżej).
  ocena_wyboru_modelu(pred)
  #> Doczep ustawienia sieci i prognozy.
  attr(tabela, "mlp") <- cfg_mlp
  #> Doczep wszystkie prognozy.
  attr(tabela, "predykcje") <- pred
  #> Zwróć tabelę.
  tabela
}

# krzywa ALE
#> FUNKCJA: krzywa ALE (Accumulated Local Effects) dla jednej cechy.
#> Pokazuje, jak zmienia się prognoza, gdy rośnie wartość cechy, przy
#> zachowaniu realistycznych kombinacji pozostałych cech.
#> Idea: dziel wartości cechy na 10 przedziałów; w każdym przesuń obserwacje
#> z dolnej na górną krawędź przedziału i zmierz średnią zmianę prognozy;
#> zsumuj zmiany narastająco.
ale_cecha <- function(model, X, zmienna, n_bins = 10) {
  #> Kolumna cechy (z końcówką _lag1, jeśli taka istnieje).
  v1 <- if (paste0(zmienna, "_lag1") %in% names(X)) paste0(zmienna, "_lag1") else zmienna
  #> Kolumna z drugim opóźnieniem...
  v2 <- paste0(zmienna, "_lag2")
  #> ...i czy istnieje.
  ma_lag2 <- v2 %in% names(X)
  #> Krawędzie przedziałów: kwantyle (każdy przedział ma podobną liczbę obserwacji);
  #> unique usuwa powtórzone krawędzie.
  krawedzie <- unique(unname(quantile(X[[v1]], seq(0, 1, length.out = n_bins + 1))))
  #> Numer przedziału każdej obserwacji.
  kosz <- cut(X[[v1]], krawedzie, include.lowest = TRUE, labels = FALSE)
  #> Skrót: prognoza modelu.
  przewidz <- function(D) as.numeric(predict(model, as.matrix(D)))
  #> Liczba przedziałów.
  K <- length(krawedzie) - 1
  #> Miejsce na średnie zmiany i liczebności.
  delta <- numeric(K); n <- integer(K)
  #> Dla każdego przedziału:
  for (k in seq_len(K)) {
    #> jego obserwacje i ich liczba;
    i <- which(kosz == k); n[k] <- length(i)
    #> pusty przedział pomiń;
    if (n[k] == 0) next
    #> funkcja ustawiająca cechę na zadaną wartość:
    ustaw <- function(wartosc) {
      #> kopia obserwacji z przedziału;
      D <- X[i, , drop = FALSE]
      #> o ile ją przesuwamy;
      przes <- wartosc - D[[v1]]
      #> nowa wartość _lag1;
      D[[v1]] <- wartosc
      #> _lag2 przesuwamy o tyle samo (inaczej powstałyby nierealne kombinacje,
      #> bo oba opóźnienia są prawie równe);
      if (ma_lag2) D[[v2]] <- D[[v2]] + przes
      #> Zwróć zmienione dane.
      D
    }
    #> średnia zmiana prognozy między górną a dolną krawędzią przedziału.
    delta[k] <- mean(przewidz(ustaw(krawedzie[k + 1])) - przewidz(ustaw(krawedzie[k])))
  }
  #> Narastająca suma zmian = krzywa ALE (start w 0).
  ale <- c(0, cumsum(delta))
  #> Środki odcinków krzywej...
  srodki <- (ale[-1] + ale[-length(ale)]) / 2
  #> ...wyśrodkowanie: średni efekt (ważony liczebnością) = 0.
  ale <- ale - sum(n * srodki) / sum(n)
  #> Zwróć krzywą: cecha, krawędzie (x), efekt ALE (y), liczebności.
  data.frame(cecha = zmienna, x = krawedzie, ale = ale, n_w_koszu = c(n, NA))
}

# ocena nieliniowości i progu
#> FUNKCJA: czy krzywa ALE jest prosta, czy łamana? Gdzie jest próg?
ocena_nieliniowosci <- function(krzywa) {
  #> x i y krzywej.
  x <- krzywa$x; y <- krzywa$ale
  #> Dopasuj prostą...
  lin <- lm(y ~ x)
  #> ...i jej R2 (jaką część kształtu wyjaśnia prosta).
  r2_lin <- if (var(y) > 0) summary(lin)$r.squared else 1
  #> Kandydaci na próg: krawędzie bez dwóch skrajnych z każdej strony.
  kandydaci <- x[-c(1, 2, length(x) - 1, length(x))]
  #> Na start brak najlepszego.
  najlepszy <- NULL
  #> Dla każdego kandydata b:
  for (b in kandydaci) {
    #> linia łamana: y = a + b1*x + b2*max(x - b, 0) (inne nachylenie za progiem);
    m <- lm(y ~ x + pmax(x - b, 0))
    #> zapamiętaj tę, która najlepiej pasuje (najmniejsza suma kwadratów reszt).
    if (is.null(najlepszy) || deviance(m) < deviance(najlepszy$m)) najlepszy <- list(m = m, b = b)
  }
  #> Współczynniki najlepszej.
  cf <- coef(najlepszy$m)
  #> Wynik:
  data.frame(cecha = krzywa$cecha[1],
             #> zakres efektu (jak bardzo cecha zmienia prognozę);
             zakres_efektu = diff(range(y)),
             #> R2 prostej;
             r2_liniowe = r2_lin,
             #> próg;
             prog = najlepszy$b,
             #> nachylenie przed progiem i po nim;
             nachylenie_przed = cf[2], nachylenie_po = cf[2] + cf[3],
             #> R2 linii łamanej.
             r2_lamane = if (var(y) > 0) summary(najlepszy$m)$r.squared else 1,
             row.names = NULL)
}

# nieliniowości (ALE)
#> FUNKCJA: analiza nieliniowości wszystkich cech + rysunek.
analiza_nieliniowosci <- function(panel, coords) {
  #> Dane determinantów.
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> XGBoost addytywny (drzewa z 1 pytaniem) na wszystkich danych.
  model <- xgb_dopasuj(P$d, P$cechy, cfg_det_add())
  #> Cechy jako tabela.
  X <- as.data.frame(P$d[, P$cechy])
  #> Cechy do zbadania.
  zmienne <- c(names(PREDYKTORY_PANEL), cechy_statyczne(P$d))
  #> Krzywe ALE wszystkich cech.
  krzywe <- bind_rows(lapply(zmienne, function(v) ale_cecha(model, X, v)))
  #> Ocena każdej krzywej, od cechy o największym efekcie.
  #> (Wynik: udział 65+ z progiem ok. 19%, odległość ok. 41 km.)
  ocena <- bind_rows(lapply(split(krzywe, krzywe$cecha), ocena_nieliniowosci)) %>%
    arrange(desc(zakres_efektu))
  #> Zapisz krzywe...
  zapisz(krzywe, "nieliniowosci_ale.csv")
  #> ...i ocenę.
  zapisz(ocena, "nieliniowosci_ocena.csv")

  #> RYSUNEK: krzywe z czytelnymi etykietami (w kolejności siły efektu);
  kol <- krzywe %>% mutate(etykieta = factor(etykieta(cecha),
                                             levels = etykieta(ocena$cecha)))
  #> progi do narysowania (tylko cechy wyraźnie nieliniowe);
  progi <- ocena %>% filter(r2_liniowe < 0.9) %>%
    mutate(etykieta = factor(etykieta(cecha), levels = levels(kol$etykieta)))
  #> ggplot: oś x = wartość cechy, oś y = efekt ALE;
  p <- ggplot(kol, aes(x, ale)) +
    #> pozioma linia zera;
    geom_hline(yintercept = 0, colour = "grey60") +
    #> pionowe czerwone przerywane linie w miejscach progów;
    geom_vline(data = progi, aes(xintercept = prog), linetype = "dashed",
               colour = "#b2182b") +
    #> niebieska krzywa z punktami;
    geom_line(linewidth = 1, colour = "#2166ac") + geom_point(size = 1.3, colour = "#2166ac") +
    #> osobny panel dla każdej cechy (4 w rzędzie, każdy z własną osią x);
    facet_wrap(~etykieta, scales = "free_x", ncol = 4) +
    #> tytuły i opisy osi;
    labs(title = "Nieliniowości: efekty ALE w modelu determinantów (XGBoost, peryferie)",
         subtitle = "Oś Y: wpływ na roczną zmianę ludności [‰]; czerwona linia = wykryty próg (gdy R² liniowe < 0,9)",
         x = "wartość cechy (rok t−1)", y = "efekt ALE [‰]") +
    #> minimalistyczny styl.
    theme_minimal(base_size = 10) +
    theme(plot.title = element_text(face = "bold"))
  #> Zapisz rysunek do PNG.
  ggsave(file.path(OUT, "rys_nieliniowosci_ale.png"), p, width = 12, height = 7.5, dpi = 150)
  #> Zwróć ocenę.
  ocena
}

# walidacja przestrzenno-czasowa
#> FUNKCJA: walidacja przestrzenna: jak dobrze modele przewidują powiaty,
#> których NIE widziały (inne regiony), a nie tylko kolejne lata.
walidacja_przestrzenna <- function(panel, coords, granice, n_blokow = 10) {
  #> Dane prognostyczne.
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> Dane i lista cech.
  d <- P$d; cechy <- P$cechy
  #> Ziarno.
  set.seed(1)
  #> Lista powiatów z położeniem.
  cent <- d %>% distinct(kod_powiatu, x, y)
  #> k-means dzieli powiaty na 10 zwartych bloków geograficznych
  #> (nstart = 25: 25 prób startu, wybór najlepszego podziału).
  cent$blok <- kmeans(cent[, c("x", "y")], n_blokow, nstart = 25)$cluster
  #> Blok każdego wiersza.
  d$blok <- cent$blok[match(d$kod_powiatu, cent$kod_powiatu)]
  #> Dla porównania: losowy przydział wierszy do 10 grup.
  d$fold_losowy <- sample(rep(seq_len(n_blokow), length.out = nrow(d)))

  #> Cztery modele:
  modele <- list(
    #> XGBoost;
    `XGBoost` = function(tr, te) predykcja_xgb(tr, te, cechy),
    #> elastic net;
    `Elastic net` = function(tr, te) enet_przewidz(enet_dopasuj(tr, cechy), te),
    #> zwykła regresja OLS;
    `OLS (pooled)` = function(tr, te) {
      m <- lm(as.formula(paste("dep ~", paste(cechy, collapse = " + "))), data = tr)
      as.numeric(predict(m, te))
    },
    #> naiwna.
    `poprzedni rok` = function(tr, te) te$dep_lag1
  )
  #> Trzy schematy sprawdzianu:
  schematy <- list(
    #> losowy: test na losowych wierszach (najłatwiejszy, bo model widział
    #> te same powiaty w innych latach);
    `losowy (obserwacje)` = function(k) list(tr = d$fold_losowy != k, te = d$fold_losowy == k),
    #> przestrzenny: test na całym bloku powiatów, których model nie widział;
    `przestrzenny blokowy` = function(k) list(tr = d$blok != k, te = d$blok == k),
    #> przestrzenno-czasowy: test na bloku i to w latach 2019+, uczenie
    #> na innych blokach i latach przed 2019 (najtrudniejszy, najbardziej uczciwy).
    `przestrzenno-czasowy` = function(k) list(tr = d$blok != k & d$rok < 2019,
                                              te = d$blok == k & d$rok >= 2019)
  )
  #> Dla każdego schematu i każdego bloku:
  pred <- bind_rows(lapply(names(schematy), function(s) {
    bind_rows(lapply(seq_len(n_blokow), function(k) {
      #> podział;
      idx <- schematy[[s]](k)
      #> dane uczące i testowe;
      tr <- d[idx$tr, ]; te <- d[idx$te, ]
      #> pusty test pomiń;
      if (nrow(te) == 0) return(NULL)
      #> prognozy wszystkich modeli.
      bind_rows(lapply(names(modele), function(mn)
        data.frame(schemat = s, model = mn, dep = te$dep, pred = modele[[mn]](tr, te))))
    }))
  }))
  #> RMSE i MAE każdego modelu w każdym schemacie.
  wynik <- pred %>% group_by(schemat, model) %>%
    summarise(rmse = rmse(dep, pred), mae = mae(dep, pred), n = n(), .groups = "drop")
  #> Zapisz.
  zapisz(wynik, "walidacja_przestrzenna.csv")

  #> MAPA bloków: dołącz blok do granic;
  g <- merge(granice, cent %>% select(kod_powiatu, blok), by = "kod_powiatu")
  #> szare tło;
  p <- ggplot() +
    geom_sf(data = granice[, "geometry"], fill = "grey92", colour = NA) +
    #> powiaty pokolorowane według bloku;
    geom_sf(data = g, aes(fill = factor(blok)), colour = "white", linewidth = 0.1) +
    #> paleta kolorów;
    scale_fill_brewer(palette = "Paired", name = "blok") +
    #> tytuł;
    labs(title = "Bloki przestrzenne walidacji (k-means na centroidach powiatów)") +
    #> bez osi;
    theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))
  #> zapisz PNG.
  ggsave(file.path(OUT, "mapa_bloki_walidacji.png"), p, width = 7.5, height = 6, dpi = 150)
  #> Zwróć wyniki.
  wynik
}

# ETAP: strojenie XGBoost
#> ETAP (z main): STROJENIE XGBoost.
etap_strojenie_xgb <- function(dane) {
  #> 4 warianty modelu prognostycznego (na latach 2017-2018).
  strojenie <- strojenie_xgb_panel(dane$panel, coords = NULL)
  #> Wpisz zwycięzcę do "szuflady" ustawień.
  KONFIG_XGB$prognoza <- strojenie$config
  #> Dane determinantów...
  P_det <- przygotuj_dane_xgb_determinanty(dane$panel, dane$coords)
  #> ...random search 200 kombinacji dla modelu determinantów.
  rs_det <- xgb_random_search(P_det$d, P_det$cechy, plik = "strojenie_xgb_determinanty.csv")
  #> Wpisz zwycięzcę.
  KONFIG_XGB$determinanty <- rs_det[c("params", "nrounds")]
  #> Nazwy ustawień.
  hp <- c("max_depth", "eta", "min_child_weight", "subsample", "colsample_bytree", "lambda", "alpha", "gamma")
  #> Najlepsza kombinacja z drzewami 1-pytaniowymi (model addytywny do progów).
  s1 <- rs_det$siatka[rs_det$siatka$max_depth == 1, ][1, ]
  #> Wpisz ją jako ustawienia modelu addytywnego.
  KONFIG_XGB$addytywny <- list(params = modifyList(XGB_PARAMS, as.list(s1[hp])),
                               nrounds = as.integer(s1$nrounds))
  #> Zapisz ją...
  zapisz(s1, "strojenie_xgb_determinanty_addytywny.csv")
  #> ...i wyniki 4 wariantów.
  zapisz(strojenie$wyniki, "strojenie_xgb_peryferie.csv")
  #> Zwróć bez wypisywania.
  invisible(strojenie)
}

# ETAP: GW-XGBoost
#> ETAP: GW-XGBoost.
etap_gwxgb <- function(dane) {
  #> Dane.
  G <- przygotuj_gw(dane$panel, dane$coords)
  #> Komunikat o liczbie powiatów i obserwacji.
  message(sprintf("GW-XGBoost: %d powiatów, %d obserwacji", nrow(G$cent), nrow(G$d)))
  #> Wybór pasma k.
  cv <- wybierz_pasmo(G)
  #> Najlepsze SKOŃCZONE k (bez modelu globalnego).
  k_op <- with(cv[is.finite(cv$k), ], k[which.min(rmse_cv)])  # najlepsze skończone k
  #> Lokalne SHAP...
  loc <- gwxgb_lokalne(G, k_op)
  #> ...zapis.
  zapisz(loc, "gwxgb_lokalne_shap.csv")
  #> Lokalne testy permutacyjne...
  testy <- gwxgb_lokalne_permutacje(G, k_op, n_permutacji = 99)
  #> ...zapis.
  zapisz(testy, "gwxgb_lokalne_testy_permutacyjne.csv")
  #> Mapy (część 6).
  wykresy_gw(loc, dane$granice)
  #> Zwróć wyniki.
  list(lokalne = loc, testy = testy, pasmo = k_op)
}

# ETAP: uczenie maszynowe
#> ETAP (z main): UCZENIE MASZYNOWE. Uruchamia wszystkie analizy tej części
#> po kolei i zapisuje wyniki do outputs.
etap_ml <- function(dane) {
  #> Skróty.
  panel <- dane$panel; coords <- dane$coords
  #> GW-XGBoost (tylko gdy są współrzędne).
  gw <- if (is.null(coords)) NULL else etap_gwxgb(dane)
  #> XGBoost na podziale 2021/2022-2023/2024...
  xgb_panel <- uruchom_xgb_panel(panel, coords)
  #> ...zapis oceny...
  zapisz(xgb_panel$ocena, "xgb_panel_ocena.csv")
  #> ...i prognoz.
  zapisz(xgb_panel$predykcje, "xgb_panel_predykcje.csv")
  #> Porównanie bazowe (XGBoost, FE, naiwna, korekta lokalna)...
  benchmark <- ocena_modeli_panelowych(panel, coords, lata_testowe = 2019:2024)
  #> ...zapis.
  zapisz(benchmark, "porownanie_modeli_panelowych.csv")
  #> Zapisz wyniki roczne porównania bazowego.
  zapisz(attr(benchmark, "wyniki_roczne"), "porownanie_modeli_panelowych_lata.csv")
  #> Trzy modele determinantów...
  warianty <- ocena_xgb_determinantow(panel, coords, lata_testowe = 2019:2024)
  #> ...zapis wyników, wyników rocznych, testów i progów.
  zapisz(warianty, "porownanie_xgb_demograficzny_strukturalny.csv")
  #> Zapisz wyniki roczne modeli determinantów,
  zapisz(attr(warianty, "wyniki_roczne"), "porownanie_xgb_demograficzny_strukturalny_lata.csv")
  #> testy Diebolda-Mariano między nimi,
  zapisz(attr(warianty, "dm"), "determinanty_dm.csv")
  #> progi z każdego roku (stabilność progów).
  zapisz(attr(warianty, "progi"), "progi_ale_stabilnosc.csv")
  #> Interakcje...
  inter <- ocena_interakcji(panel, coords)
  #> ...zapis rankingu, walidacji i wybranych par.
  zapisz(inter$ranking %>% mutate(udzial_interakcji_ogolem = inter$udzial), "interakcje_ranking.csv")
  #> Zapisz walidację interakcji...
  zapisz(inter$walidacja, "interakcje_walidacja.csv")
  #> ...i pary wybrane w każdym roku.
  zapisz(inter$pary_okna, "interakcje_pary_okna.csv")
  #> Ważność cech EN vs XGBoost...
  waznosc <- porownanie_waznosci_modeli(panel, coords)
  #> ...zapis, korelacja rang i rysunek.
  zapisz(waznosc, "waznosc_cech_enet_vs_xgb.csv")
  #> Zapisz korelację rang.
  zapisz(attr(waznosc, "spearman"), "waznosc_cech_spearman.csv")
  #> Narysuj wykres porównania ważności.
  wykres_waznosci_porownanie(waznosc)
  #> Ważność permutacyjna XGBoost determinantów...
  importance <- ocena_permutacyjna_determinantow(panel, coords, lata_testowe = 2019:2024,
                                                 n_permutacji = 3)
  #> ...zapis...
  zapisz(importance, "xgb_permutation_importance.csv")
  #> Zapisz ważność z każdego roku.
  zapisz(attr(importance, "wyniki_roczne"), "xgb_permutation_importance_lata.csv")
  #> ...test bootstrap i zapis...
  zapisz(bootstrap_istotnosci_importance(attr(importance, "wyniki_roczne"), n_boot = 1000),
         "xgb_importance_bootstrap.csv")
  #> ...rysunek.
  wykres_waznosci_xgb(importance)
  #> Przeuczenie XGBoost...
  antyprzeuczenie <- walidacja_antyprzeuczeniowa_xgb(panel, coords, lata_testowe = 2019:2024)
  #> ...zapis.
  zapisz(antyprzeuczenie$podsumowanie, "walidacja_antyprzeuczeniowa_xgb.csv")
  #> Zapisz wyniki roczne.
  zapisz(antyprzeuczenie$foldy, "walidacja_antyprzeuczeniowa_xgb_lata.csv")
  #> 90. percentyl błędu XGBoost.
  q90_xgb <- q90_bledow_xgb(panel, coords, lata_testowe = 2019:2024, poziom = 0.90)
  #> Jeśli są współrzędne:
  if (!is.null(coords)) {
    #> autokorelacja przestrzenna błędów;
    zapisz(ocena_autokorelacji_przestrzennej(panel, coords, lata_testowe = 2019:2024, k = 8,
                                             n_permutacji = 199),
           "autokorelacja_przestrzenna_xgb.csv")
    #> XGBoost z cechami sąsiadów vs bez.
    przestrzenny <- ocena_xgb_przestrzennego(panel, coords, lata_testowe = 2019:2024, k = 8)
    #> Zapisz porównanie XGBoost z cechami sąsiadów i bez...
    zapisz(przestrzenny, "porownanie_xgb_przestrzenny.csv")
    #> ...oraz wyniki roczne.
    zapisz(attr(przestrzenny, "wyniki_roczne"), "porownanie_xgb_przestrzenny_lata.csv")
  }
  #> PORÓWNANIE 13 MODELI (z cechami sąsiadów na wszystkich 380 powiatach).
  por_ml <- porownanie_modeli_ml(panel, coords, sdm = cechy_sdm(dane$panel_all, dane$granice))
  #> Zwróć najważniejsze wyniki dla kolejnych etapów.
  list(gw = gw, benchmark = benchmark, porownanie_ml = por_ml, q90_xgb = q90_xgb)
}

# ETAP: nieliniowości i walidacja przestrzenna
#> ETAP (z main): nieliniowości (ALE i progi) i walidacja przestrzenna.
etap_nieliniowosci_i_walidacja <- function(dane) {
  #> Zwróć listę: analiza nieliniowości i walidacja przestrzenna.
  list(nieliniowosci = analiza_nieliniowosci(dane$panel, dane$coords),
       walidacja = walidacja_przestrzenna(dane$panel, dane$coords, dane$granice))
}

#> ######## CZĘŚĆ 4. PROGNOZA DO 2030 ########
#> Model główny: ELASTIC NET, czyli regresja liniowa z karą za zbyt duże
#> współczynniki. Kara chroni przed przeuczeniem i radzi sobie z cechami
#> podobnymi do siebie (np. _lag1 i _lag2). Dwa parametry:
#>   alfa: rodzaj kary (0 = ridge, 1 = lasso, pomiędzy = mieszanka);
#>   lambda: siła kary (0 = zwykła regresja, duża = współczynniki bliskie 0).
# 4. PROGNOZA ----------------------------------------------------------------

# elastic net: lata walidacji
#> FUNKCJA: które lata posłużą do wyboru alfa i lambda.
enet_lata_walidacji <- function(lata) {
  #> Unikalne lata, posortowane.
  lata <- sort(unique(lata))
  #> Ostatnie 3 lata (ENET_LATA_WALIDACJI)...
  kandydaci <- tail(lata, ENET_LATA_WALIDACJI)
  #> ...ale tylko te, przed którymi są co najmniej 2 lata do uczenia.
  kandydaci[vapply(kandydaci, function(v) sum(lata < v) >= ENET_MIN_LAT_UCZACYCH, logical(1))]
}

# elastic net: RMSE siatki lambda
#> FUNKCJA: średni błąd elastic net dla każdej lambdy przy danej alfie.
enet_rmse_siatki <- function(X, y, rok, alpha, lata_wal) {
  #> Siatka ok. 100 wartości lambda (glmnet sam ją dobiera do danych).
  siatka <- glmnet::glmnet(X, y, alpha = alpha)$lambda
  #> Dla każdego roku walidacji:
  rmse <- sapply(lata_wal, function(v) {
    #> uczenie na latach wcześniejszych, sprawdzian na tym roku;
    ucz <- rok < v; wal <- rok == v
    #> naucz model dla całej siatki lambda naraz;
    m <- glmnet::glmnet(X[ucz, , drop = FALSE], y[ucz], alpha = alpha, lambda = siatka)
    #> RMSE dla każdej lambdy (colMeans liczy średnią w każdej kolumnie = lambdzie).
    sqrt(colMeans((y[wal] - predict(m, X[wal, , drop = FALSE]))^2))
  })
  #> Zwróć siatkę i średni RMSE z lat walidacji dla każdej lambdy.
  list(lambda = siatka, rmse = rowMeans(matrix(rmse, nrow = length(siatka))))
}

# elastic net: dopasowanie
#> FUNKCJA: uczy elastic net z wyborem alfa i lambda.
enet_dopasuj <- function(train, cechy) {
  #> Cechy jako macierz, dep jako wektor.
  X <- as.matrix(train[, cechy]); y <- train$dep
  #> Lata walidacji.
  lata_wal <- enet_lata_walidacji(train$rok)
  #> Na start: "najlepszy" z nieskończonym błędem i domyślną alfą 0,5.
  najlepszy <- list(rmse = Inf, alpha = 0.5, lambda = NULL)
  #> Jeśli są lata walidacji:
  if (length(lata_wal) > 0) {
    #> dla każdej alfy z siatki (0; 0,2; 0,5; 0,8; 1):
    for (a in ENET_ALPHA) {
      #> błędy dla całej siatki lambda;
      w <- enet_rmse_siatki(X, y, train$rok, a, lata_wal)
      #> jeśli najmniejszy błąd jest lepszy od dotychczasowego...
      if (min(w$rmse) < najlepszy$rmse)
        #> ...zapamiętaj alfę i najlepszą lambdę.
        najlepszy <- list(rmse = min(w$rmse), alpha = a, lambda = w$lambda[which.min(w$rmse)])
    }
  }
  #> Naucz model końcowy na WSZYSTKICH danych uczących z wybraną alfą.
  m <- glmnet::glmnet(X, y, alpha = najlepszy$alpha)
  #> Wybrana lambda (gdy nie było walidacji: najmniejsza z siatki).
  s <- if (is.null(najlepszy$lambda)) min(m$lambda) else najlepszy$lambda
  #> Zwróć model, lambdę, alfę, cechy i lata walidacji.
  list(model = m, s = s, alpha = najlepszy$alpha, cechy = cechy, lata_walidacji = lata_wal)
}

# elastic net: prognoza
#> FUNKCJA: prognoza elastic net z wybraną lambdą (s = fit$s).
enet_przewidz <- function(fit, dane) {
  #> Prognoza z wybraną lambdą (s), jako zwykły wektor liczb.
  as.numeric(predict(fit$model, as.matrix(dane[, fit$cechy]), s = fit$s))
}

# średnia historyczna dep
#> FUNKCJA: dodaje cechę sr_dep_hist = średnia zmiana ludności powiatu
#> we WSZYSTKICH WCZEŚNIEJSZYCH latach (od 2014). To "długookresowa norma"
#> powiatu, podobna do efektu stałego w FE.
dodaj_sr_dep_hist <- function(d, panel) {
  #> Tylko lata od 2014 (wcześniej brak salda migracji do wykrycia zmian granic).
  hist <- panel %>% filter(rok >= ROK_OD_SR_DEP) %>%
    #> Posortuj i grupuj po powiecie.
    arrange(kod_powiatu, rok) %>% group_by(kod_powiatu) %>%
    #> cummean = średnia narastająca (rok 1, średnia lat 1-2, ...); lag przesuwa
    #> o rok, więc w roku t jest średnia z lat DO t-1 (bez wycieku z roku t).
    mutate(sr_dep_hist = dplyr::lag(cummean(dep))) %>% ungroup() %>%
    select(kod_powiatu, rok, sr_dep_hist)
  #> Dołącz do danych (usuń starą wersję, jeśli była)...
  d %>% select(-any_of("sr_dep_hist")) %>%
    left_join(hist, by = c("kod_powiatu", "rok")) %>%
    #> ...i usuń wiersze bez tej cechy (pierwszy rok od 2014 jej nie ma).
    filter(is.finite(sr_dep_hist))
}

# kalibracja przedziałów wg horyzontu
#> FUNKCJA: KALIBRACJA PRZEDZIAŁÓW PROGNOZY. "Udaje" prognozę w przeszłości:
#> startuje w roku T (2017, 2018, ..., 2023), prognozuje kolejne lata tak jak
#> prognozę do 2030 i porównuje z tym, co naprawdę się stało. Tak mierzymy,
#> o ile myli się prognoza na 1 rok, 2 lata, ..., 6 lat do przodu.
kalibracja_horyzontow_prognozy <- function(panel, coords, lata_startu = LATA_STARTU_KALIBRACJI,
                                           horyzont_max = 6, poziom = 0.90) {
  #> Ostatni rok danych (2024).
  rok_ostatni <- max(panel$rok)
  #> Dla każdego roku startu T:
  bledy <- bind_rows(lapply(lata_startu, function(T) {
    #> koniec = T + 6, ale nie później niż 2024;
    koniec <- min(T + horyzont_max, rok_ostatni)
    #> jeśli nie ma czego sprawdzić, pomiń;
    if (koniec <= T) return(NULL)
    #> prognoza z danych do roku T (model nie widzi nic później);
    prognoza_do_2030(panel %>% filter(rok <= T), coords, rok_koncowy = koniec,
                     model_typ = "enet")$prognoza %>%
      #> weź prognozy;
      select(kod_powiatu, rok, pred = prognoza_zmiany_ludnosci_1000) %>%
      #> dołącz prawdziwe wartości;
      inner_join(panel %>% select(kod_powiatu, rok, dep), by = c("kod_powiatu", "rok")) %>%
      #> horyzont = ile lat do przodu, błąd = prawda - prognoza.
      mutate(rok_startu = T, horyzont = rok - T, blad = dep - pred)
  }))
  #> Dla każdego horyzontu:
  kwantyle <- bledy %>% group_by(horyzont) %>%
    #> 90. percentyl błędu bezwzględnego (szerokość przedziału 90%);
    summarise(q_empiryczny = unname(quantile(abs(blad), poziom, type = 8, na.rm = TRUE)),
              #> bias (średni błąd ze znakiem: + znaczy, że prognozy były za niskie,
              #> czyli rzeczywistość była lepsza); liczba błędów; liczba lat startu;
              bias = mean(blad, na.rm = TRUE), n = n(),
              lata_startu = n_distinct(rok_startu), .groups = "drop") %>%
    #> cummax: szerokość nie może maleć z horyzontem (dłuższa prognoza nie może
    #> być pewniejsza od krótszej). Uwaga: dla długich horyzontów jest mało lat
    #> startu (dla 6 lat tylko 2017), więc te szerokości są mniej pewne.
    arrange(horyzont) %>% mutate(q90 = cummax(q_empiryczny))
  #> Zwróć kwantyle i wszystkie błędy.
  list(kwantyle = kwantyle, bledy = bledy)
}

# wrażliwość: bez cechy rok
#> FUNKCJA (analiza wrażliwości): jak zmienia się prognoza bez cechy "rok"?
#> W modelu liniowym "rok" działa jak trend czasowy przedłużany do 2030.
porownaj_prognoze_bez_roku <- function(panel, coords, prognoza_z_rokiem, q90,
                                       lata_testowe = 2019:2024) {
  #> Prognoza bez cechy rok.
  prognoza_bez <- prognoza_do_2030(panel, coords, q90 = q90, model_typ = "enet",
                                   bez_cech = "rok")$prognoza
  #> Dane prognostyczne...
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> ...ze średnią historyczną;
  d <- dodaj_sr_dep_hist(P$d, panel)
  #> cechy.
  cechy <- c(P$cechy, "sr_dep_hist")
  #> Pomocnicza: średni RMSE elastic net w walidacji kroczącej dla danych cech.
  rmse_walidacji <- function(cechy) mean(walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test)
    data.frame(rmse = rmse(test$dep, enet_przewidz(enet_dopasuj(train, cechy), test))))$rmse)
  #> Ranking ryzyka z rokiem...
  rk_z <- ranking_ryzyka_depopulacji(prognoza_z_rokiem)
  #> ...i bez roku.
  rk_b <- ranking_ryzyka_depopulacji(prognoza_bez)
  #> Zestaw rankingi.
  zg <- inner_join(rk_z %>% select(kod_powiatu, r_z = ranking_ryzyka),
                   rk_b %>% select(kod_powiatu, r_b = ranking_ryzyka), by = "kod_powiatu")
  #> Tabela porównania:
  wynik <- data.frame(
    #> nazwy wariantów;
    wariant = c("z cechą rok (główny)", "bez cechy rok"),
    #> błąd walidacji z rokiem i bez;
    rmse_walidacji_2019_2024 = c(rmse_walidacji(cechy), rmse_walidacji(setdiff(cechy, "rok"))),
    #> średnia zmiana ludności 2025-2030;
    srednia_zmiana_2025_2030_pct = c(mean(rk_z$skumulowana_zmiana_2025_2030_pct),
                                     mean(rk_b$skumulowana_zmiana_2025_2030_pct)),
    #> średnia prognoza na 2030;
    srednia_prognoza_2030 = c(mean(prognoza_z_rokiem$prognoza_zmiany_ludnosci_1000[prognoza_z_rokiem$rok == 2030]),
                              mean(prognoza_bez$prognoza_zmiany_ludnosci_1000[prognoza_bez$rok == 2030])),
    #> korelacja rang (czy kolejność powiatów się zgadza);
    korelacja_spearmana_rankingow = cor(zg$r_z, zg$r_b, method = "spearman"),
    #> ile powiatów jest w top 20 w obu wariantach.
    wspolne_w_top20 = sum(zg$r_z <= 20 & zg$r_b <= 20))
  #> Zapisz.
  zapisz(wynik, "prognoza_bez_cechy_rok.csv")
  #> Zwróć tabelę.
  wynik
}

# wrażliwość: stałe predyktory
#> FUNKCJA (analiza wrażliwości): prognoza z TRENDEM predyktorów (główna)
#> vs predyktory STAŁE na poziomie 2024.
porownaj_sciezki_predyktorow <- function(panel, coords, prognoza_trend, q90) {
  #> Prognoza ze stałymi predyktorami.
  prognoza_stale <- prognoza_do_2030(panel, coords, q90 = q90, model_typ = "enet",
                                     sciezka_predyktorow = "stale")$prognoza
  #> Rankingi obu wariantów.
  rk <- list(trend = ranking_ryzyka_depopulacji(prognoza_trend),
             stale = ranking_ryzyka_depopulacji(prognoza_stale))
  #> Zestaw je.
  zg <- inner_join(rk$trend %>% select(kod_powiatu, r_trend = ranking_ryzyka),
                   rk$stale %>% select(kod_powiatu, r_stale = ranking_ryzyka), by = "kod_powiatu")
  #> Tabela: średnia, minimalna i maksymalna zmiana ludności w każdym wariancie...
  wynik <- bind_rows(lapply(names(rk), function(w) data.frame(
    wariant = c(trend = "trend z lat 2022-2024 (główny)", stale = "stałe predyktory (poziom 2024)")[[w]],
    srednia_zmiana_2025_2030_pct = mean(rk[[w]]$skumulowana_zmiana_2025_2030_pct),
    min_zmiana_pct = min(rk[[w]]$skumulowana_zmiana_2025_2030_pct),
    max_zmiana_pct = max(rk[[w]]$skumulowana_zmiana_2025_2030_pct)))) %>%
    #> ...plus zgodność rankingów. (Wynik: ranking praktycznie identyczny.)
    mutate(korelacja_spearmana_rankingow = cor(zg$r_trend, zg$r_stale, method = "spearman"),
           wspolne_w_top20 = sum(zg$r_trend <= 20 & zg$r_stale <= 20))
  #> Zapisz tabelę...
  zapisz(wynik, "prognoza_warianty_predyktorow.csv")
  #> ...i prognozę wariantu stałego.
  zapisz(prognoza_stale, "prognoza_stale_predyktory.csv")
  #> Zwróć tabelę.
  wynik
}

# prognoza rekurencyjna do 2030
#> FUNKCJA: PROGNOZA REKURENCYJNA 2025-2030 dla każdego powiatu.
#> "Rekurencyjna": prognoza na 2025 staje się "historią" dla prognozy 2026 itd.
#> q90 = szerokość przedziału (wektor: osobno dla każdego horyzontu);
#> model_typ: elastic net (główny) albo XGBoost (porównawczy);
#> sciezka_predyktorow: jak zmieniają się cechy w przyszłości (trend albo stałe);
#> bez_cech: cechy do pominięcia (do analizy wrażliwości).
prognoza_do_2030 <- function(panel, coords = NULL, rok_koncowy = 2030,
                             q90 = NA_real_, model_typ = c("enet", "xgb"),
                             sciezka_predyktorow = c("trend", "stale"),
                             bez_cech = character(0)) {
  #> Sprawdź argumenty.
  model_typ <- match.arg(model_typ)
  #> Sprawdź argument ścieżki predyktorów (trend albo stałe).
  sciezka_predyktorow <- match.arg(sciezka_predyktorow)
  #> Dane prognostyczne...
  P <- przygotuj_dane_xgb_panel(panel, coords)
  #> ...ze średnią historyczną.
  d <- dodaj_sr_dep_hist(P$d, panel)
  #> Cechy (elastic net dostaje też średnią historyczną).
  cechy <- if (model_typ == "enet") c(P$cechy, "sr_dep_hist") else P$cechy
  #> Usuń cechy wskazane do pominięcia.
  cechy <- setdiff(cechy, bez_cech)
  #> Nazwy predyktorów.
  preds <- names(PREDYKTORY_PANEL)
  #> Ostatni rok danych.
  rok_ostatni <- max(panel$rok, na.rm = TRUE)
  #> Rok końcowy musi być późniejszy, inaczej błąd.
  if (rok_koncowy <= rok_ostatni) {
    #> Zatrzymaj z błędem: prognoza musi sięgać za ostatni rok danych.
    stop("Rok końcowy prognozy musi być późniejszy niż ostatni rok danych.")
  }

  #> Elastic net: naucz na wszystkich danych i przygotuj funkcję przewidującą...
  if (model_typ == "enet") {
    #> Naucz elastic net na wszystkich danych.
    fit <- enet_dopasuj(d, cechy)
    #> Funkcja przewidująca elastic net.
    przewidz <- function(X) enet_przewidz(fit, X)
  #> ...albo XGBoost.
  } else {
    #> Naucz XGBoost na wszystkich danych.
    fit <- xgb_dopasuj(d, cechy, cfg_prognoza())
    #> Funkcja przewidująca XGBoost.
    przewidz <- function(X) xgb_przewidz(fit, X, cechy)
  }

  #> Zakres każdego predyktora w danych historycznych (min, max).
  zakres <- lapply(setNames(preds, preds), function(nm)
    range(panel[[nm]], na.rm = TRUE))
  #> Funkcja przycinająca: przyszłe wartości cech nie mogą wyjść poza zakres
  #> historyczny (np. bezrobocie nie spadnie poniżej najniższego w historii).
  przytnij <- function(df) {
    #> Dla każdego predyktora: nie mniej niż minimum i nie więcej niż maksimum.
    for (nm in preds) df[[nm]] <- pmin(pmax(df[[nm]], zakres[[nm]][1]),
                                       zakres[[nm]][2])
    #> Zwróć przycięte dane.
    df
  }

  #> Cechy stałe (odległość).
  statyczne <- cechy_statyczne(panel)
  #> STAN "t": dane z ostatniego roku (2024) dla każdego powiatu.
  stan_t <- panel %>%
    filter(rok == rok_ostatni) %>%
    select(kod_powiatu, klasa, dep, all_of(preds), all_of(statyczne))
  #> STAN "t-1": dane z przedostatniego roku (2023), w tej samej kolejności.
  stan_t1 <- stan_t %>% select(kod_powiatu) %>%
    left_join(panel %>% filter(rok == rok_ostatni - 1) %>%
                select(kod_powiatu, dep, all_of(preds)), by = "kod_powiatu")
  #> Suma i liczba lat dep od 2014 (do aktualizowania średniej historycznej).
  hist_dep <- panel %>% filter(rok >= ROK_OD_SR_DEP, is.finite(dep)) %>% group_by(kod_powiatu) %>%
    summarise(suma = sum(dep), n = n(), .groups = "drop")
  #> W kolejności powiatów ze stanu t.
  hist_dep <- stan_t %>% select(kod_powiatu) %>% left_join(hist_dep, by = "kod_powiatu")

  #> TRENDY cech: dla każdego powiatu i cechy nachylenie prostej z lat 2022-2024
  #> (o ile cecha rośnie rocznie):
  trendy <- panel %>%
    filter(rok >= rok_ostatni - 2) %>%
    group_by(kod_powiatu) %>%
    summarise(across(all_of(preds), ~ {
      #> wartości dostępne;
      ok <- is.finite(.x)
      #> jeśli są co najmniej 2: współczynnik kierunkowy regresji cechy na roku,
      #> w przeciwnym razie 0 (brak zmiany).
      if (sum(ok) >= 2) unname(coef(lm(.x[ok] ~ rok[ok]))[2]) else 0
    }, .names = "{.col}_trend"), .groups = "drop")
  #> W kolejności powiatów.
  trendy <- stan_t %>% select(kod_powiatu) %>% left_join(trendy, by = "kod_powiatu")

  #> Współrzędne powiatów (albo zera).
  xy <- if (!is.null(coords)) {
    #> Kody powiatów w kolejności stanu t, z dołączonymi x i y...
    stan_t %>% select(kod_powiatu) %>%
      left_join(coords %>% select(kod, x, y), by = c("kod_powiatu" = "kod"))
  #> ...albo zera, gdy brak współrzędnych.
  } else data.frame(kod_powiatu = stan_t$kod_powiatu, x = 0, y = 0)

  #> Pusta lista na wyniki.
  wyniki <- list()
  #> PĘTLA PO LATACH 2025, 2026, ..., 2030:
  for (rok in seq.int(rok_ostatni + 1, rok_koncowy)) {
    #> dane wejściowe modelu: rok, położenie,
    X <- data.frame(rok = rok, x = xy$x, y = xy$y,
                    #> historia zmian ludności (zeszły rok i dwa lata temu),
                    dep_lag1 = stan_t$dep, dep_lag2 = stan_t1$dep,
                    #> średnia historyczna;
                    sr_dep_hist = hist_dep$suma / hist_dep$n)
    #> cechy stałe;
    for (nm in statyczne) X[[nm]] <- stan_t[[nm]]
    #> każdy predyktor: wartość z zeszłego roku (_lag1) i sprzed 2 lat (_lag2).
    for (nm in preds) {
      #> Predyktor z zeszłego roku.
      X[[paste0(nm, "_lag1")]] <- stan_t[[nm]]
      #> Predyktor sprzed dwóch lat.
      X[[paste0(nm, "_lag2")]] <- stan_t1[[nm]]
    }
    #> PROGNOZA na ten rok.
    pred <- przewidz(X)
    #> Horyzont: który to rok prognozy (1 dla 2025, ..., 6 dla 2030).
    h <- rok - rok_ostatni
    #> Szerokość przedziału: z kalibracji dla tego horyzontu (jeśli podano wektor),
    #> w przeciwnym razie stara metoda q90 * pierwiastek(h).
    szer <- if (length(q90) > 1) q90[min(h, length(q90))] else q90 * sqrt(h)
    #> Zapisz: powiat, rok, klasa, prognoza, dolna i górna granica przedziału 90%.
    wyniki[[length(wyniki) + 1L]] <- data.frame(
      kod_powiatu = stan_t$kod_powiatu, rok = rok, klasa = stan_t$klasa,
      prognoza_zmiany_ludnosci_1000 = pred,
      prognoza_dolna_90 = pred - szer,
      prognoza_gorna_90 = pred + szer)
    #> PRZESUNIĘCIE O ROK: "zeszły rok" staje się "dwa lata temu"...
    stan_t1 <- stan_t
    #> ...a prognoza staje się "zeszłym rokiem" (stąd: rekurencja);
    stan_t$dep <- pred
    #> średnia historyczna uwzględnia prognozę.
    hist_dep$suma <- hist_dep$suma + pred
    #> Liczba lat w średniej historycznej rośnie o 1.
    hist_dep$n <- hist_dep$n + 1
    #> Jeśli wariant z trendem:
    #> (W wariancie "stałe" cechy zostają na poziomie 2024.)
    if (sciezka_predyktorow == "trend") {
      #> każda cecha rośnie o swój roczny trend...
      for (nm in preds) stan_t[[nm]] <- stan_t[[nm]] + trendy[[paste0(nm, "_trend")]]
      #> ...ale w granicach zakresu historycznego.
      stan_t <- przytnij(stan_t)
    }
  }
  #> Zwróć prognozy, model i jego typ.
  list(prognoza = bind_rows(wyniki), model = fit, model_typ = model_typ)
}

# ranking ryzyka
#> FUNKCJA: RANKING RYZYKA DEPOPULACJI powiatów.
ranking_ryzyka_depopulacji <- function(prognoza) {
  #> Wymagane kolumny...
  wymagane <- c(
    "kod_powiatu", "klasa", "rok",
    "prognoza_zmiany_ludnosci_1000",
    "prognoza_dolna_90", "prognoza_gorna_90"
  )
  #> ...jeśli brakuje, błąd;
  brakujace <- setdiff(wymagane, names(prognoza))
  #> Jeśli brakuje kolumn...
  if (length(brakujace) > 0) {
    #> ...zatrzymaj z błędem.
    stop("Brak kolumn do rankingu ryzyka: ",
         paste(brakujace, collapse = ", "))
  }
  #> jeśli brak prognoz, błąd.
  if (nrow(prognoza) == 0) {
    #> Zatrzymaj z błędem.
    stop("Brak prognoz do utworzenia rankingu ryzyka.")
  }

  #> Dla każdego powiatu:
  prognoza %>%
    group_by(kod_powiatu, klasa) %>%
    summarise(
      #> ŁĄCZNA zmiana ludności 2025-2030 w %: mnożymy roczne zmiany, np.
      #> (1 - 7/1000) * (1 - 8/1000) * ... - 1. Mnożenie, a nie suma, bo każdy
      #> rok liczy się od już mniejszej liczby ludności;
      skumulowana_zmiana_2025_2030_pct =
        100 * (prod(1 + prognoza_zmiany_ludnosci_1000 / 1000) - 1),
      #> średnia roczna prognoza;
      prognoza_srednia_2025_2030 =
        mean(prognoza_zmiany_ludnosci_1000, na.rm = TRUE),
      #> prognoza i granice przedziału na 2030;
      prognoza_2030 = prognoza_zmiany_ludnosci_1000[rok == max(rok)][1],
      dolna_granica_90_2030 = prognoza_dolna_90[rok == max(rok)][1],
      gorna_granica_90_2030 = prognoza_gorna_90[rok == max(rok)][1],
      #> w ilu latach przewidziano spadek;
      lata_z_prognoza_ujemna =
        sum(prognoza_zmiany_ludnosci_1000 < 0, na.rm = TRUE),
      #> najgorszy rok.
      najgorsza_prognoza =
        min(prognoza_zmiany_ludnosci_1000, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    #> Sortuj od największego spadku...
    arrange(skumulowana_zmiana_2025_2030_pct) %>%
    #> ...i nadaj miejsce w rankingu (1 = największe ryzyko).
    mutate(ranking_ryzyka = row_number())
}

# porównanie klas (380 powiatów)
#> FUNKCJA: porównanie trzech klas (peryferie, półperyferie, rdzeń) na
#> wszystkich 380 powiatach: trend, modele FE, trafność modeli i prognoza.
porownanie_klas <- function(panel_all, coords, granice) {
  #> Trend: dla każdego roku i klasy...
  trend <- panel_all %>%
    group_by(rok, klasa) %>%
    #> ...mediana zmiany ludności i odsetek powiatów ze spadkiem.
    summarise(mediana_dep = median(dep, na.rm = TRUE),
              udzial_spadkow = mean(dep < 0, na.rm = TRUE),
              .groups = "drop")
  #> Zapisz.
  zapisz(trend, "klasy_trend.csv")
  #> Wykres: rok na osi x, mediana na osi y, kolor = klasa;
  p <- ggplot(trend, aes(rok, mediana_dep, colour = klasa)) +
    #> przerywana linia zera;
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    #> linie i punkty;
    geom_line(linewidth = 1.1) + geom_point() +
    #> kolory i nazwy klas ze stałych z części 0;
    scale_colour_manual(values = KOLORY_KLAS, labels = NAZWY_KLAS, name = NULL) +
    #> tytuł i opisy osi;
    labs(title = "Mediana rocznej zmiany ludności według klasy peryferyjności",
         x = NULL, y = "zmiana ludności / 1000 mieszk.") +
    #> styl, legenda na dole.
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  #> Zapisz PNG.
  ggsave(file.path(OUT, "rys_klasy_trend.png"), p, width = 9, height = 4.8, dpi = 150)

  #> Dane do regresji dla wszystkich powiatów...
  m <- przygotuj_macierz(panel_all)
  #> ...z dołączoną klasą.
  m$d$klasa <- panel_all$klasa[match(m$d$kod_powiatu, panel_all$kod_powiatu)]
  #> Prawa strona równania.
  rhs <- paste(m$zpreds, collapse = " + ")
  #> Model FE osobno dla każdej klasy (czy czynniki działają inaczej w rdzeniu
  #> i na peryferiach?):
  fe_klasy <- bind_rows(lapply(levels(m$d$klasa), function(k) {
    #> FE dwukierunkowy na powiatach danej klasy;
    mod <- feols(as.formula(paste("dep ~", rhs, "| kod_powiatu + rok")),
                 data = m$d[m$d$klasa == k, ], cluster = ~kod_powiatu)
    #> tabela: klasa, zmienna, beta, SE, p, R2 within, liczba obserwacji.
    data.frame(klasa = k, zmienna = sub("_z$", "", names(coef(mod))),
               beta = unname(coef(mod)), se = unname(se(mod)),
               p = unname(pvalue(mod)), r2_within = r2(mod, "wr2"),
               n = nobs(mod))
  }))
  #> Zapisz.
  zapisz(fe_klasy, "klasy_fe_wspolczynniki.csv")

  #> Dane prognostyczne wszystkich powiatów...
  P <- przygotuj_dane_xgb_panel(panel_all, coords)
  #> ...ze średnią historyczną;
  d_k <- dodaj_sr_dep_hist(P$d, panel_all)
  #> cechy elastic net.
  cechy_en <- c(P$cechy, "sr_dep_hist")
  #> Walidacja krocząca 2019-2024 (tu pętla lapply zamiast walidacja_kroczaca):
  bledy <- bind_rows(lapply(2019:2024, function(rok_test) {
    #> dane uczące i testowe;
    train <- d_k %>% filter(rok < rok_test)
    test <- d_k %>% filter(rok == rok_test)
    #> prognozy czterech modeli dla każdego powiatu.
    data.frame(kod_powiatu = test$kod_powiatu, rok = rok_test,
               klasa = test$klasa, dep = test$dep,
               `XGBoost` = predykcja_xgb(train, test, P$cechy),
               `Elastic net` = enet_przewidz(enet_dopasuj(train, cechy_en), test),
               `FE panelowy` = predykcja_fe(train, test, P$cechy),
               `poprzedni rok` = test$dep_lag1, check.names = FALSE)
  }))
  #> Ocena: układ długi (model w kolumnie)...
  ocena <- bledy %>%
    pivot_longer(c(`XGBoost`, `Elastic net`, `FE panelowy`, `poprzedni rok`),
                 names_to = "model", values_to = "pred") %>%
    #> ...RMSE i MAE każdego modelu w każdej klasie.
    group_by(klasa, model) %>%
    summarise(rmse = rmse(dep, pred), mae = mae(dep, pred), n = n(),
              .groups = "drop") %>%
    arrange(klasa, rmse)
  #> Zapisz.
  zapisz(ocena, "klasy_ocena_modeli.csv")

  #> RMSE XGBoost i elastic net na wszystkich powiatach.
  rmse_xgb <- rmse(bledy$dep, bledy$XGBoost)
  #> RMSE elastic net.
  rmse_en <- rmse(bledy$dep, bledy$`Elastic net`)
  #> Do prognozy 380 powiatów wybierz lepszy z nich.
  typ_all <- if (rmse_en <= rmse_xgb) "enet" else "xgb"
  #> Nazwa wybranego modelu (do opisów).
  kol <- if (typ_all == "enet") "Elastic net" else "XGBoost"
  #> 90. percentyl błędu wybranego modelu (szerokość przedziału).
  q90 <- unname(quantile(abs(bledy$dep - bledy[[kol]]), 0.9, type = 8))
  #> Prognoza 2025-2030 dla wszystkich 380 powiatów.
  prog <- prognoza_do_2030(panel_all, coords, q90 = q90, model_typ = typ_all)$prognoza
  #> Komunikat, który model wybrano.
  message(sprintf("Prognoza 380 powiatów: %s (RMSE XGBoost %.3f, elastic net %.3f)",
                  kol, rmse_xgb, rmse_en))
  #> Ranking z nazwami.
  rank_all <- dolacz_nazwy_powiatow(ranking_ryzyka_depopulacji(prog))
  #> Zapisz.
  zapisz(rank_all, "prognoza_wszystkie_powiaty_2030.csv")
  #> Podsumowanie prognozy według klas:
  podsum <- rank_all %>%
    group_by(klasa) %>%
    #> liczba powiatów, średnia i mediana zmiany 2025-2030, odsetek z ubytkiem
    #> ponad 5%, odsetek ze wzrostem. (Wynik: peryferie ok. -5%, rdzeń ok. -3,5%.)
    summarise(powiaty = n(),
              srednia_zmiana_2025_2030_pct = mean(skumulowana_zmiana_2025_2030_pct),
              mediana_zmiana_2025_2030_pct = median(skumulowana_zmiana_2025_2030_pct),
              odsetek_ubytek_ponad_5pct = mean(skumulowana_zmiana_2025_2030_pct < -5),
              odsetek_wzrost = mean(skumulowana_zmiana_2025_2030_pct > 0),
              .groups = "drop")
  #> Zapisz.
  zapisz(podsum, "klasy_prognoza_podsumowanie.csv")

  #> MAPA prognozy dla całej Polski: dołącz prognozę do granic.
  g <- merge(granice, rank_all %>% select(kod_powiatu, skumulowana_zmiana_2025_2030_pct),
             by = "kod_powiatu", all.x = TRUE)
  #> Największa wartość bezwzględna (żeby skala kolorów była symetryczna wokół 0).
  lim <- max(abs(g$skumulowana_zmiana_2025_2030_pct), na.rm = TRUE)
  #> Mapa:
  pm <- ggplot(g) +
    #> wypełnienie = zmiana ludności;
    geom_sf(aes(fill = skumulowana_zmiana_2025_2030_pct), colour = "white",
            linewidth = 0.1) +
    #> paleta czerwono-niebieska: czerwony = ubytek, niebieski = wzrost;
    scale_fill_distiller(palette = "RdBu", direction = 1, limits = c(-lim, lim),
                         na.value = "grey85",
                         name = "Zmiana\nludności\n2025–2030\n[%]") +
    #> tytuł i podtytuł;
    labs(title = "Mapa przyszłości: prognoza zmiany ludności do 2030 – wszystkie powiaty",
         subtitle = paste0(kol, " uczony na 380 powiatach; czerwony = ubytek, niebieski = wzrost")) +
    #> bez osi;
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))
  #> zapisz PNG.
  ggsave(file.path(OUT, "mapa_prognoza_2030_polska.png"), pm,
         width = 8.5, height = 6.5, dpi = 200)

  #> Zwróć wszystkie wyniki.
  list(trend = trend, fe = fe_klasy, ocena = ocena, podsumowanie = podsum, model = kol,
       prognoza = rank_all)
}

# typologia rozwoju
#> FUNKCJA: TYPOLOGIA ROZWOJU: łączy dwa wymiary:
#> (1) czy prognozowany spadek ludności jest szybszy niż mediana;
#> (2) czy pozycja gospodarcza powiatu poprawiała się w latach 2014-2024.
typologia_rozwoju <- function(panel_all, prognoza_all, granice) {
  #> Standaryzacja.
  z <- function(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
  #> Pozycja względna: w każdym roku standaryzujemy wśród wszystkich powiatów:
  rel <- panel_all %>%
    filter(rok >= 2014) %>%
    group_by(rok) %>%
    #> płace, dochody (w logarytmie), firmy...
    mutate(z_place = z(wage_rel), z_dochody = z(log(doch_wlasne_pc)),
           #> ...i bezrobocie z minusem (mniejsze bezrobocie = lepiej).
           z_firmy = z(podmioty_1000), z_bezrob = -z(bezrobocie_rejestrowane)) %>%
    ungroup()
  #> Pomocnicza: nachylenie prostej (trend roczny), jeśli są co najmniej 4 lata.
  nachylenie <- function(y, t) {
    #> Dostępne lata.
    ok <- is.finite(y)
    #> Za mało lat: NA, w przeciwnym razie nachylenie regresji na roku.
    if (sum(ok) < 4) NA_real_ else unname(coef(lm(y[ok] ~ t[ok]))[2])
  }
  #> Dla każdego powiatu trend każdego z czterech wskaźników...
  trend <- rel %>% group_by(kod_powiatu, klasa) %>%
    summarise(across(c(z_place, z_dochody, z_firmy, z_bezrob),
                     ~ nachylenie(.x, rok), .names = "tr_{.col}"),
              .groups = "drop") %>%
    #> ...i ich średnia: trend gospodarczy (> 0 = poprawa pozycji).
    mutate(trend_gospodarczy = rowMeans(across(starts_with("tr_")), na.rm = TRUE))
  #> Dołącz prognozę zmiany ludności i nazwę powiatu.
  typ <- trend %>%
    inner_join(prognoza_all %>% select(kod_powiatu, nazwa_powiatu,
                                       skumulowana_zmiana_2025_2030_pct),
               by = "kod_powiatu") %>%
    #> Klasyfikacja:
    mutate(
      #> mediana prognozowanej zmiany;
      mediana_dep = median(skumulowana_zmiana_2025_2030_pct),
      #> szybka depopulacja = gorzej niż mediana;
      szybka_depop = skumulowana_zmiana_2025_2030_pct < mediana_dep,
      #> poprawa = trend gospodarczy dodatni;
      poprawa = trend_gospodarczy > 0,
      #> cztery typy:
      typ = case_when(
        #> szybki spadek i brak poprawy: spirala marginalizacji;
        szybka_depop & !poprawa ~ "spirala marginalizacji",
        #> szybki spadek, ale poprawa gospodarki: kurczenie z poprawą;
        szybka_depop & poprawa ~ "kurczenie z poprawą gospodarczą",
        #> wolniejszy spadek, brak poprawy: ryzyko stagnacji;
        !szybka_depop & !poprawa ~ "ryzyko stagnacji",
        #> wolniejszy spadek i poprawa: potencjał rozwojowy.
        TRUE ~ "potencjał rozwojowy"),
      #> Ustal kolejność typów (do legendy).
      typ = factor(typ, levels = c("spirala marginalizacji", "ryzyko stagnacji",
                                   "kurczenie z poprawą gospodarczą",
                                   "potencjał rozwojowy")))
  #> Zapisz.
  zapisz(typ, "typologia_rozwoju.csv")
  #> Liczba i odsetek każdego typu w każdej klasie.
  tab <- typ %>% count(klasa, typ) %>% group_by(klasa) %>%
    mutate(udzial = n / sum(n)) %>% ungroup()
  #> Zapisz.
  zapisz(tab, "typologia_rozwoju_klasy.csv")

  #> MAPA typologii: dołącz typy do granic;
  g <- merge(granice, typ %>% select(kod_powiatu, typ), by = "kod_powiatu", all.x = TRUE)
  #> Mapa typologii:
  p <- ggplot(g) +
    #> kolory typów (od czerwonego do niebieskiego);
    geom_sf(aes(fill = typ), colour = "white", linewidth = 0.1) +
    scale_fill_manual(values = c(`spirala marginalizacji` = "#b2182b",
                                 `ryzyko stagnacji` = "#f4a582",
                                 `kurczenie z poprawą gospodarczą` = "#92c5de",
                                 `potencjał rozwojowy` = "#2166ac"),
                      na.value = "grey85", name = NULL, drop = FALSE) +
    #> tytuł;
    labs(title = "Typologia trajektorii rozwoju powiatów",
         subtitle = "Prognoza depopulacji 2025–2030 (vs mediana kraju) × trend pozycji gospodarczej 2014–2024") +
    #> bez osi;
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))
  #> zapisz PNG.
  ggsave(file.path(OUT, "mapa_typologia_rozwoju.png"), p, width = 9.8, height = 6.5, dpi = 200)
  #> Zwróć typy i tabelę.
  list(typ = typ, tab = tab)
}

# prognoza: elastic net vs XGBoost
#> FUNKCJA: porównuje prognozę elastic net (główną) z prognozą XGBoost.
porownaj_prognozy_modeli <- function(prognoza, prognoza_xgb, q90_enet, q90_xgb) {
  #> Ranking elastic net...
  rk_en <- ranking_ryzyka_depopulacji(prognoza)
  #> ...i XGBoost.
  rk_xg <- ranking_ryzyka_depopulacji(prognoza_xgb)
  #> Zestaw je.
  zg <- inner_join(rk_en %>% select(kod_powiatu, en = skumulowana_zmiana_2025_2030_pct,
                                    r_en = ranking_ryzyka),
                   rk_xg %>% select(kod_powiatu, xg = skumulowana_zmiana_2025_2030_pct,
                                    r_xg = ranking_ryzyka), by = "kod_powiatu")
  #> Tabela:
  data.frame(
    model = c("Elastic net (główna)", "XGBoost (porównawcza)"),
    #> szerokość przedziału (q90) każdego modelu;
    q90 = c(q90_enet, q90_xgb),
    #> średnia, min i max zmiana ludności 2025-2030;
    srednia_zmiana_2025_2030_pct = c(mean(zg$en), mean(zg$xg)),
    min_zmiana_pct = c(min(zg$en), min(zg$xg)),
    max_zmiana_pct = c(max(zg$en), max(zg$xg)),
    #> najniższa prognoza roczna;
    najnizsza_prognoza_roczna = c(min(prognoza$prognoza_zmiany_ludnosci_1000),
                                  min(prognoza_xgb$prognoza_zmiany_ludnosci_1000)),
    #> zgodność rankingów (Spearman) i liczba wspólnych powiatów w top 20.
    korelacja_spearmana_rankingow = cor(zg$r_en, zg$r_xg, method = "spearman"),
    wspolne_w_top20 = sum(zg$r_en <= 20 & zg$r_xg <= 20))
}

# ETAP: prognoza
#> ETAP (z main): PROGNOZA.
etap_prognoza <- function(dane, ml) {
  #> Skróty.
  panel <- dane$panel; coords <- dane$coords
  #> Prognozy wszystkich modeli z porównania 13 modeli.
  pred_ml <- attr(ml$porownanie_ml, "predykcje")
  #> 90. percentyl błędu elastic net w walidacji kroczącej (do porównania).
  q90_enet <- unname(quantile(
    abs(pred_ml$dep - pred_ml$pred)[pred_ml$model == "Elastic net"], 0.9, type = 8))
  #> Kalibracja przedziałów według horyzontu...
  kal <- kalibracja_horyzontow_prognozy(panel, coords)
  #> ...zapis kwantyli...
  zapisz(kal$kwantyle, "kalibracja_horyzontow_prognozy.csv")
  #> ...i błędów.
  zapisz(kal$bledy, "bledy_horyzontow_prognozy.csv")
  #> PROGNOZA GŁÓWNA: elastic net, 2025-2030, przedziały z kalibracji.
  prognoza <- prognoza_do_2030(panel, coords, rok_koncowy = 2030,
                               q90 = kal$kwantyle$q90, model_typ = "enet")$prognoza
  #> Zapisz.
  zapisz(prognoza, "prognoza_do_2030.csv")
  #> Prognoza porównawcza XGBoost...
  prognoza_xgb <- prognoza_do_2030(panel, coords, rok_koncowy = 2030,
                                   q90 = ml$q90_xgb, model_typ = "xgb")$prognoza
  #> ...zapis...
  zapisz(prognoza_xgb, "prognoza_xgb_porownawcza.csv")
  #> ...i porównanie obu.
  zapisz(porownaj_prognozy_modeli(prognoza, prognoza_xgb, q90_enet, ml$q90_xgb),
         "prognoza_porownanie_modeli.csv")
  #> Ranking ryzyka z nazwami powiatów.
  ranking <- dolacz_nazwy_powiatow(ranking_ryzyka_depopulacji(prognoza))
  #> Zapisz pełny ranking...
  zapisz(ranking, "ranking_ryzyka_depopulacji_2030.csv")
  #> ...i top 20.
  zapisz(head(ranking, 20), "top20_ryzyka_depopulacji_2030.csv")
  #> Wykres top 20 (część 6).
  wykres_top_ryzyka(ranking)
  #> Analiza wrażliwości: stałe predyktory.
  porownaj_sciezki_predyktorow(panel, coords, prognoza, kal$kwantyle$q90)
  #> Analiza wrażliwości: bez cechy rok.
  porownaj_prognoze_bez_roku(panel, coords, prognoza, kal$kwantyle$q90)
  #> Zwróć prognozę i ranking.
  list(prognoza = prognoza, ranking = ranking)
}

# ETAP: porównanie klas
#> ETAP (z main): porównanie klas.
etap_porownanie_klas <- function(dane) {
  #> Wywołaj porównanie klas.
  porownanie_klas(dane$panel_all, dane$coords, dane$granice)
}

# ETAP: typologia
#> ETAP (z main): typologia (korzysta z prognozy 380 powiatów).
etap_typologia <- function(dane, klasy) {
  #> Wywołaj typologię.
  typologia_rozwoju(dane$panel_all, klasy$prognoza, dane$granice)
}

#> ######## CZĘŚĆ 5. SCENARIUSZE INTERWENCJI ########
#> Pytanie: o ile zmieniłaby się prognoza odpływu, gdyby poprawić wybrane
#> cechy powiatów? To SYMULACJA na modelu predykcyjnym, a nie dowód
#> przyczynowy: model zna współwystępowanie, a nie mechanizm.
#> Liczona na modelu DETERMINANTÓW (bez historii), bo model prognostyczny
#> opiera się głównie na historii i prawie nie reaguje na zmianę cech.
# 5. SCENARIUSZE -------------------------------------------------------------

# scenariusze
#> Lista scenariuszy. Każdy to funkcja, która zmienia dane powiatów:
SCENARIUSZE <- list(
  #> lekarzy o 20% więcej;
  `lekarze +20%` = function(df) mutate(df, lekarze_10tys = lekarze_10tys * 1.2),
  #> bezrobocie niższe o 2 punkty procentowe (nie poniżej 0);
  `bezrobocie -2 pp` = function(df) mutate(df, bezrobocie_rejestrowane =
                                             pmax(bezrobocie_rejestrowane - 2, 0)),
  #> udział inwestycji wyższy o 5 pp (0,05, bo zmienna to ułamek);
  `inwestycje +5 pp` = function(df) mutate(df, udzial_wyd_inwest =
                                             udzial_wyd_inwest + 0.05),
  #> kanalizacja wyższa o 10 pp (nie powyżej 100%);
  `kanalizacja +10 pp` = function(df) mutate(df, kanalizacja_pct =
                                               pmin(kanalizacja_pct + 10, 100)),
  #> odległość do miasta wojewódzkiego krótsza o 20% (przybliżenie lepszego
  #> dojazdu, np. drogi ekspresowej);
  `dostępność: odległość −20%` = function(df) {
    if ("odl_stolica_km" %in% names(df)) df$odl_stolica_km <- df$odl_stolica_km * 0.8
    df
  },
  #> pakiet łączny: wszystkie powyższe naraz.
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
#> FUNKCJA: liczy efekt każdego scenariusza dla każdego powiatu.
#> typ: model, na którym liczymy (domyślnie hybryda elastic net + progi).
analiza_scenariuszy <- function(panel, coords, typ = c("enet_progi", "xgb", "enet")) {
  #> Sprawdź typ.
  typ <- match.arg(typ)
  #> Dane determinantów.
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> Predyktory.
  preds <- names(PREDYKTORY_PANEL)
  #> Naucz model na wszystkich danych.
  przewidz <- dopasuj_det(P$d, P$cechy, typ)
  #> Ostatni rok (2024).
  rok_ostatni <- max(panel$rok)
  #> Stan w 2024: cechy powiatów, odległość i współrzędne.
  stan_t <- panel %>% filter(rok == rok_ostatni) %>%
    select(kod_powiatu, all_of(preds), all_of(cechy_statyczne(panel))) %>%
    left_join(coords %>% select(kod, x, y), by = c("kod_powiatu" = "kod"))
  #> Stan w 2023.
  stan_t1 <- stan_t %>% select(kod_powiatu) %>%
    left_join(panel %>% filter(rok == rok_ostatni - 1) %>%
                select(kod_powiatu, all_of(preds)), by = "kod_powiatu")

  #> Zakres historyczny cech (do przycinania).
  zakres <- lapply(setNames(preds, preds), function(nm)
    range(panel[[nm]], na.rm = TRUE))
  #> Funkcja: prognoza na 2025 dla podanych stanów 2024 i 2023:
  predykcja <- function(s_t, s_t1) {
    #> rok i położenie;
    X <- data.frame(rok = rok_ostatni + 1, x = stan_t$x, y = stan_t$y)
    #> cechy stałe (np. zmieniona odległość w scenariuszu dostępności);
    for (nm in cechy_statyczne(s_t)) X[[nm]] <- s_t[[nm]]
    #> cechy _lag1 i _lag2, przycięte do zakresu historycznego;
    for (nm in preds) {
      #> Predyktor z zeszłego roku (przycięty do zakresu).
      X[[paste0(nm, "_lag1")]] <- pmin(pmax(s_t[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
      #> Predyktor sprzed dwóch lat (przycięty do zakresu).
      X[[paste0(nm, "_lag2")]] <- pmin(pmax(s_t1[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
    }
    #> prognoza.
    przewidz(X)
  }
  #> Prognoza BAZOWA (bez zmian).
  baza <- predykcja(stan_t, stan_t1)
  #> Dla każdego scenariusza:
  per_powiat <- bind_rows(lapply(names(SCENARIUSZE), function(nazwa) {
    #> jego funkcja;
    f <- SCENARIUSZE[[nazwa]]
    #> prognoza po zmianie cech w latach 2023 i 2024 (trwała zmiana poziomu);
    data.frame(kod_powiatu = stan_t$kod_powiatu, scenariusz = nazwa,
               model = MODELE_DET[[typ]], prognoza_bazowa = baza,
               prognoza_scenariusz = predykcja(f(stan_t), f(stan_t1))) %>%
      #> EFEKT = prognoza w scenariuszu minus bazowa (w promilach rocznie).
      mutate(efekt_1000 = prognoza_scenariusz - prognoza_bazowa)
  #> Usuń powiaty z brakami.
  })) %>% filter(is.finite(efekt_1000))
  #> Podsumowanie każdego scenariusza:
  podsumowanie <- per_powiat %>%
    group_by(scenariusz, model) %>%
    summarise(
      #> średni efekt, mediana, minimum, maksimum,
      sredni_efekt_1000_rocznie = mean(efekt_1000),
      mediana_efektu = median(efekt_1000),
      min_efekt = min(efekt_1000),
      max_efekt = max(efekt_1000),
      #> odsetek powiatów z wyraźną poprawą (> 0,05 promila).
      odsetek_powiatow_z_poprawa = mean(efekt_1000 > 0.05),
      .groups = "drop"
    ) %>%
    #> Od największego efektu.
    arrange(desc(sredni_efekt_1000_rocznie))
  #> Dane do INTERAKTYWNEGO SYMULATORA w raporcie (tylko dla hybrydy, bo model
  #> liniowy da się dokładnie przeliczyć w przeglądarce):
  symulator <- NULL
  #> Jeśli model to hybryda:
  if (typ == "enet_progi") {
    #> model;
    fit <- attr(przewidz, "fit")
    #> jego współczynniki;
    b <- as.matrix(coef(fit$model, s = fit$s))
    #> ludność 2024;
    ludnosc <- panel %>% filter(rok == rok_ostatni) %>% select(kod_powiatu, ludnosc)
    #> lista: rok prognozy, wyraz wolny, współczynniki, progi, zakresy cech,
    symulator <- list(
      rok = rok_ostatni + 1,
      wyraz_wolny = unname(b[1, 1]),
      wspolczynniki = as.list(setNames(b[-1, 1], rownames(b)[-1])),
      progi = attr(przewidz, "progi") %>% select(cecha, prog),
      zakres = lapply(zakres, as.numeric),
      #> dane powiatów (2024 i 2023) z prognozą bazową.
      powiaty = stan_t %>% left_join(ludnosc, by = "kod_powiatu") %>%
        mutate(kod_powiatu = as.character(kod_powiatu), prognoza_bazowa = baza),
      powiaty_t1 = stan_t1 %>% mutate(kod_powiatu = as.character(kod_powiatu)))
  }
  #> Zwróć efekty, podsumowanie i dane symulatora.
  list(per_powiat = per_powiat, podsumowanie = podsumowanie, symulator = symulator)
}

# scenariusze dodatkowe
#> Dodatkowe scenariusze (tylko do testu istotności):
SCENARIUSZE_DODATKOWE <- list(
  #> płace +10 pp względem średniej krajowej;
  `płace +10 pp` = function(df) mutate(df, wage_rel = wage_rel + 10),
  #> firm o 30% więcej;
  `firmy +30%` = function(df) mutate(df, podmioty_1000 = podmioty_1000 * 1.3),
  #> dochody własne +50%;
  `dochody własne +50%` = function(df) mutate(df, doch_wlasne_pc = doch_wlasne_pc * 1.5),
  #> pakiet bez dostępności transportowej.
  `pakiet bez dostępności` = function(df) mutate(df,
    lekarze_10tys = lekarze_10tys * 1.2,
    bezrobocie_rejestrowane = pmax(bezrobocie_rejestrowane - 2, 0),
    udzial_wyd_inwest = udzial_wyd_inwest + 0.05,
    kanalizacja_pct = pmin(kanalizacja_pct + 10, 100))
)

# bootstrap scenariuszy
#> FUNKCJA: CZY EFEKTY SCENARIUSZY SĄ ISTOTNE? Bootstrap blokowy po powiatach:
#> losujemy powiaty ze zwracaniem (każdy z całą historią), uczymy model od
#> nowa i liczymy efekty; powtarzamy B razy. progi_stale = TRUE: progi
#> ustalone raz; FALSE: szukane od nowa w każdym losowaniu (ostrzej, bo
#> uwzględnia też niepewność samych progów).
bootstrap_scenariuszy <- function(panel, coords, B = 500, progi_stale = TRUE, seed = 1) {
  #> Dane determinantów.
  P <- przygotuj_dane_xgb_determinanty(panel, coords)
  #> Predyktory.
  preds <- names(PREDYKTORY_PANEL)
  #> Ostatni rok.
  rok_ostatni <- max(panel$rok)
  #> Stan 2024...
  stan_t <- panel %>% filter(rok == rok_ostatni) %>%
    select(kod_powiatu, all_of(preds), all_of(cechy_statyczne(panel))) %>%
    left_join(coords %>% select(kod, x, y), by = c("kod_powiatu" = "kod"))
  #> ...i 2023.
  stan_t1 <- stan_t %>% select(kod_powiatu) %>%
    left_join(panel %>% filter(rok == rok_ostatni - 1) %>%
                select(kod_powiatu, all_of(preds)), by = "kod_powiatu")
  #> Zakresy cech.
  zakres <- lapply(setNames(preds, preds), function(nm) range(panel[[nm]], na.rm = TRUE))
  #> Funkcja budująca dane wejściowe modelu (jak w analiza_scenariuszy).
  X_z <- function(s_t, s_t1) {
    #> Rok prognozy i położenie.
    X <- data.frame(rok = rok_ostatni + 1, x = stan_t$x, y = stan_t$y)
    #> Cechy stałe ze stanu (np. zmieniona odległość).
    for (nm in cechy_statyczne(s_t)) X[[nm]] <- s_t[[nm]]
    #> Dla każdego predyktora...
    for (nm in preds) {
      #> ...wartość z zeszłego roku (przycięta)...
      X[[paste0(nm, "_lag1")]] <- pmin(pmax(s_t[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
      #> ...i sprzed dwóch lat (przycięta).
      X[[paste0(nm, "_lag2")]] <- pmin(pmax(s_t1[[nm]], zakres[[nm]][1]), zakres[[nm]][2])
    }
    #> Zwróć dane wejściowe.
    X
  }
  #> Wszystkie scenariusze (główne i dodatkowe).
  scen <- c(SCENARIUSZE, SCENARIUSZE_DODATKOWE)
  #> Dane bazowe...
  X0 <- X_z(stan_t, stan_t1)
  #> ...i dane po każdym scenariuszu.
  Xs <- lapply(scen, function(f) X_z(f(stan_t), f(stan_t1)))
  #> Progi z pełnych danych.
  pr_pelne <- progi_ale(P$d, P$cechy)
  #> Funkcja licząca efekty na danych d:
  efekty <- function(d) {
    #> progi stałe albo szukane od nowa;
    pr <- if (progi_stale) pr_pelne else progi_ale(d, P$cechy)
    #> naucz hybrydę;
    fit <- enet_dopasuj(dodaj_progi(d, pr), c(P$cechy, paste0("prog_", pr$cecha)))
    #> prognoza bazowa;
    b0 <- enet_przewidz(fit, dodaj_progi(X0, pr))
    #> współczynniki (bez wyrazu wolnego);
    b <- as.matrix(coef(fit$model, s = fit$s))[-1, 1]
    #> średni efekt każdego scenariusza i współczynniki.
    list(efekt = vapply(Xs, function(X) mean(enet_przewidz(fit, dodaj_progi(X, pr)) - b0, na.rm = TRUE), 0),
         wsp = b)
  }
  #> Efekty na prawdziwych danych.
  punkt <- efekty(P$d)
  #> Lista powiatów.
  powiaty <- unique(P$d$kod_powiatu)
  #> Ziarno.
  set.seed(seed)
  #> B razy:
  rep <- lapply(seq_len(B), function(i) {
    #> wylosuj powiaty ze zwracaniem (niektóre 2 razy, inne wcale);
    los <- sample(powiaty, replace = TRUE)
    #> zbuduj z nich nowy panel (każdy powiat z całą historią);
    d <- bind_rows(lapply(seq_along(los), function(j)
      P$d[P$d$kod_powiatu == los[j], ] %>% mutate(blok = j)))
    #> policz efekty.
    efekty(d)
  })
  #> Efekty ze wszystkich losowań (wiersz = losowanie).
  E <- do.call(rbind, lapply(rep, `[[`, "efekt"))
  #> Tabela efektów:
  #> efekt, 95% przedział (kwantyle 2,5% i 97,5% z losowań),
  efekty_tab <- data.frame(scenariusz = names(scen), efekt = punkt$efekt,
    dolna_95 = apply(E, 2, quantile, 0.025), gorna_95 = apply(E, 2, quantile, 0.975),
    #> odsetek losowań z efektem dodatnim;
    odsetek_dodatnich = colMeans(E > 0), row.names = NULL) %>%
    #> p-wartość: 2 * mniejszy z odsetków po obu stronach zera;
    mutate(p_bootstrap = pmin(1, 2 * pmin(odsetek_dodatnich, 1 - odsetek_dodatnich)),
           #> istotny = cały przedział po jednej stronie zera.
           #> (Przy B = 200 p-wartość ma dokładność ok. 0,01, a gdy model często zeruje
           #> współczynnik, granica przedziału może wynosić dokładnie 0: wtedy p bywa
           #> małe, a "istotny" = FALSE.)
           istotny_5 = dolna_95 > 0 | gorna_95 < 0)
  #> Współczynniki ze wszystkich losowań (braki = 0, bo lasso je wyzerowało).
  W <- do.call(rbind, lapply(rep, function(r) r$wsp[names(punkt$wsp)]))
  #> Brak współczynnika (wyzerowany przez lasso) traktuj jako 0.
  W[is.na(W)] <- 0
  #> Tabela współczynników: wartość, 95% przedział i jak często był
  #> niezerowy, dodatni i ujemny.
  wsp_tab <- data.frame(zmienna = names(punkt$wsp), wspolczynnik = punkt$wsp,
    dolna_95 = apply(W, 2, quantile, 0.025), gorna_95 = apply(W, 2, quantile, 0.975),
    odsetek_niezerowych = colMeans(W != 0), odsetek_dodatnich = colMeans(W > 0),
    odsetek_ujemnych = colMeans(W < 0), row.names = NULL)
  #> Zwróć tabele.
  list(efekty = efekty_tab, wspolczynniki = wsp_tab, B = B, progi_stale = progi_stale)
}

# ETAP: scenariusze
#> ETAP (z main): SCENARIUSZE.
etap_scenariusze <- function(dane) {
  #> Skróty.
  panel <- dane$panel; coords <- dane$coords
  #> Scenariusze na hybrydzie (główne)...
  scen <- analiza_scenariuszy(panel, coords, "enet_progi")
  #> ...na XGBoost...
  scen_x <- analiza_scenariuszy(panel, coords, "xgb")
  #> ...i na zwykłym elastic net (do porównania).
  scen_en <- analiza_scenariuszy(panel, coords, "enet")
  #> Zapisz główne...
  zapisz(scen$podsumowanie, "scenariusze_podsumowanie.csv")
  #> ...i porównanie trzech modeli.
  zapisz(bind_rows(scen$podsumowanie, scen_x$podsumowanie, scen_en$podsumowanie),
         "scenariusze_porownanie_modeli.csv")
  #> Zapisz dane symulatora jako JSON (format czytany przez przeglądarkę).
  jsonlite::write_json(scen$symulator, file.path(OUT, "symulator_scenariuszy.json"),
                       digits = NA, auto_unbox = TRUE, dataframe = "rows")
  #> Efekty dla każdego powiatu.
  zapisz(scen$per_powiat, "scenariusze_powiaty.csv")
  #> Bootstrap z progami stałymi (1000 losowań)...
  bt <- bootstrap_scenariuszy(panel, coords, B = 1000, progi_stale = TRUE)
  #> ...i z progami szacowanymi od nowa (200 losowań; wolniejsze).
  bt_p <- bootstrap_scenariuszy(panel, coords, B = 200, progi_stale = FALSE)
  #> Zapisz oba.
  zapisz(bind_rows(bt$efekty %>% mutate(wariant = "progi stałe, B = 1000"),
                   bt_p$efekty %>% mutate(wariant = "progi szacowane w replikacji, B = 200")),
         "scenariusze_bootstrap.csv")
  #> Zapisz współczynniki z bootstrapu.
  zapisz(bt$wspolczynniki, "enet_bootstrap_wspolczynniki.csv")
  #> Zwróć scenariusze.
  scen
}

#> ######## CZĘŚĆ 6. MAPY I WYKRESY ########
#> Te funkcje tylko rysują i zapisują pliki PNG do outputs/. Nie liczą
#> niczego nowego. Wspólny schemat każdego wykresu ggplot:
#>   ggplot(dane, aes(x, y)) + warstwy (geom_...) + skale + opisy (labs)
#>   + styl (theme_...), a na końcu ggsave() zapisuje rysunek.
# 6. MAPY I WYKRESY ----------------------------------------------------------

# wykres: trend depopulacji
#> FUNKCJA: wykres trendu depopulacji peryferii (słupki + linia, dwie osie).
wykres_trendu <- function(df) {
  #> Dla każdego roku:
  tr <- df %>%
    group_by(rok) %>%
    #> odsetek powiatów ze spadkiem ludności (w %)...
    summarise(udzial  = mean(zmiana_ludnosci_1000 < 0, na.rm = TRUE) * 100,
              #> ...i mediana zmiany ludności.
              #> Uwaga: użyta jest surowa zmiana_ludnosci_1000, a nie oczyszczona dep
              #> (10 artefaktów zmian granic praktycznie nie wpływa na medianę).
              mediana = median(zmiana_ludnosci_1000, na.rm = TRUE),
              .groups = "drop")

  #> Najmniejsza mediana i rozpiętość median.
  lo <- min(tr$mediana); rng <- diff(range(tr$mediana))
  #> Przeliczenie mediany na skalę 0-100 (żeby zmieściła się na osi procentów)...
  to100   <- function(m) (m - lo) / rng * 100
  #> ...i z powrotem (do drugiej osi).
  from100 <- function(p) p / 100 * rng + lo

  #> Wykres:
  p <- ggplot(tr, aes(rok)) +
    #> półprzezroczyste czerwone słupki = odsetek spadków;
    geom_col(aes(y = udzial), fill = "#cc4444", alpha = .35) +
    #> granatowa linia z punktami = mediana (przeliczona);
    geom_line(aes(y = to100(mediana)), colour = "#222255", linewidth = 1) +
    geom_point(aes(y = to100(mediana)), colour = "#222255") +
    #> przerywana linia w miejscu, gdzie mediana = 0;
    geom_hline(yintercept = to100(0), linetype = "dashed", colour = "grey50") +
    #> lewa oś: procent powiatów, prawa oś (sec.axis): mediana w promilach;
    scale_y_continuous(
      "% powiatów ze spadkiem ludności", limits = c(0, 100),
      sec.axis = sec_axis(~ from100(.), name = "mediana zmiany ludności /1000")
    ) +
    #> tytuł; styl; kolory opisów osi pasują do kolorów danych.
    labs(x = NULL, title = "Postępująca depopulacja powiatów peryferyjnych, 2011–2024") +
    theme_minimal() +
    theme(axis.title.y.left  = element_text(colour = "#cc4444"),
          axis.title.y.right = element_text(colour = "#222255"))
  #> Zapisz PNG.
  ggsave(file.path(OUT, "rys_trend_depopulacji.png"), p,
         width = 9, height = 4.5, dpi = 130)
}

# wykres: ważność EN vs XGBoost
#> FUNKCJA: wykres porównania ważności cech (elastic net vs XGBoost).
wykres_waznosci_porownanie <- function(tab) {
  #> Dane: etykieta cechy i udziały w obu modelach...
  dane <- tab %>%
    transmute(cecha = etykieta(cecha), `XGBoost` = udzial_xgb,
              `Elastic net` = udzial_enet) %>%
    #> ...w układzie długim (model w kolumnie);
    tidyr::pivot_longer(-cecha, names_to = "model", values_to = "udzial") %>%
    #> kolejność cech jak w tabeli (najważniejsza na górze).
    mutate(cecha = factor(cecha, levels = rev(etykieta(tab$cecha))))
  #> Korelacja rang do podtytułu.
  rho <- attr(tab, "spearman")$rho
  #> Wykres poziomy: udział na osi x, cecha na osi y, kolor = model;
  g <- ggplot(dane, aes(udzial, cecha, fill = model)) +
    #> słupki obok siebie;
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    #> oś x w procentach;
    scale_x_continuous(labels = function(v) paste0(round(100 * v), "%")) +
    #> kolory modeli;
    scale_fill_manual(values = c(`Elastic net` = "#2b6cb0", XGBoost = "#dd6b20")) +
    #> tytuł, podtytuł z korelacją (sprintf wstawia liczbę), opisy osi;
    labs(title = "Ważność cech: elastic net vs XGBoost",
         subtitle = sprintf("Model determinantów, permutacja grupowa, lata testowe 2019-2024; Spearman = %.2f",
                            rho),
         x = "udział w łącznym wzroście RMSE", y = NULL, fill = NULL) +
    #> styl, legenda na dole.
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  #> Zapisz PNG.
  ggsave(file.path(OUT, "rys_waznosc_enet_vs_xgb.png"), g, width = 8, height = 5, dpi = 150)
}

# wykres: ważność XGBoost
#> FUNKCJA: wykres ważności permutacyjnej XGBoost determinantów.
wykres_waznosci_xgb <- function(importance) {
  #> Dane:
  dane <- importance %>%
    #> bez roku i współrzędnych;
    filter(!cecha %in% c("rok", "x", "y")) %>%
    mutate(
      #> nazwa cechy bez końcówki opóźnienia;
      cecha_bazowa = sub("_(lag1|lag2)$", "", cecha),
      #> czytelne polskie etykiety (recode zamienia nazwy techniczne);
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
      #> dopisek "lag 1" albo "lag 2";
      etykieta = paste0(
        etykieta,
        ifelse(grepl("_lag1$", cecha), " — lag 1",
               ifelse(grepl("_lag2$", cecha), " — lag 2", ""))
      )
    ) %>%
    #> posortuj od najmniej ważnej (na wykresie poziomym najważniejsza będzie u góry);
    arrange(delta_rmse_srednia) %>%
    #> zablokuj tę kolejność.
    mutate(etykieta = factor(etykieta, levels = etykieta))

  #> Wykres poziomy (fill = FALSE i ręczna skala kolorów to pozostałość po
  #> wcześniejszej wersji, w której część słupków była wyróżniona na czerwono).
  p <- ggplot(dane, aes(x = delta_rmse_srednia, y = etykieta,
                        fill = FALSE)) +
    geom_col() +
    scale_fill_manual(
      values = c(`FALSE` = "#4472C4", `TRUE` = "#C00000"),
      guide = "none"
    ) +
    #> Tytuł i opisy.
    labs(
      title = "Permutation importance — XGBoost strukturalny",
      subtitle = "Wzrost RMSE po przetasowaniu cechy",
      x = "Średnia zmiana RMSE",
      y = NULL
    ) +
    #> Styl.
    theme_minimal(base_size = 11) +
    theme(panel.grid.major.y = element_blank())

  #> Zapisz PNG.
  ggsave(
    file.path(OUT, "rys_xgb_permutation_importance.png"),
    p, width = 11, height = 8, dpi = 130
  )
  #> Zwróć wykres bez wyświetlania.
  invisible(p)
}

# wykres: top ryzyka
#> FUNKCJA: wykres 20 powiatów o największym prognozowanym ubytku.
wykres_top_ryzyka <- function(ranking, n = 20) {
  #> Pierwsze 20 wierszy rankingu;
  top <- ranking %>%
    slice_head(n = n) %>%
    mutate(
      #> etykieta "1. powiat hajnowski" itd.;
      etykieta = paste0(ranking_ryzyka, ". ", nazwa_powiatu),
      #> kolejność od miejsca 1 na górze.
      etykieta = reorder(etykieta, -ranking_ryzyka)
    )
  #> Wykres:
  p <- ggplot(
    top,
    aes(x = etykieta, y = skumulowana_zmiana_2025_2030_pct)
  ) +
    #> czerwone słupki;
    geom_col(width = 0.72, fill = "#b2182b") +
    #> linia zera;
    geom_hline(yintercept = 0, colour = "grey35") +
    #> coord_flip obraca wykres (słupki poziome, nazwy czytelne);
    coord_flip() +
    #> tytuł i opisy;
    labs(
      title = "20 powiatów o największym prognozowanym ubytku ludności",
      subtitle = "Skumulowana zmiana ludności 2025–2030 (elastic net), % stanu z 2024 r.",
      x = NULL, y = "Zmiana ludności 2025–2030 [%]"
    ) +
    #> styl.
    theme_minimal(base_size = 10)
  #> Zapisz PNG.
  ggsave(
    file.path(OUT, "top20_ryzyka_depopulacji_2030.png"), p,
    width = 10, height = 8, dpi = 150
  )
  #> Zwróć wykres bez wyświetlania.
  invisible(p)
}

# mapy PNG
#> FUNKCJA: trzy mapy statyczne (PNG).
mapy_statyczne <- function(granice, klasy, ranking, scen) {
  #> Wspólny styl map: bez osi, legenda z prawej, białe tło.
  motyw <- theme_void(base_size = 11) +
    theme(legend.position = "right",
          plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))

  #> MAPA 1: klasy peryferyjności. Dołącz klasy do granic (all.x: zostaw
  #> wszystkie powiaty z mapy, nawet bez danych).
  g1 <- merge(granice, klasy, by = "kod_powiatu", all.x = TRUE)
  #> Kolor powiatu = klasa;
  p1 <- ggplot(g1) +
    geom_sf(aes(fill = klasa), colour = "white", linewidth = 0.1) +
    #> kolory i polskie nazwy klas;
    scale_fill_manual(values = c(peryferyjne = "#b2182b",
                                 polperyferyjne = "#f4a582",
                                 rdzeniowe = "#4393c3"),
                      labels = c(peryferyjne = "peryferie",
                                 polperyferyjne = "półperyferie",
                                 rdzeniowe = "rdzeń"),
                      na.value = "grey85", name = NULL) +
    #> tytuł.
    labs(title = "Klasy peryferyjności powiatów",
         subtitle = "Indeks rdzeniowości, średnia 2011–2013, tercyle") +
    motyw
  #> Zapisz.
  ggsave(file.path(OUT, "mapa_klasy_peryferyjnosci.png"), p1,
         width = 8, height = 6.5, dpi = 200)

  #> MAPA 2: prognoza zmiany ludności peryferii do 2030.
  g2 <- merge(granice, ranking %>% select(kod_powiatu,
                                          skumulowana_zmiana_2025_2030_pct),
              by = "kod_powiatu", all.x = TRUE)
  #> Kolor = zmiana; paleta czerwieni (ciemniej = większy ubytek);
  p2 <- ggplot(g2) +
    geom_sf(aes(fill = skumulowana_zmiana_2025_2030_pct),
            colour = "white", linewidth = 0.1) +
    #> szare = powiaty spoza próby peryferyjnej;
    scale_fill_distiller(palette = "Reds", direction = -1,
                         na.value = "grey90",
                         name = "Zmiana\nludności\n2025–2030\n[%]") +
    #> tytuł.
    labs(title = "Mapa przyszłości: prognoza depopulacji peryferii do 2030",
         subtitle = "Elastic net, prognoza rekurencyjna; szare = poza próbą peryferyjną") +
    motyw
  #> Zapisz.
  ggsave(file.path(OUT, "mapa_prognoza_2030.png"), p2,
         width = 8, height = 6.5, dpi = 200)

  #> MAPA 3 (jeśli są scenariusze): efekt pakietu łącznego w każdym powiecie.
  if (!is.null(scen)) {
    #> Dołącz do granic efekt pakietu łącznego dla każdego powiatu.
    g3 <- merge(granice,
                scen$per_powiat %>% filter(scenariusz == "pakiet łączny") %>%
                  select(kod_powiatu, efekt_1000),
                by = "kod_powiatu", all.x = TRUE)
    #> Symetryczna skala kolorów wokół zera.
    lim <- max(abs(g3$efekt_1000), na.rm = TRUE)
    #> Kolor = efekt: niebieski = poprawa, czerwony = pogorszenie;
    p3 <- ggplot(g3) +
      geom_sf(aes(fill = efekt_1000), colour = "white", linewidth = 0.1) +
      scale_fill_distiller(palette = "RdBu", direction = 1,
                           limits = c(-lim, lim), na.value = "grey90",
                           name = "Różnica\nzmiany\nludności\n[‰/rok]") +
      #> tytuł i opis scenariusza.
      labs(title = "Scenariusz „pakiet łączny” – symulowany efekt (elastic net + progi ALE)",
           subtitle = "lekarze +20%, bezrobocie −2 pp, inwestycje +5 pp, kanalizacja +10 pp, odległość −20%") +
      motyw
    #> Zapisz.
    ggsave(file.path(OUT, "mapa_scenariusz_pakiet.png"), p3,
           width = 8, height = 6.5, dpi = 200)
  }
}

# etykiety cech
#> FUNKCJA: zamienia nazwy techniczne cech na czytelne etykiety.
etykieta <- function(x) {
  #> Słownik: predyktory, składniki bilansu, miasto, rok, odległość.
  lab <- c(PREDYKTORY, PREDYKTORY_DEMOGRAFICZNE,
           miasto = "miasto na prawach pow.", rok = "rok (trend)",
           odl_stolica_km = "odległość od miasta woj.")
  #> Zwróć etykiety (unname: bez nazw w wyniku).
  unname(lab[x])
}

# wykresy GW-XGBoost
#> FUNKCJA: mapy GW-XGBoost.
wykresy_gw <- function(loc, granice) {
  #> Dodaj czytelną etykietę cechy.
  loc <- loc %>% mutate(cecha_et = etykieta(cecha))
  #> Szare tło: same granice.
  tlo <- granice[, "geometry"]
  #> Wspólny styl.
  motyw <- theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold", margin = margin(b = 12)),
          plot.background = element_rect(fill = "white", colour = NA))

  #> MAPA 1: lokalna ważność każdej cechy (bez roku).
  g1 <- merge(granice, loc %>% filter(cecha != "rok") %>%
                select(kod_powiatu = kod, cecha_et, mean_abs_shap),
              by = "kod_powiatu")
  #> Szare tło...
  p1 <- ggplot() +
    geom_sf(data = tlo, fill = "grey92", colour = NA) +
    #> ...powiaty pokolorowane siłą wpływu cechy (|SHAP|);
    geom_sf(data = g1, aes(fill = mean_abs_shap), colour = NA) +
    #> paleta "magma", skala pierwiastkowa (żeby różnice przy małych wartościach
    #> były widoczne);
    scale_fill_viridis_c(option = "magma", direction = -1, trans = "sqrt",
                         name = "|SHAP|") +
    #> osobna mapka dla każdej cechy (4 w rzędzie);
    facet_wrap(~cecha_et, ncol = 4) +
    #> tytuł.
    labs(title = "GW-XGBoost: lokalna ważność cech (średnie |SHAP|, skala pierwiastkowa)") +
    motyw
  #> Zapisz.
  ggsave(file.path(OUT, "rys_gwxgb_waznosc.png"), p1, width = 12, height = 9, dpi = 150)

  #> Pomocnicza funkcja: mapa DOMINUJĄCEGO czynnika w każdym powiecie:
  mapa_dominanty <- function(dane, tytul, plik) {
    #> dla każdego powiatu wybierz cechę o największym |SHAP|;
    dom <- dane %>% group_by(kod) %>%
      slice_max(mean_abs_shap, n = 1, with_ties = FALSE) %>% ungroup()
    #> dołącz do granic;
    g <- merge(granice, dom %>% select(kod_powiatu = kod, cecha_et),
               by = "kod_powiatu")
    #> szare tło + powiaty pokolorowane dominującą cechą;
    p <- ggplot() +
      geom_sf(data = tlo, fill = "grey92", colour = "white", linewidth = 0.05) +
      geom_sf(data = g, aes(fill = cecha_et), colour = "white", linewidth = 0.1) +
      #> paleta kolorów kategorii;
      scale_fill_brewer(palette = "Set2", name = NULL) +
      labs(title = tytul) + motyw
    #> zapisz.
    ggsave(file.path(OUT, plik), p, width = 8.5, height = 6.5, dpi = 200)
  }
  #> Mapa dominanty ze wszystkimi cechami (wynik: niemal wszędzie starzenie)...
  mapa_dominanty(loc %>% filter(cecha != "rok"),
                 "GW-XGBoost: dominujący czynnik w powiecie",
                 "rys_gwxgb_dominanta.png")
  #> ...i bez starzenia (żeby zobaczyć, co jest "drugie w kolejce").
  mapa_dominanty(loc %>% filter(!cecha %in% c("rok", "udzial_65_plus")),
                 "GW-XGBoost: najważniejszy czynnik poza starzeniem (65+)",
                 "rys_gwxgb_dominanta_bez65.png")
}

# wykresy artefaktów granic
#> FUNKCJA: wykresy artefaktów zmian granic (przed i po korekcie dep).
wykresy_artefaktow <- function(df) {
  #> Wymagane kolumny...
  wymagane <- c("rok", "dep_surowe", "dep", "zmiana_granic")
  #> Których kolumn brakuje?
  brakujace <- setdiff(wymagane, names(df))
  #> ...jeśli brakuje, błąd.
  if (length(brakujace) > 0) {
    #> Zatrzymaj z błędem.
    stop("Brak kolumn do wykresów artefaktów: ",
         paste(brakujace, collapse = ", "))
  }

  #> Rozkład wartości w dwóch wersjach:
  rozklad <- bind_rows(
    #> surowa zmiana ludności...
    df %>% transmute(wartosc = dep_surowe, wersja = "Przed korektą"),
    #> ...i oczyszczona dep;
    df %>% transmute(wartosc = dep, wersja = "Po korekcie")
  ) %>%
    #> bez braków.
    filter(is.finite(wartosc))

  #> Histogramy (60 przedziałów), osobny panel dla każdej wersji;
  p_rozklad <- ggplot(rozklad, aes(wartosc, fill = wersja)) +
    geom_histogram(bins = 60, alpha = 0.65, colour = "white") +
    facet_wrap(~wersja, ncol = 1, scales = "free_y") +
    #> przerywana linia zera;
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey35") +
    #> opisy;
    labs(
      x = "Zmiana ludności na 1000 mieszkańców",
      y = "Liczba obserwacji",
      title = "Rozkład zmiany ludności: przed i po ograniczeniu artefaktów"
    ) +
    #> styl, bez legendy.
    theme_minimal() +
    theme(legend.position = "none")
  #> Zapisz.
  ggsave(file.path(OUT, "wykres_artefakty_rozkład.png"), p_rozklad,
         width = 9, height = 7, dpi = 130)

  #> Trend median w obu wersjach i liczba artefaktów w każdym roku:
  trend <- df %>%
    group_by(rok) %>%
    summarise(
      surowa = median(dep_surowe, na.rm = TRUE),
      oczyszczona = median(dep, na.rm = TRUE),
      n_artefaktow = sum(zmiana_granic, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    #> układ długi;
    pivot_longer(c(surowa, oczyszczona),
                 names_to = "wersja", values_to = "mediana") %>%
    #> polskie nazwy wersji.
    mutate(wersja = recode(
      wersja,
      surowa = "Przed korektą",
      oczyszczona = "Po korekcie"
    ))

  #> Wykres linii obu wersji;
  p_trend <- ggplot(trend, aes(rok, mediana, colour = wersja)) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    #> linia zera;
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey35") +
    #> opisy;
    labs(
      x = NULL,
      y = "Mediana zmiany ludności / 1000",
      colour = NULL,
      title = "Wpływ korekty artefaktów na trend mediany"
    ) +
    #> styl.
    theme_minimal()
  #> Zapisz.
  ggsave(file.path(OUT, "wykres_artefakty_trend.png"), p_trend,
         width = 9, height = 4.5, dpi = 130)

  #> Zapisz liczbę artefaktów w każdym roku.
  zapisz(trend %>% distinct(rok, n_artefaktow), "artefakty_rocznie.csv")
}

# ETAP: mapy
#> ETAP (z main): mapy statyczne.
etap_mapy <- function(dane, prognoza, scenariusze) {
  #> Narysuj trzy mapy statyczne.
  mapy_statyczne(dane$granice, dane$klasy, prognoza$ranking, scenariusze)
}

#> ######## CZĘŚĆ 7. URUCHOMIENIE: funkcja main() i kolejność etapów ########
# 7. URUCHOMIENIE -----------------------------------------------------------

# cała analiza
#> FUNKCJA GŁÓWNA: uruchamia całą analizę po kolei.
main <- function() {
  #> Jeśli pracujesz w RStudio (sesja interaktywna)...
  if (interactive()) {
    #> ...to na wyjściu z funkcji (także po błędzie)...
    on.exit({
      #> ...zbierz wszystkie jej zmienne...
      zmienne <- mget(ls(environment()), envir = environment())
      #> ...i skopiuj je do środowiska globalnego (zakładka Environment),
      #> żeby można było je obejrzeć po zakończeniu;
      list2env(zmienne, envir = .GlobalEnv)
      #> wypisz, ile zmiennych skopiowano.
      message("Zapisano ", length(zmienne), " zmiennych w środowisku globalnym.")
    }, add = TRUE)
  }
  #> Ziarno losowości dla całej analizy (powtarzalne wyniki).
  set.seed(2026)
  #> 1. DANE: wczytanie, korekty, klasyfikacja, 127 peryferii.
  dane <- etap_dane()
  #> 2. STROJENIE XGBoost (musi być przed modelami, bo ustawia ich parametry).
  etap_strojenie_xgb(dane)
  #> 3. EKONOMETRIA: OLS, FE, Hausman.
  ekonometria <- etap_ekonometria(dane)
  #> 4. UCZENIE MASZYNOWE: 13 modeli, ważność cech, GW-XGBoost.
  ml <- etap_ml(dane)
  #> 5. PROGNOZA do 2030 (korzysta z wyników ML).
  prognoza <- etap_prognoza(dane, ml)
  #> 6. SCENARIUSZE interwencji.
  scenariusze <- etap_scenariusze(dane)
  #> 7. MAPY.
  etap_mapy(dane, prognoza, scenariusze)
  #> 8. PORÓWNANIE KLAS (380 powiatów) i prognoza dla całej Polski.
  klasy <- etap_porownanie_klas(dane)
  #> 9. EKONOMETRIA PRZESTRZENNA (SAR, SEM, SDM).
  przestrzenna <- etap_ekonometria_przestrzenna(dane)
  #> 10. NIELINIOWOŚCI (progi ALE) i walidacja przestrzenna.
  nieliniowosci <- etap_nieliniowosci_i_walidacja(dane)
  #> 11. TYPOLOGIA ROZWOJU (korzysta z prognozy 380 powiatów).
  typologia <- etap_typologia(dane, klasy)
}

#> Ostatnia linijka: uruchom main(), jeśli przełącznik z linii 5 to TRUE.
if (URUCHOM_ANALIZE) main()
