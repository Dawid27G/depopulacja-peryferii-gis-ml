# =============================================================================
#  Etap 1: dane. Wczytanie i czyszczenie danych GUS, korekta powiatów jednoimiennych,
#  zmienna zależna z poprawką artefaktów zmian granic, klasyfikacja peryferyjności,
#  współrzędne i odległości od miast wojewódzkich, audyty jakości danych.
# =============================================================================

# dataset.xlsx zawiera sztuczne duplikaty (błędne scalenie many-to-many):
# pary (powiat, rok) powtarzają się 16 lub 32 razy. Zamiast keep='first'
# agregujemy medianą w obrębie pary klucza (odporna na pojedyncze błędne rekordy).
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

# Powiaty jednoimienne (10 par, np. brzeski opolski i brzeski małopolski).
# W dataset.xlsx dane rynku pracy, płac i REGON zostały do nich dołączone po
# NAZWIE powiatu, więc każdy z pary dostał wiersze obu powiatów po połowie.
# Mediana z takiej grupy to średnia dwóch powiatów: jeden ma wartość zawyżoną,
# drugi zaniżoną. Prawdziwe wartości pobraliśmy z BDL GUS (API, zmienne:
# 60270 stopa bezrobocia rejestrowanego, 64429 wynagrodzenia w relacji do
# średniej krajowej, 60530 podmioty REGON na 10 tys. ludności) do pliku
# korekta_powiaty_jednoimienne_bdl.csv i wybieramy z dwóch wersji tę właściwą:
#  - bezrobocie i płace: wersja równa wartości z GUS (zgodność co do 0,1);
#  - REGON: kolumna w dataset.xlsx obejmuje część podmiotów, więc nie jest
#    równa wskaźnikowi GUS; wyższą wersję dostaje powiat, który według GUS ma
#    więcej podmiotów (odwrotne przypisanie dawałoby nierealne proporcje).
# Pozostałe pomieszane kolumny (sekcje PKD, jednostki nowo zarejestrowane)
# nie są używane w analizie.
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

  # kontrola: bezrobocie i płace z GUS muszą być jedną z dwóch wersji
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

# Ile powiatów zmieniło klasę peryferyjności dzięki korekcie powiatów
# jednoimiennych: klasyfikację liczymy drugi raz na danych bez korekty
# i porównujemy. Wynik trafia do raportu (sekcja 2).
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

# Kontrola jakości zmiennych liczbowych: braki, zakres, mediana i liczba wartości skrajnych
# (dalej niż 6 MAD od mediany). Zapisuje tabelę do kontroli, niczego nie zmienia w danych.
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

# Wczytuje przyrost naturalny i saldo migracji na 1000 mieszkańców z dml_panel_ml.csv.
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

# Dołącza do panelu przyrost naturalny i saldo migracji (składniki bilansu ludności),
# jeśli nie ma ich w danych głównych. Bez nich nie da się wykryć artefaktów zmian granic.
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

# Liczy zmienne pochodne (firmy na 1000 mieszk., płace względem kraju) i zmienną zależną dep:
# roczną zmianę ludności na 1000 mieszk. z poprawką artefaktów zmian granic z bilansu ludności.
dodaj_zmienne <- function(df) {
  regon <- "podmioty_gospodarki_narodowej_wpisane_do_rejestru_regon_razem"
  df <- df %>%
    mutate(
      podmioty_1000 = .data[[regon]] / ludnosc_tys,
      wage_rel      = .data[["wynagrodzenie_brutto_relacja_do_sredniej_krajowej.x"]],
      miasto        = as.integer(as.logical(miasto_na_prawach))
    )

  # Zmienna zależna: roczna zmiana ludności na 1000 mieszk.
  # Artefakty zmian granic wykrywamy z BILANSU LUDNOŚCI: zmiana ludności
  # powinna być równa przyrostowi naturalnemu + saldu migracji. Gdy różnica
  # przekracza PROG_ARTEFAKTU, ludność zmieniła się przez przesunięcie granic,
  # a nie przez zjawiska demograficzne; wtedy zmianę ludności zastępujemy sumą
  # składników. Wcześniejsza winsoryzacja 1/99 percentyla (a) przycinała
  # prawdziwe skrajne spadki najbardziej wyludniających się powiatów,
  # (b) pomijała część artefaktów, (c) liczyła granice z całego okresu, czyli
  # także z lat testowych. Reguła bilansowa działa na pojedynczej obserwacji,
  # więc nie korzysta z informacji z innych lat.
  y <- "zmiana_ludnosci_1000"
  sk <- df$przyrost_naturalny_1000 + df$saldo_migracji_1000
  artefakt <- !is.na(sk) & !is.na(df[[y]]) & abs(df[[y]] - sk) > PROG_ARTEFAKTU
  df %>% mutate(
    dep_surowe    = .data[[y]],
    zmiana_granic = artefakt,
    dep           = ifelse(artefakt, sk, .data[[y]])
  )
}

# Indeks rdzeniowości = średnia ze standaryzowanych: log gęstości, płac, firm i dochodów
# własnych z lat bazowych. Tercyle indeksu dają klasy: peryferie, półperyferie, rdzeń.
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

# Wczytuje centroidy powiatów i przelicza je na kilometry (prosta projekcja, wystarczająca dla Polski).
wczytaj_wspolrzedne <- function() {
  plik <- file.path(UPLOADS, "centroidy_powiatow.csv")
  if (!file.exists(plik)) return(NULL)
  w <- read.csv(plik, stringsAsFactors = FALSE)
  # prosta projekcja równoprostokątna (km) - wystarczająca dla obszaru Polski
  lat0 <- mean(w$lat) * pi / 180
  data.frame(kod = as.character(w$kod_powiatu),
             lon = w$lon,
             lat = w$lat,
             x   = w$lon * cos(lat0) * 111.32,
             y   = w$lat * 110.57)
}

# Odległość (km, po prostej) centroidu powiatu od centroidu najbliższego miasta
# wojewódzkiego. Prosta miara dostępności - nie uwzględnia sieci drogowej.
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

# Cechy stałe w czasie dostępne w panelu (obecnie: odległość od stolicy woj.).
cechy_statyczne <- function(d) intersect("odl_stolica_km", names(d))

# Dołącza nazwy powiatów (z mapowania kodów na PRG) do tabeli rankingu.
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

# Zapisuje, ile obserwacji, powiatów i lat obejmuje każdy zbiór danych (panel, regresja, ML).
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

# Etap 1: buduje panel powiatów (dane, korekty, zmienne pochodne, odległości),
# klasyfikuje peryferyjność i zostawia do dalszych analiz powiaty peryferyjne.
# Zwraca listę: panel (peryferie), panel_all (380 powiatów), coords, klasy,
# granice oraz macierz regresji d ze standaryzowanymi predyktorami zpreds.
etap_dane <- function() {
  panel <- wzbogac_panel_ml(dodaj_zmienne(wczytaj_i_oczysc()))
  coords <- wczytaj_wspolrzedne()
  if (!is.null(coords)) {
    panel <- left_join(panel, odleglosc_od_stolic(coords), by = "kod_powiatu")
  }
  # Klasyfikacja na pełnym panelu (380 powiatów, lata bazowe); dalsze analizy
  # dotyczą najniższego tercyla rdzeniowości.
  klasy <- sklasyfikuj_peryferyjnosc(panel)
  wplyw_korekty_na_klasy(klasy, coords)
  zapisz(klasy, "klasy_peryferyjnosci.csv")
  # Zmiana ludności w 2010 r. jest niespójna z szeregiem ludności, więc rok
  # bazowy wyłączamy przed każdą analizą.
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
