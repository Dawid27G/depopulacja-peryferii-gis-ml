# szybka część analizy (dane, klasyfikacja, OLS/FE) do porównania z wzorcem
szybka_czesc <- function() {
  OUT <<- file.path(tempdir(), "wzorzec_out")
  dir.create(OUT, showWarnings = FALSE)
  set.seed(2026)
  panel <- wzbogac_panel_ml(dodaj_zmienne(suppressMessages(wczytaj_i_oczysc())))
  coords <- wczytaj_wspolrzedne()
  panel <- left_join(panel, odleglosc_od_stolic(coords), by = "kod_powiatu")
  klasy <- sklasyfikuj_peryferyjnosc(panel)
  panel_all <- left_join(panel, klasy, by = "kod_powiatu") %>% filter(rok >= 2011)
  panel <- panel_all %>% filter(klasa == "peryferyjne") %>% droplevels()
  m <- przygotuj_macierz(panel)
  pooled <- regresja_laczna(m$d, m$zpreds)
  pan <- modele_panelowe(m$d, m$zpreds)
  wsp <- function(model) data.frame(zmienna = names(coef(model)), beta = unname(coef(model)),
                                    se = unname(fixest::se(model)))
  list(
    panel_all = as.data.frame(panel_all %>% arrange(kod_powiatu, rok)),
    klasy = as.data.frame(klasy %>% arrange(kod_powiatu)),
    d = as.data.frame(m$d %>% arrange(kod_powiatu, rok)),
    zpreds = m$zpreds,
    d_panel = as.data.frame(przygotuj_dane_xgb_panel(panel, coords = NULL)$d %>% arrange(kod_powiatu, rok)),
    wsp_pooled = wsp(pooled),
    wsp_fe = wsp(pan$fe),
    hausman = pan$haus
  )
}
