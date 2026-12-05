# =============================================================================
#  Etap 6: scenariusze interwencji na modelu determinantów (hybryda elastic net + progi ALE),
#  kontrola odporności w XGBoost i czystym elastic net, istotność z bootstrapu blokowego.
# =============================================================================

# Scenariusze interwencji (polityka regionalna).
# Liczone na MODELU DETERMINANTÓW (bez dep_lag): model prognostyczny opiera się
# niemal wyłącznie na bezwładności dep_lag, więc zmiana cech strukturalnych
# prawie nie zmienia jego prognozy (sprawdzone: efekty ~0).
# Interwencja = trwała zmiana poziomu cechy w latach 2023-2024 (lag1 i lag2);
# efekt = różnica prognozowanej zmiany ludności w 2025 r. [promile/rok].
# To symulacja na modelu predykcyjnym, NIE oszacowanie efektu przyczynowego.
SCENARIUSZE <- list(
  `lekarze +20%` = function(df) mutate(df, lekarze_10tys = lekarze_10tys * 1.2),
  `bezrobocie -2 pp` = function(df) mutate(df, bezrobocie_rejestrowane =
                                             pmax(bezrobocie_rejestrowane - 2, 0)),
  `inwestycje +5 pp` = function(df) mutate(df, udzial_wyd_inwest =
                                             udzial_wyd_inwest + 0.05),
  `kanalizacja +10 pp` = function(df) mutate(df, kanalizacja_pct =
                                               pmin(kanalizacja_pct + 10, 100)),
  # dostępność transportowa: odległość od miasta wojewódzkiego jest jedyną
  # miarą dostępności w danych; -20% to przybliżenie skrócenia czasu dojazdu
  # (np. nowa droga ekspresowa / szybsze połączenie kolejowe)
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

# Scenariusze interwencji: trwała zmiana poziomu cechy w latach 2023-2024 i różnica prognozy
# na 2025 r. w modelu determinantów. Zwraca podsumowanie, efekty w powiatach i dane symulatora.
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
    # cechy statyczne ze stanu po scenariuszu (np. odległość w scenariuszu dostępności)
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
  # Eksport do interaktywnego symulatora w raporcie (tylko model liniowy:
  # prognozę można wtedy policzyć w przeglądarce dokładnie tak jak w R).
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

# Istotność dźwigni w elastic net: glmnet nie daje p-wartości (kara ściąga
# współczynniki do zera), więc stosujemy bootstrap blokowy po powiatach:
# losujemy powiaty ze zwracaniem (z całą historią), dopasowujemy hybrydę od
# nowa (z doborem alfa/lambda) i liczymy efekt scenariusza na tych samych
# danych z 2024 r. Progi z ALE są ustalone z pełnej próby (wariant szybki);
# wariant z progami szacowanymi w każdej replikacji: progi_stale = FALSE.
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

# Istotność efektów scenariuszy: bootstrap blokowy po powiatach (każdy z całą historią), model
# dopasowywany od nowa w każdej replikacji, p = podwojony odsetek efektów o przeciwnym znaku.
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

# Etap 6: scenariusze interwencji na modelu hybrydowym (elastic net z progami
# ALE), kontrola odporności w XGBoost i czystym elastic net, istotność efektów
# z bootstrapu blokowego po powiatach oraz dane symulatora do raportu.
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
