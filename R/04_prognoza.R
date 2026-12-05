# =============================================================================
#  Etapy 5, 8 i 11: prognoza. Elastic net (model główny) z doborem alpha i lambda w czasie,
#  rekurencyjna prognoza do 2030 r. z przedziałami z kalibracji według horyzontu, analizy
#  wrażliwości, ranking ryzyka, porównanie klas na 380 powiatach i typologia rozwoju.
# =============================================================================

# Lata walidacyjne: ostatnie lata uczące, przed którymi są co najmniej
# ENET_MIN_LAT_UCZACYCH lata danych (inaczej model nie miałby się na czym uczyć).
enet_lata_walidacji <- function(lata) {
  lata <- sort(unique(lata))
  kandydaci <- tail(lata, ENET_LATA_WALIDACJI)
  kandydaci[vapply(kandydaci, function(v) sum(lata < v) >= ENET_MIN_LAT_UCZACYCH, logical(1))]
}

# Średni RMSE każdej lambdy (ze wspólnej siatki) na latach walidacyjnych, dla jednego alpha.
enet_rmse_siatki <- function(X, y, rok, alpha, lata_wal) {
  siatka <- glmnet::glmnet(X, y, alpha = alpha)$lambda
  rmse <- sapply(lata_wal, function(v) {
    ucz <- rok < v; wal <- rok == v
    m <- glmnet::glmnet(X[ucz, , drop = FALSE], y[ucz], alpha = alpha, lambda = siatka)
    sqrt(colMeans((y[wal] - predict(m, X[wal, , drop = FALSE]))^2))
  })
  list(lambda = siatka, rmse = rowMeans(matrix(rmse, nrow = length(siatka))))
}

# Dopasowuje elastic net z alpha i lambda wybranymi walidacją kroczącą.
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

# Prognoza z dopasowanego elastic net (dla wybranej lambdy).
enet_przewidz <- function(fit, dane) {
  as.numeric(predict(fit$model, as.matrix(dane[, fit$cechy]), s = fit$s))
}

# Dodaje średnią zmianę ludności powiatu z lat wcześniejszych (od ROK_OD_SR_DEP), bez wycieku
# informacji z roku prognozowanego. Wiersze bez historii są pomijane.
dodaj_sr_dep_hist <- function(d, panel) {
  hist <- panel %>% filter(rok >= ROK_OD_SR_DEP) %>%
    arrange(kod_powiatu, rok) %>% group_by(kod_powiatu) %>%
    mutate(sr_dep_hist = dplyr::lag(cummean(dep))) %>% ungroup() %>%
    select(kod_powiatu, rok, sr_dep_hist)
  d %>% select(-any_of("sr_dep_hist")) %>%
    left_join(hist, by = c("kod_powiatu", "rok")) %>%
    filter(is.finite(sr_dep_hist))
}

# Kalibracja przedziałów prognozy według horyzontu: prognozę elastic net uruchamiamy "wstecz"
# z lat startu (dane tylko do roku startu) i porównujemy z rzeczywistością po 1..horyzont_max latach.
# Przedział = 90. percentyl |błędu| dla horyzontu, wymuszony jako niemalejący (cummax).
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

# Elastic net bez cechy `rok`: liniowy trend czasu w prognozie rekurencyjnej
# przedłuża się mechanicznie na lata 2025-2030. Porównujemy prognozę i błąd
# walidacji kroczącej 2019-2024 modelu z cechą `rok` i bez niej. Model główny
# się nie zmienia; to analiza wrażliwości.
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

# Wariant kontrolny prognozy: predyktory zamrożone na poziomie ostatniego roku
# zamiast trendu z 3 lat. Zapisuje porównanie obu wariantów (średnia zmiana,
# zakres, zgodność rankingów), żeby pokazać, ile prognozy wynika z założenia
# o dalszym trendzie cech.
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

# Prognoza rekurencyjna 2025-2030 dla modelu "enet" (główna) lub "xgb"
# (porównawcza). Ścieżki predyktorów (sciezka_predyktorow): "trend" = trend
# z ostatnich 3 lat w granicach zakresu obserwowanego, "stale" = poziom
# z ostatniego roku danych przez cały horyzont (wariant kontrolny). Średnia historyczna powiatu jest aktualizowana
# o kolejne prognozy. Przedział 90%: q90 może być wektorem kwantyli |błędu|
# dla horyzontów 1, 2, ... (kalibracja_horyzontow_prognozy, prognoza główna)
# albo jedną liczbą poszerzaną o sqrt(horyzontu) (prognozy porównawcze).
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

# Ranking powiatów według skumulowanej prognozowanej zmiany ludności 2025-2030 (najszybszy ubytek = 1).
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

  # Ranking według skumulowanej zmiany ludności 2025-2030 (w % ludności 2024).
  # Sortowanie po dolnej granicy przedziału nic nie wnosiło - szerokość
  # przedziału jest taka sama dla wszystkich powiatów.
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

# Powtarza kluczowe kroki na wszystkich 380 powiatach: trajektorie klas, FE osobno dla klas,
# walidację kroczącą i prognozę do 2030 z modelu o najniższym błędzie.
porownanie_klas <- function(panel_all, coords, granice) {
  # (a) trajektorie depopulacji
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

  # (b) panel FE osobno dla każdej klasy; standaryzacja na wspólnej próbie,
  # więc współczynniki są porównywalne między klasami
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

  # (c) walidacja krocząca na pełnym panelu, błąd raportowany wg klas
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

  # (d) prognoza 2025-2030 dla wszystkich powiatów (model uczony na całości).
  # Model wybierany według łącznego RMSE na pełnym panelu: XGBoost vs elastic net.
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

# Dwa wymiary:
#  - demograficzny: prognozowana skumulowana zmiana ludności 2025-2030
#    (XGBoost na pełnym panelu); "szybka depopulacja" = poniżej mediany kraju,
#  - gospodarczy: trend RELATYWNEJ pozycji powiatu 2014-2024 - średnie
#    nachylenie z-score'ów (liczonych w każdym roku względem wszystkich
#    powiatów) płac względem kraju, dochodów własnych pc, firm na 1000
#    mieszk. i bezrobocia (ze znakiem minus). >0 = powiat dogania resztę kraju.
# Wymiar gospodarczy opiera się na obserwowanej trajektorii, a nie na prognozie:
# zmienne nominalne (dochody) rosną w czasie, a drzewa nie ekstrapolują trendu.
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

# Porównuje prognozę główną (elastic net) z porównawczą (XGBoost): średnia
# zmiana, zakres, najniższa prognoza roczna i zgodność rankingów.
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

# Etap 5: prognoza do 2030 r. Elastic net (model główny, najniższy średni błąd
# w teście odporności) z przedziałami z kalibracji według horyzontu, prognoza
# porównawcza XGBoost, ranking ryzyka i analizy wrażliwości.
etap_prognoza <- function(dane, ml) {
  panel <- dane$panel; coords <- dane$coords
  pred_ml <- attr(ml$porownanie_ml, "predykcje")
  # q90 |błędu| elastic net w walidacji kroczącej 2019-2024 (do porównania modeli)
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

# Etap 8: porównanie rdzenia, półperyferii i peryferii na wszystkich 380
# powiatach (trajektorie, FE według klas, walidacja, prognoza).
etap_porownanie_klas <- function(dane) {
  porownanie_klas(dane$panel_all, dane$coords, dane$granice)
}

# Etap 11: typologia trajektorii rozwoju (depopulacja × trend gospodarczy).
etap_typologia <- function(dane, klasy) {
  typologia_rozwoju(dane$panel_all, klasy$prognoza, dane$granice)
}
