# =============================================================================
#  Etapy 2, 4 i 10: uczenie maszynowe. Strojenie XGBoost przed okresem testowym, porównanie
#  modeli w walidacji kroczącej 2019-2024 (test odporności 13 modeli z testem DM i korektą Holma),
#  model determinantów (ważność cech, progi ALE, interakcje), GW-XGBoost, diagnostyka przestrzenna
#  i walidacja przestrzenno-czasowa.
#
#  GW-XGBoost: dla każdego powiatu osobny XGBoost na wszystkich powiato-latach, z wagami z jądra
#  przestrzennego (k najbliższych powiatów, jądro bisquare). SHAP z lokalnego modelu daje lokalne
#  ważności i kierunki wpływu cech (analogia do GWR, ale nieliniowo).
# =============================================================================

# Dane do GW-XGBoost: predyktory z t-1, centroidy powiatów i macierz odległości między nimi.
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

# wagi powiatów wokół powiatu i: bisquare, adaptacyjne pasmo (k sąsiadów)
wagi_jadra <- function(odl, k) {
  if (is.infinite(k)) return(rep(1, length(odl)))        # model globalny
  h <- sort(odl)[min(k + 1, length(odl))]
  ifelse(odl < h, (1 - (odl / h)^2)^2, 0)
}

# Lokalny XGBoost dla powiatu i: obserwacje ważone jądrem odległości (k najbliższych powiatów).
# wylacz_focal = TRUE pomija sam powiat i (do walidacji leave-location-out).
dopasuj_lokalnie <- function(G, i, k, wylacz_focal = FALSE) {
  w_pow <- wagi_jadra(G$D[i, ], k)
  if (wylacz_focal) w_pow[i] <- 0
  w   <- w_pow[G$d$pidx]
  keep <- w > 0
  dtr <- xgb.DMatrix(as.matrix(G$d[keep, CECHY_GW]),
                     label = G$d$dep[keep], weight = w[keep])
  xgb.train(params = XGB_PARAMS, data = dtr, nrounds = XGB_NROUNDS, verbose = 0)
}

# RMSE leave-location-out: model dla powiatu i uczony BEZ jego obserwacji
cv_przestrzenne <- function(G, k, n_focal = 40, seed = 1) {
  set.seed(seed)                                   # te same powiaty dla każdego k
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

# Wybiera liczbę sąsiadów k dla GW-XGBoost na podstawie błędu walidacji leave-location-out.
wybierz_pasmo <- function(G, siatka = c(30, 60, 100, 150, Inf)) {
  wyn <- data.frame(k = siatka,
                    rmse_cv = vapply(siatka, function(k) cv_przestrzenne(G, k),
                                     numeric(1)))
  zapisz(wyn, "gwxgb_cv_pasmo.csv")
  wyn
}

# Panelowy XGBoost prognozujący przyszły rok. Wszystkie zmienne ekonomiczne
# są opóźnione, aby uniknąć używania informacji z prognozowanego roku.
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

# Specyfikacja determinantów nie zawiera opóźnionej zmiennej zależnej.
# Dzięki temu jej ważność nie jest miarą samej bezwładności depopulacji.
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

# AUC z rang (statystyka Manna-Whitneya): jak dobrze prognoza odróżnia spadek ludności od wzrostu.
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

# Metryki pomocniczej klasyfikacji "czy ludność spadnie" (AUC, czułość, swoistość, F1),
# bo przy ok. 94% spadków sama trafność (accuracy) nic nie mówi.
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
    # przy ~95% obserwacji ze spadkiem accuracy jest mało informatywna
    balanced_accuracy = mean(c(recall, specificity), na.rm = TRUE),
    sensitivity = recall,
    specificity = specificity,
    precision = precision,
    f1 = f1,
    prevalence = mean(y_bin),
    stringsAsFactors = FALSE
  )
}

# Uczy XGBoost przewidywać zmianę ludności (dep) z podanych cech przy danej
# konfiguracji (lista params + nrounds).
xgb_dopasuj <- function(dane, cechy, cfg) {
  xgb.train(params = cfg$params, data = xgb.DMatrix(as.matrix(dane[, cechy]), label = dane$dep),
            nrounds = cfg$nrounds, verbose = 0)
}

# Prognoza z modelu XGBoost jako zwykły wektor liczb (xgboost 3.x zwraca
# wektor ALTREP, którego dplyr nie umie grupować).
xgb_przewidz <- function(model, dane, cechy) {
  as.numeric(predict(model, as.matrix(dane[, cechy, drop = FALSE])))
}

# Uczy XGBoost na danych uczących i prognozuje dane testowe (domyślnie
# konfiguracja modelu prognostycznego).
predykcja_xgb <- function(train, test, cechy, cfg = cfg_prognoza()) {
  xgb_przewidz(xgb_dopasuj(train, cechy, cfg), test, cechy)
}

# Losowe przeszukanie n konfiguracji XGBoost. Każdą uczymy na latach przed rokiem walidacji
# (LATA_STROJENIA), liczbę drzew wybieramy z krzywej błędu walidacyjnego. Zwraca najlepszą konfigurację.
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
    # średnia z lat tylko tam, gdzie wszystkie lata mają krzywą (przed zatrzymaniem)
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

# Wybiera ustawienia XGBoost modelu prognostycznego spośród kilku wariantów na latach 2017-2018,
# czyli przed pierwszym rokiem testowym.
strojenie_xgb_panel <- function(panel, coords = NULL) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  cechy <- P$cechy
  # Okno strojenia kończy się PRZED pierwszym rokiem walidacji kroczącej
  # (2019), żeby wybór hiperparametrów nie widział lat testowych.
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

# Sprawdza przeuczenie XGBoost: porównuje błąd na danych uczących i testowych w walidacji kroczącej
# oraz liczy metryki klasyfikacji spadku ludności.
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

# Porównanie bazowe w walidacji kroczącej: XGBoost, FE, prognoza naiwna ("jak w poprzednim roku")
# i XGBoost z lokalną korektą resztami sąsiadów.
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

    # Korekta lokalna: do prognozy dodajemy średnią resztę z ostatniego roku
    # treningowego u 8 najbliższych powiatów (bez samego powiatu). Reszty są
    # agregowane do poziomu powiatu, żeby indeksy sąsiadów odpowiadały
    # wierszom tabeli reszt (wcześniej mieszano indeksy powiatów i obserwacji).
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

# Model determinantów (bez opóźnionej zmiennej zależnej) w dwóch wariantach:
# XGBoost (nieliniowy) i elastic net (liniowy, ten sam typ co model prognozy).
# Zwraca funkcję przewidującą na ramce danych z kolumnami `cechy`.
MODELE_DET <- c(xgb = "XGBoost determinantów (bez dep_lag)",
                enet = "Elastic net determinantów (bez dep_lag)",
                enet_progi = "Hybryda: elastic net + progi z ALE (XGBoost)")

# Progi z ALE wyznaczane WYŁĄCZNIE na danych uczących: XGBoost determinantów
# -> krzywe ALE -> model łamany. Zostają cechy wyraźnie nieliniowe
# (R² liniowe < 0,9) o niepomijalnym efekcie (rozpiętość ALE > 0,5‰).
progi_ale <- function(train, cechy) {
  m <- xgb_dopasuj(train, cechy, cfg_det_add())
  X <- as.data.frame(train[, cechy])
  zmienne <- c(names(PREDYKTORY_PANEL), cechy_statyczne(train))
  bind_rows(lapply(zmienne, function(v) ocena_nieliniowosci(ale_cecha(m, X, v)))) %>%
    filter(r2_liniowe < 0.9, zakres_efektu > 0.5)
}

# Cecha "łamana" (hinge): max(x - próg, 0); razem z x daje w modelu liniowym
# inne nachylenie przed i po progu.
dodaj_progi <- function(D, progi) {
  for (i in seq_len(nrow(progi))) {
    v <- progi$cecha[i]
    k <- if (v %in% names(D)) v else paste0(v, "_lag1")
    D[[paste0("prog_", v)]] <- pmax(D[[k]] - progi$prog[i], 0)
  }
  D
}

# Dopasowuje model determinantów (bez opóźnionej zmiany ludności): XGBoost, elastic net albo
# elastic net z progami ALE. Zwraca funkcję, która prognozuje dla nowych danych.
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

# Interakcje cech: nastrojony XGBoost determinantów (jeśli strojenie dałoby
# drzewa o głębokości 1, czyli model addytywny, używamy głębokości 3)
# i wartości interakcji SHAP;
# wersje t-1 i t-2 cechy sumujemy w jedną grupę. Najsilniejsze pary (wybrane
# tylko na latach uczących) dodajemy do hybrydy jako iloczyny wycentrowanych
# cech i sprawdzamy w walidacji kroczącej, czy poprawiają prognozę.
xgb_cfg_interakcje <- function() {
  if (cfg_det()$params$max_depth >= 2) return(cfg_det())
  list(params = modifyList(cfg_det()$params, list(max_depth = 3, eta = 0.02,
         min_child_weight = 5, subsample = 0.8, colsample_bytree = 0.8)), nrounds = 350)
}

# Siła interakcji par cech z wartości interakcji SHAP w nastrojonym XGBoost (wersje t-1 i t-2 razem).
ranking_interakcji <- function(train, cechy) {
  cfg <- xgb_cfg_interakcje()
  m <- xgb_dopasuj(train, cechy, cfg)
  I <- predict(m, xgb.DMatrix(as.matrix(train[, cechy])), predinteraction = TRUE)
  I <- I[, cechy, cechy, drop = FALSE]
  g <- sub("_lag[12]$", "", cechy); G <- unique(g[!g %in% c("rok", "x", "y")])
  wiersze <- list()
  for (i in seq_along(G)) for (j in seq_along(G)) if (i < j) {
    a <- which(g == G[i]); b <- which(g == G[j])
    s <- apply(I[, a, b, drop = FALSE], 1, sum) * 2   # phi_ab + phi_ba
    wiersze[[length(wiersze) + 1]] <- data.frame(cecha_a = G[i], cecha_b = G[j], sila = mean(abs(s)))
  }
  glowne <- vapply(G, function(v) { a <- which(g == v); mean(abs(apply(I[, a, a, drop = FALSE], 1, sum))) }, 0)
  r <- bind_rows(wiersze) %>% arrange(desc(sila))
  attr(r, "udzial_interakcji") <- sum(r$sila) / (sum(r$sila) + sum(glowne))
  r
}

# Hybryda z progami ALE rozszerzona o K najsilniejszych interakcji (iloczyny wycentrowanych cech).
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

# Czy dodanie interakcji do hybrydy poprawia prognozę: walidacja krocząca i test DM względem hybrydy.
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

# Ocena modeli determinantów: walidacja krocząca + panelowe testy DM parami.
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
  # panelowy test Diebolda-Mariano: różnica kwadratów błędów A - B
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

# Porównanie ważności cech EN vs XGB (model determinantów).
# Permutacja GRUPOWA: obie wersje opóźnienia cechy (t-1, t-2) permutowane
# razem, bo są silnie skorelowane i model liniowy może dzielić między nie wagę.
# Ważność = wzrost RMSE po permutacji, średnio po latach testowych 2019-2024.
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

# Permutation importance determinantów liczona bez opóźnionej zmiennej zależnej.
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
      # kolumny *_peryferyjne pozostają puste (cała próba to peryferie);
      # zostawione dla zgodności formatu plików wynikowych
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

# Bootstrap lat testowych dla ważności permutacyjnej: przedziały ufności i p-wartości z korektą FDR.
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

# Dane XGBoost z przestrzennymi opóźnieniami: średnie cech k najbliższych sąsiadów z roku t-1.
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

# Czy cechy sąsiadów poprawiają XGBoost: walidacja krocząca modelu bazowego i przestrzennego.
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

# Kwantyl 90% |błędu| XGBoost w walidacji kroczącej: szerokość przedziału
# prognozy porównawczej XGBoost (poszerzana o sqrt(horyzontu)).
q90_bledow_xgb <- function(panel, coords = NULL, lata_testowe = 2019:2024, poziom = 0.90) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  bledy <- walidacja_kroczaca(d, lata_testowe, function(train, test, rok_test)
    data.frame(blad_abs = abs(test$dep - predykcja_xgb(train, test, P$cechy))))
  unname(quantile(bledy$blad_abs, probs = poziom, na.rm = TRUE, type = 8))
}

# Statystyka Moran I z testem permutacyjnym (dwustronnym): czy wartości sąsiadów są do siebie podobne.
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

# Macierz wag k najbliższych sąsiadów, standaryzowana wierszami.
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

# Moran I zmiany ludności i reszt XGBoost w każdym roku testowym: czy w błędach zostaje wzorzec przestrzenny.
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

# Panelowy XGBoost z jednym rokiem testowym (ostatnim) i wczesnym zatrzymaniem na roku walidacyjnym.
uruchom_xgb_panel <- function(panel, coords = NULL) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- P$d
  cechy <- P$cechy

  # Walidacja odpowiada rzeczywistemu zadaniu prognozowania: lata późniejsze
  # nie mogą trafić do zbioru uczącego.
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

  # Uczciwy model odniesienia: liniowy model panelowy z efektami powiatów.
  # Ma dokładnie te same opóźnione informacje co XGBoost i ten sam test czasowy.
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

# lokalne modele + SHAP dla obserwacji danego powiatu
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

# Lokalne testy permutacyjne GW-XGBoost: dla każdego powiatu i cechy wzrost błędu po permutacji
# cechy, p-wartość permutacyjna i korekta FDR.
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

# Random search XGBoost dla testu odporności (ta sama procedura co dla modelu determinantów).
strojenie_xgb_losowe <- function(d, cechy) {
  xgb_random_search(d, cechy, plik = "strojenie_xgb_losowe.csv")
}

# Sieć neuronowa MLP (pakiet nnet) na standaryzowanych cechach; prognoza = średnia z kilku startów.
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

# Losowe przeszukanie liczby neuronów i regularyzacji MLP na latach 2017-2018.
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

# Random Forest: random search (mtry, min.node.size, sample.fraction)
rf_dopasuj <- function(train, test, cechy, cfg, n_drzew = 500) {
  m <- ranger::ranger(x = as.data.frame(train[, cechy]), y = train$dep,
                      num.trees = n_drzew, mtry = min(cfg$mtry, length(cechy)),
                      min.node.size = cfg$min_node_size,
                      sample.fraction = cfg$sample_fraction,
                      seed = 1, num.threads = NTHREAD)
  as.numeric(predict(m, as.data.frame(test[, cechy]))$predictions)
}

# Losowe przeszukanie ustawień Random Forest (mtry, min.node.size, sample.fraction) na latach 2017-2018.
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

# Geographical RF: random search (liczba sąsiadów k, waga modelu lokalnego,
# min.node.size lasów)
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

# XGBoost "within" (hybryda FE): cel i cechy pomniejszone o średnie powiatu z lat uczących;
# prognoza = średnia powiatu + przewidziane odchylenie.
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

# Geographical Random Forest: las lokalny na k najbliższych powiatach zmieszany z lasem globalnym.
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

# Odporność wyboru modelu prognozy. Lata testowe 2019-2024 posłużyły też do
# wyboru modelu, więc jego błąd na tych latach jest lekko optymistyczny.
# (1) wybór zagnieżdżony: w roku r wybieramy model o najniższym średnim RMSE
#     z lat testowych < r i oceniamy go w roku r (błąd całej procedury);
# (2) zbiór odłożony: wybór na latach 2019-2022, ocena na 2023-2024.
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

# Test odporności: 13 modeli w identycznej walidacji kroczącej 2019-2024, test DM względem FE
# z korektą Holma, strojenie hiperparametrów przed okresem testowym i ocena odporności wyboru modelu.
porownanie_modeli_ml <- function(panel, coords, lata_testowe = 2019:2024,
                                 sdm = NULL) {
  P <- przygotuj_dane_xgb_panel(panel, coords)
  d <- dodaj_sr_dep_hist(P$d, panel)
  cechy <- P$cechy
  cechy_sr <- c(cechy, "sr_dep_hist")
  # cechy SDM (W·X, W·y z t-1, sąsiedztwo graniczne) - połączenie XGBoost i SDM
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
  # alpha elastic net wybrana w oknie strojenia (tylko do raportu; w każdym
  # oknie walidacji alpha i lambda dobierane są na 2-3 ostatnich latach uczących)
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
  # alpha i lambda dobierane na 2-3 ostatnich latach uczących (bez mieszania lat)
  pred_enet <- function(train, test, cechy) enet_przewidz(enet_dopasuj(train, cechy), test)
  # Hybryda: progi z ALE wyznaczane na modelu determinantów (XGBoost) WYŁĄCZNIE
  # z lat uczących danego okna, dodane do elastic net jako cechy łamane.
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
  # bezpośrednie porównanie hybrydy z czystym elastic net (bez korekty - jedno
  # z góry zaplanowane porównanie)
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

# ALE (Apley i Zhu 2020) zamiast PDP: przy skorelowanych cechach (np. udział
# 65+ i gęstość) PDP uśrednia po nierealistycznych kombinacjach wartości.
# Zmiana cechy przesuwa jednocześnie jej lag1 i lag2 (poziom zmiennej), żeby
# efekt nie rozkładał się sztucznie między dwa opóźnienia.
# Nieliniowość: R² dopasowania liniowego do krzywej ALE oraz model łamany
# z jednym punktem załamania (próg) - nachylenie przed i po progu.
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

# Ocena kształtu krzywej ALE: R² prostej i model łamany z jednym progiem (gdzie zmienia się nachylenie).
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

# Krzywe ALE wszystkich cech z addytywnego XGBoost determinantów, ich ocena i wykres.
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

# Walidacja losowa zawyża jakość modelu, gdy obserwacje sąsiednich powiatów
# i kolejnych lat są do siebie podobne. Porównujemy trzy schematy:
#  - losowy (10 foldów po obserwacjach) - punkt odniesienia, optymistyczny,
#  - przestrzenny blokowy: 10 zwartych regionów (k-means na centroidach),
#    model nie widzi żadnej obserwacji z testowanego regionu,
#  - przestrzenno-czasowy: uczenie na pozostałych regionach i latach < 2019,
#    test na wyłączonym regionie w latach 2019-2024.
# FE nie uczestniczy - nie może prognozować powiatów nieobecnych w uczeniu.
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

# Etap 2: strojenie XGBoost przed okresem testowym. Ustawia konfiguracje
# modelu prognostycznego, modelu determinantów (random search) i jego wersji
# addytywnej (najlepsza konfiguracja z drzewami o głębokości 1, do progów ALE).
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

# GW-XGBoost: wybór pasma, lokalne ważności SHAP i lokalne testy permutacyjne.
etap_gwxgb <- function(dane) {
  G <- przygotuj_gw(dane$panel, dane$coords)
  message(sprintf("GW-XGBoost: %d powiatów, %d obserwacji", nrow(G$cent), nrow(G$d)))
  cv <- wybierz_pasmo(G)
  k_op <- with(cv[is.finite(cv$k), ], k[which.min(rmse_cv)])   # najlepsze skończone k
  loc <- gwxgb_lokalne(G, k_op)
  zapisz(loc, "gwxgb_lokalne_shap.csv")
  # 99 permutacji: przy 19 minimalne p = 0,05, więc po korekcie FDR żaden test
  # nie mógłby wyjść istotny niezależnie od danych.
  testy <- gwxgb_lokalne_permutacje(G, k_op, n_permutacji = 99)
  zapisz(testy, "gwxgb_lokalne_testy_permutacyjne.csv")
  wykresy_gw(loc, dane$granice)
  list(lokalne = loc, testy = testy, pasmo = k_op)
}

# Etap 4: uczenie maszynowe. Porównanie modeli w walidacji kroczącej 2019-2024,
# model determinantów (ważność cech, progi, interakcje), diagnostyka
# przestrzenna i test odporności 13 modeli. Zwraca wyniki potrzebne prognozie.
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
  # test odporności: inne modele ML vs FE (przed prognozą, bo wskazuje jej model)
  por_ml <- porownanie_modeli_ml(panel, coords, sdm = cechy_sdm(dane$panel_all, dane$granice))
  list(gw = gw, benchmark = benchmark, porownanie_ml = por_ml, q90_xgb = q90_xgb)
}

# Etap 10: nieliniowości (krzywe ALE z addytywnego XGBoost) i walidacja
# przestrzenno-czasowa na blokach regionów.
etap_nieliniowosci_i_walidacja <- function(dane) {
  list(nieliniowosci = analiza_nieliniowosci(dane$panel, dane$coords),
       walidacja = walidacja_przestrzenna(dane$panel, dane$coords, dane$granice))
}
