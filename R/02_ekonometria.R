# =============================================================================
#  Etapy 3 i 9: ekonometria. Determinanty depopulacji w modelach pooled OLS i panel FE
#  (z testem Hausmana), analiza wrażliwości na braki danych o lekarzach oraz ekonometria
#  przestrzenna (SAR, SEM, SDM i pokrewne) na wszystkich powiatach.
# =============================================================================

# Predyktory wchodzą do regresji z OPÓŹNIENIEM t-1. Wersja jednoczesna była
# obciążona mechanicznie: gęstość zaludnienia = ludność / powierzchnia, a firmy,
# dochody i lekarze są liczone per capita, więc zmiana ludności w roku t
# zmienia je w tym samym roku "z definicji" (stąd beta gęstości +6 w FE).
# Gęstość wchodzi w logarytmie (silna prawoskośność).
przygotuj_macierz <- function(df) {
  d <- df %>%
    arrange(kod_powiatu, rok) %>%
    group_by(kod_powiatu) %>%
    mutate(gestosc_zaludnienia = log(gestosc_zaludnienia),
           across(all_of(names(PREDYKTORY_PANEL)), ~ dplyr::lag(.x, 1))) %>%
    ungroup() %>%
    select(all_of(c(names(PREDYKTORY_PANEL), "dep", "kod_powiatu", "rok", "miasto"))) %>%
    drop_na()
  # standaryzacja predyktorów -> współczynniki porównywalne
  for (nm in names(PREDYKTORY_PANEL)) d[[paste0(nm, "_z")]] <- as.numeric(scale(d[[nm]]))
  list(d = d, zpreds = paste0(names(PREDYKTORY_PANEL), "_z"))
}

# Pooled OLS z efektami stałymi lat i SE klastrowanymi po powiecie
regresja_laczna <- function(d, zpreds) {
  # "miasto" jest stałe w próbie peryferyjnej (same powiaty ziemskie) - wtedy
  # nie wchodzi do modelu zamiast dawać współczynnik NA.
  rhs <- if (n_distinct(d$miasto) > 1) c(zpreds, "miasto") else zpreds
  f <- as.formula(paste("dep ~", paste(rhs, collapse = " + "), "| rok"))
  feols(f, data = d, cluster = ~kod_powiatu)
}

# Panel FE (powiat + rok) z błędami klastrowanymi po powiecie oraz test Hausmana FE vs RE.
modele_panelowe <- function(d, zpreds) {
  rhs <- paste(zpreds, collapse = " + ")

  # FE dwukierunkowe (powiat + rok), SE klastrowane po powiecie
  fe <- feols(as.formula(paste("dep ~", rhs, "| kod_powiatu + rok")),
              data = d, cluster = ~kod_powiatu)

  # Hausman FE vs RE (plm): identyczna specyfikacja w obu modelach,
  # efekty czasu jako dummies, efekt powiatu: within vs random.
  pd   <- pdata.frame(as.data.frame(d), index = c("kod_powiatu", "rok"))
  f_pl <- as.formula(paste("dep ~", rhs, "+ factor(rok)"))
  fe_p <- plm(f_pl, data = pd, model = "within")
  re_p <- plm(f_pl, data = pd, model = "random")
  list(fe = fe, haus = phtest(fe_p, re_p))
}

# Prognoza z panelowego modelu FE uczonego na danych uczących (efekt stały powiatu + predyktory).
predykcja_fe <- function(train, test, cechy) {
  # cechy stałe w czasie są pochłaniane przez efekt stały powiatu
  cechy_fe <- setdiff(cechy, c("x", "y", "odl_stolica_km"))
  formula_fe <- as.formula(paste(
    "dep ~", paste(cechy_fe, collapse = " + "), "| kod_powiatu"
  ))
  model <- fixest::feols(formula_fe, data = train)
  as.numeric(predict(model, newdata = test))
}

# Pełny panel 380 powiatów (zbalansowany), sąsiedztwo graniczne (queen)
# z powiaty.geojson, macierz W standaryzowana wierszami. Ta sama specyfikacja
# co FE: predyktory z t-1, standaryzowane, efekty stałe powiatu i roku
# (wszystkie modele przestrzenne są wersjami "FE": model = "within", twoways).
# Nazewnictwo splm: "lambda" = opóźnienie przestrzenne y (rho w podręcznikach),
# "rho" = autokorelacja błędu (lambda w podręcznikach) - w wynikach ujednolicone.
# Sąsiedztwo graniczne (queen) dla podanych kodów, w kolejności `kody`.
# Układ PL-1992 (płaski): bez geometrii sferycznej s2, która odrzuca drobne
# błędy topologii w granicach z geoportalu. Powiat bez sąsiada (wyspa)
# dostaje najbliższy powiat jako sąsiada.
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

# Cechy w stylu SDM dla modeli ML: średnie z SĄSIADÓW GRANICZNYCH (wszyscy
# sąsiedzi, także spoza peryferii) z roku t-1 dla predyktorów (W·X) i zmiany
# ludności (W·y). Wartości z t-1 są znane w chwili prognozy - brak wycieku.
# Średnia liczona po sąsiadach z dostępnymi danymi.
cechy_sdm <- function(panel_all, granice) {
  kody <- sort(intersect(unique(panel_all$kod_powiatu), granice$kod_powiatu))
  A <- (sasiedztwo_graniczne(kody, granice)$Wm > 0) * 1
  zmienne <- c(names(PREDYKTORY_PANEL), "dep")
  lata <- sort(unique(panel_all$rok))
  wynik <- bind_rows(lapply(lata, function(r) {
    dr <- panel_all %>% filter(rok == r)
    out <- data.frame(kod_powiatu = kody, rok = r + 1)   # wartość z r -> cecha dla r+1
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

# Ekonometria przestrzenna na zbalansowanym panelu wszystkich powiatów: Moran I reszt FE,
# testy LM, modele SAR, SEM, SARAR, SDM, SDEM z efektami stałymi, test Walda SDM vs SAR
# i efekty bezpośrednie/pośrednie. Wyniki trafiają do outputs/przestrzenne_*.csv.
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

  # przestrzenne opóźnienia predyktorów WX (rok po roku; kolejność = kody)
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

  # (1) Moran I reszt FE (powiat + rok) w każdym roku - test dwustronny,
  # bo zależność może być ujemna
  fe <- feols(as.formula(paste("dep ~", paste(m$zpreds, collapse = " + "),
                               "| kod_powiatu + rok")), data = d)
  d$reszta_fe <- resid(fe)
  moran_fe <- bind_rows(lapply(lata, function(r) {
    t <- spdep::moran.test(d$reszta_fe[d$rok == r], lw, alternative = "two.sided")
    data.frame(rok = r, moran_i = unname(t$estimate[1]), p = t$p.value)
  }))

  # (2) testy LM dla panelu z efektami stałymi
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

  # (3) estymacja ML panelowych modeli przestrzennych z efektami stałymi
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

  # (4) test Walda: czy SDM redukuje się do SAR (wszystkie theta = 0)?
  wald <- tryCatch({
    mod <- modele$SDM
    b <- mod$coefficients; V <- as.matrix(mod$vcov)
    # splm nie nadaje nazw macierzy kowariancji; bez parametru lambda,
    # jeśli ten jest przechowywany osobno (arcoef)
    nm_v <- if (nrow(V) == length(b)) names(b) else setdiff(names(b), "lambda")
    dimnames(V) <- list(nm_v, nm_v)
    th <- intersect(wx, nm_v)
    stat <- as.numeric(t(b[th]) %*% solve(V[th, th]) %*% b[th])
    data.frame(test = "Wald: theta (WX) = 0, SDM -> SAR", chi2 = stat,
               df = length(th), p = pchisq(stat, length(th), lower.tail = FALSE))
  }, error = function(e) { message("Wald SDM: ", conditionMessage(e)); NULL })

  # (5) efekty bezpośrednie / pośrednie / całkowite (LeSage & Pace 2009)
  # SAR: S = (I - rho W)^-1, bezpośredni = beta * śr(diag S), całkowity = beta/(1-rho)
  # SDM: bezpośredni = beta * śr(diag S) + theta * śr(diag S W),
  #      całkowity = (beta + theta)/(1-rho)
  # Istotność: Monte Carlo, 500 losowań z niezależnych rozkładów normalnych
  # oszacowań (przybliżenie; spatialreg::impacts nie obsługuje obiektów splm).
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

# Uzupełnia brakujące lata liczby lekarzy interpolacją liniową w obrębie powiatu (tylko do analizy wrażliwości).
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
          # Tylko pojedyncza luka pomiędzy dwiema obserwacjami
          # tego samego powiatu; braków na krańcach szeregu nie uzupełniamy.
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

# Sprawdza, czy wynik FE zmienia się, gdy brakujące dane o lekarzach uzupełnimy interpolacją.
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

# Zapisuje współczynniki pooled OLS i FE z błędami standardowymi i R².
zapisz_wspolczynniki <- function(pooled, fe) {
  wsp_tab <- function(model, nazwa, r2) data.frame(
    model = nazwa, zmienna = sub("_z$", "", names(coef(model))),
    beta = unname(coef(model)), se = unname(se(model)),
    p = unname(pvalue(model)), r2 = r2)
  zapisz(rbind(wsp_tab(pooled, "pooled OLS", r2(pooled, "r2")),
               wsp_tab(fe, "FE (powiat + rok)", r2(fe, "wr2"))),
         "wspolczynniki_regresji.csv")
}

# Etap 3: determinanty depopulacji w modelach pooled OLS i panel FE
# (z testem Hausmana) oraz wykres trendu depopulacji.
etap_ekonometria <- function(dane) {
  pooled <- regresja_laczna(dane$d, dane$zpreds)
  pan <- modele_panelowe(dane$d, dane$zpreds)
  wykres_trendu(dane$panel)
  zapisz_wspolczynniki(pooled, pan$fe)
  list(pooled = pooled, fe = pan$fe, hausman = pan$haus)
}

# Etap 9: ekonometria przestrzenna na wszystkich powiatach (testy LM, SAR,
# SEM, SARAR, SDM, SDEM, efekty bezpośrednie i pośrednie).
etap_ekonometria_przestrzenna <- function(dane) {
  ekonometria_przestrzenna(dane$panel_all, dane$granice)
}
