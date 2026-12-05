# =============================================================================
#  Etap 7 i rysunki pomocnicze: wykresy PNG i mapy statyczne (m.in. do plakatu).
# =============================================================================

wykres_trendu <- function(df) {
  tr <- df %>%
    group_by(rok) %>%
    summarise(udzial  = mean(zmiana_ludnosci_1000 < 0, na.rm = TRUE) * 100,
              mediana = median(zmiana_ludnosci_1000, na.rm = TRUE),
              .groups = "drop")

  # druga oś: liniowe przeskalowanie mediany na zakres 0-100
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

# Wykres udziału cech w ważności: elastic net vs XGBoost.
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

# Wykres ważności permutacyjnej XGBoost determinantów z rozrzutem między latami.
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

# Wykres n powiatów o największym prognozowanym ubytku ludności.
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

# Mapy PNG: klasy peryferyjności, prognoza zmiany ludności 2025-2030 i efekt pakietu interwencji.
mapy_statyczne <- function(granice, klasy, ranking, scen) {
  motyw <- theme_void(base_size = 11) +
    theme(legend.position = "right",
          plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "white", colour = NA))

  # (1) klasy peryferyjności - wszystkie 380 powiatów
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

  # (2) prognoza: skumulowana zmiana ludności 2025-2030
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

  # (3) scenariusz łączny: różnica względem prognozy bazowej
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

# Czytelna nazwa cechy do wykresów (np. "udział 65+" zamiast udzial_65_plus).
etykieta <- function(x) {
  lab <- c(PREDYKTORY, PREDYKTORY_DEMOGRAFICZNE,
           miasto = "miasto na prawach pow.", rok = "rok (trend)",
           odl_stolica_km = "odległość od miasta woj.")
  unname(lab[x])
}

# Mapy GW-XGBoost na granicach powiatów (szare = poza próbą peryferyjną).
wykresy_gw <- function(loc, granice) {
  loc <- loc %>% mutate(cecha_et = etykieta(cecha))
  tlo <- granice[, "geometry"]
  motyw <- theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold", margin = margin(b = 12)),
          plot.background = element_rect(fill = "white", colour = NA))

  # (1) lokalna ważność każdej cechy (bez trendu rocznego)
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

  # (2) dominujący czynnik oraz (3) najważniejszy czynnik poza starzeniem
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

# Wykresy i tabela artefaktów zmian granic: ile obserwacji poprawiono w każdym roku
# i jak zmienił się rozkład zmiany ludności po poprawce.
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

# Etap 7: statyczne mapy klas, prognozy i scenariusza pakietowego (PNG).
etap_mapy <- function(dane, prognoza, scenariusze) {
  mapy_statyczne(dane$granice, dane$klasy, prognoza$ranking, scenariusze)
}
