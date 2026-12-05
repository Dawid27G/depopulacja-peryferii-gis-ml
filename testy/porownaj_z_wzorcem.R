# Uruchamia szybką część i sprawdza, czy obiekty są identyczne z wzorcowymi
# (testy/wyniki_wzorcowe.rds). Uruchomienie: Rscript testy/porownaj_z_wzorcem.R
source("testy/wczytaj_funkcje.R")
nowe <- szybka_czesc()
wzorzec <- readRDS("testy/wyniki_wzorcowe.rds")
pola_testu <- c("statistic", "parameter", "p.value")
wynik <- vapply(names(wzorzec), function(n) {
  if (n == "hausman") identical(unclass(nowe[[n]])[pola_testu], unclass(wzorzec[[n]])[pola_testu])
  else identical(nowe[[n]], wzorzec[[n]])
}, logical(1))
for (n in names(wynik)) cat(sprintf("%-12s %s\n", n, if (wynik[[n]]) "identyczne" else "RÓŻNE"))
if (!all(wynik)) {
  for (n in names(wynik)[!wynik]) { cat("\nRóżnica w", n, ":\n"); print(all.equal(nowe[[n]], wzorzec[[n]])) }
  quit(status = 1)
}
cat("Wszystkie obiekty identyczne z wzorcem.\n")
