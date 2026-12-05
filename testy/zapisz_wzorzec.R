# zapis wzorca: Rscript testy/zapisz_wzorzec.R
source("testy/wczytaj_funkcje.R")
wzorzec <- szybka_czesc()
saveRDS(wzorzec, "testy/wyniki_wzorcowe.rds")
cat("Zapisano testy/wyniki_wzorcowe.rds:", paste(names(wzorzec), collapse = ", "), "\n")
