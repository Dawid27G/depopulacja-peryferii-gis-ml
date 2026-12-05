# Zapisuje wyniki wzorcowe szybkiej części do testy/wyniki_wzorcowe.rds.
# Uruchomienie z folderu projektu: Rscript testy/zapisz_wzorzec.R
URUCHOM_ANALIZE <- FALSE
src <- sub("^URUCHOM_ANALIZE <- TRUE", "URUCHOM_ANALIZE <- FALSE", readLines("analiza_peryferyjnosc.R"))
plik <- tempfile(fileext = ".R"); writeLines(src, plik)
suppressMessages(suppressWarnings(source(plik)))
source("testy/szybka_czesc.R")
wzorzec <- szybka_czesc()
saveRDS(wzorzec, "testy/wyniki_wzorcowe.rds")
cat("Zapisano testy/wyniki_wzorcowe.rds:", paste(names(wzorzec), collapse = ", "), "\n")
