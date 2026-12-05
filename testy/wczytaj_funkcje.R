# wczytanie funkcji analizy bez uruchamiania jej
src <- sub("^URUCHOM_ANALIZE <- TRUE", "URUCHOM_ANALIZE <- FALSE", readLines("analiza_peryferyjnosc.R"))
plik <- tempfile(fileext = ".R"); writeLines(src, plik)
suppressMessages(suppressWarnings(source(plik)))
source("testy/szybka_czesc.R")
