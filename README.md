# Mapa przyszłości regionów: depopulacja powiatów peryferyjnych (GIS + ML)

Prognoza depopulacji powiatów peryferyjnych w Polsce do 2030 r. z wykorzystaniem GIS, uczenia maszynowego
i ekonometrii przestrzennej. Projekt zespołu ID-1362.

**[Interaktywny raport](https://dawid27g.github.io/depopulacja-peryferii-gis-ml/)**: mapy, wykresy i symulator
interwencji działają w przeglądarce, bez instalowania czegokolwiek.

![Prognoza zmiany ludności powiatów peryferyjnych 2025–2030](outputs/mapa_prognoza_2030.png)

## Pytanie badawcze

Czy wzrost peryferyjności powiatu (niski dochód, słaby rynek pracy, starzenie się ludności, słabsza dostępność
usług i większa odległość od ośrodków) wiąże się z szybszym odpływem mieszkańców? Jak zmieni się ludność
powiatów peryferyjnych do 2030 r. i co mogłoby ten proces spowolnić?

## Główne wyniki

<!-- Liczby oznaczone komentarzem [W1]–[W10] pochodzą z wyników analizy (outputs/).
     Po każdym przeliczeniu sprawdź je według listy w komentarzach. -->

- **Prognoza:** powiaty peryferyjne (127 z 380<!-- [W1] outputs/klasy_peryferyjnosci.csv: liczba klasa=="peryferyjne" / liczba wierszy -->) stracą do 2030 r. średnio ok. **4,6%**<!-- [W2] outputs/prognoza_porownanie_modeli.csv: srednia_zmiana_2025_2030_pct, wiersz "Elastic net (główna)" --> mieszkańców.
  Najbardziej zagrożone są powiaty hajnowski, hrubieszowski, siemiatycki, krasnostawski i kętrzyński<!-- [W3] outputs/ranking_ryzyka_depopulacji_2030.csv: pierwsze 5 wierszy, nazwa_powiatu -->, głównie
  wzdłuż wschodniej granicy. Wynik nie zależy od założenia o trendzie cech ani od cechy czasu (analizy wrażliwości
  w raporcie). Prognozy długoterminowe z przeszłości bywały zbyt optymistyczne, co raport opisuje przy przedziałach.
- **Wybór modelu:** spośród 13<!-- [W4] outputs/porownanie_modeli_ml.csv: liczba modeli bez "poprzedni rok" --> modeli porównanych w walidacji kroczącej 2019–2024 najniższy średni błąd ma
  **elastic net**<!-- [W5] outputs/porownanie_modeli_ml.csv: pierwszy wiersz (najniższe rmse_srednie); istotność: dm_p_holm < 0,05 i dm_srednia_roznica < 0 -->. Jest istotnie lepszy od panelowego modelu efektów stałych (test Diebolda-Mariano z korektą
  Holma). XGBoost, Random Forest, sieć neuronowa i modele geograficzne nie są lepsze nawet po strojeniu.
  Między czołowymi modelami różnice są jednak mniejsze niż wpływ wstrząsów rocznych (COVID, uchodźcy),
  więc przy 6 latach testowych nie da się ich wiarygodnie uszeregować. Na odłożonych latach 2023–2024
  elastic net był istotnie gorszy od FE<!-- [W6] outputs/wybor_modelu_testy.csv: wiersz "Elastic net vs FE panelowy (2023-2024)", znak srednia_roznica i p; rok 2023: outputs/porownanie_modeli_ml_predykcje.csv -->, głównie przez słaby rok 2023 (szczegóły w raporcie).
- **Czynniki:** największy efekt ma **starzenie się ludności**. Działa progowo: najsilniej do ok. 19%<!-- [W7] outputs/nieliniowosci_ocena.csv: prog, cecha udzial_65_plus --> osób 65+.
  Liczy się też odległość od miasta wojewódzkiego (do ok. 41 km<!-- [W8] outputs/nieliniowosci_ocena.csv: prog, cecha odl_stolica_km -->), bezrobocie i gęstość zaludnienia.
- **Scenariusze:** pakiet interwencji hamuje depopulację o ok. 0,4‰<!-- [W9] outputs/scenariusze_podsumowanie.csv: sredni_efekt_1000_rocznie, "pakiet łączny", model Hybryda --> rocznie (istotnie w bootstrapie blokowym
  po powiatach), ale jej nie odwraca. Spadek bezrobocia o 2 pp i skrócenie dystansu do miasta wojewódzkiego o 20%
  są istotne przy progach stałych, a na granicy istotności (p ≈ 0,06<!-- [W10] outputs/scenariusze_bootstrap.csv: p_bootstrap dla "bezrobocie -2 pp" i "dostępność: odległość −20%"; istotne przy wariancie "progi stałe", p w wariancie "progi szacowane" -->) po uwzględnieniu niepewności progów.

Pełny opis metod, testów i ograniczeń jest w raporcie.

## Metody

| Pytanie | Model |
|---|---|
| Jak zmieni się ludność do 2030 r.? | elastic net z doborem α i λ w czasie (walidacja ex ante), przedziały z kalibracji według horyzontu |
| Jakie czynniki i w którą stronę? | pooled OLS, panel FE, przestrzenny model Durbina (SDM) |
| Gdzie są progi i nieliniowości? | XGBoost + krzywe ALE |
| Czy mechanizm różni się w przestrzeni? | GW-XGBoost (lokalne SHAP, testy permutacyjne z FDR) |
| Co dałyby interwencje? | hybryda: elastic net + progi z ALE, istotność z bootstrapu |

Wszystkie porównania modeli używają walidacji kroczącej (uczenie na latach wcześniejszych, test na
2019–2024). Hiperparametry są strojone wyłącznie na latach 2017–2018. Artefakty zmian granic administracyjnych
wykrywane są z bilansu ludności (zmiana ludności ≠ przyrost naturalny + saldo migracji).

## Struktura repozytorium

| Plik / folder | Zawartość |
|---|---|
| `analiza.R` | plik główny: wczytuje etapy z folderu `R/` i uruchamia je po kolei |
| `R/00_ustawienia.R` | pakiety, ścieżki, stałe metody i wspólne narzędzia (zapis, walidacja krocząca, test DM) |
| `R/01_dane.R` | wczytanie i czyszczenie danych, korekta powiatów jednoimiennych, artefakty granic, klasyfikacja |
| `R/02_ekonometria.R` | pooled OLS, panel FE, ekonometria przestrzenna (SAR, SEM, SDM) |
| `R/03_ml.R` | XGBoost, porównanie 13 modeli, ważność cech, progi ALE, interakcje, GW-XGBoost |
| `R/04_prognoza.R` | elastic net, prognoza do 2030 z przedziałami, ranking ryzyka, porównanie klas, typologia |
| `R/05_scenariusze.R` | scenariusze interwencji i ich istotność (bootstrap) |
| `R/06_mapy.R` | rysunki i mapy PNG |
| `testy/` | kontrola, czy zmiany w kodzie nie zmieniają wyników szybkiej części analizy |
| `RAPORT_ANALIZA_PERYFERYJNOSC.Rmd` | źródło raportu (R Markdown) |
| `RAPORT_ANALIZA_PERYFERYJNOSC.html` | wygenerowany interaktywny raport |
| `outputs/` | tabele (CSV) i rysunki (PNG) generowane przez skrypt, z których korzysta raport |
| `dataset.xlsx`, `dataset_demografia_depopulacja.xlsx`, `dml_panel_ml.csv` | dane panelowe powiatów |
| `korekta_powiaty_jednoimienne_bdl.csv` | poprawne dane 20 powiatów jednoimiennych z BDL GUS |
| `powiaty.geojson`, `centroidy_powiatow.csv`, `powiaty_mapowanie_kodow.csv` | granice i centroidy powiatów |
| `PAKIETY_R.txt` | lista pakietów R z wersjami |

## Jak uruchomić

Wymagany R ≥ 4.4. Brakujące pakiety (lista w `PAKIETY_R.txt`) instalują się automatycznie przy pierwszym
uruchomieniu. W folderze repozytorium:

```
Rscript analiza.R
Rscript -e "rmarkdown::render('RAPORT_ANALIZA_PERYFERYJNOSC.Rmd')"
```

W RStudio wystarczy otworzyć `analiza.R` i kliknąć **Source** (albo Command+A, Command+Enter). Po zakończeniu
wszystkie wyniki pośrednie są dostępne w panelu Environment.

Pełny przebieg trwa od ok. 20 minut (Rscript) do ok. 50 minut (RStudio), zależnie od komputera: najdłużej
liczą się random search XGBoost, bootstrap scenariuszy i GW-XGBoost. Sam raport renderuje się z gotowych
plików w `outputs/` w ok. minutę.

**Nauka i praca nad fragmentem.** Ustaw `URUCHOM_ANALIZE <- FALSE` na górze `analiza.R`: uruchomienie pliku
wczyta wtedy tylko funkcje. Etapy można potem wywoływać po kolei, np. `dane <- etap_dane()`.

**Kontrola zmian w kodzie.** `Rscript testy/porownaj_z_wzorcem.R` (ok. 1 min) sprawdza, czy wczytanie danych,
klasyfikacja i modele FE dają wyniki identyczne z zapisanym wzorcem (`testy/wyniki_wzorcowe.rds`).

## Dane

- Wskaźniki społeczno-gospodarcze i demograficzne powiatów, lata 2010–2024: GUS, Bank Danych Lokalnych (BDL).
- Granice powiatów: Państwowy Rejestr Granic (PRG), GUGiK.

## Licencja

Kod: MIT (plik `LICENSE`). Dane pochodzą ze źródeł publicznych i podlegają ich warunkom.
