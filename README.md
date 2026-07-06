# NASA NEO — klasyfikacja obiektów hazardous

Projekt z **Pracowni Analizy Danych** (studia licencjackie, UG).

Analiza ~90 tys. obiektów NASA Near Earth Objects: klasyfikacja `hazardous` vs `non-hazardous` z wykorzystaniem regresji logistycznej, LASSO i PCR.

## Pliki

| Plik | Opis |
|------|------|
| `neo.csv` | Dane NASA NEO |
| `baza.R` | Przygotowanie danych, balansowanie klas, podział train/test |
| `wykresy_dane.R` | EDA — histogramy, boxploty, korelacje |
| `regresja_logistyczna.R` | Model regresji logistycznej |
| `lasso.R` | Model LASSO (glmnet) |
| `pcr.R` | Model PCR |
| `projekt01.pdf` | Raport z wynikami i porównaniem modeli |

## Uruchomienie

W R ustaw working directory na folder projektu, potem uruchom skrypty **w tej kolejności**:

```r
source("baza.R")
source("wykresy_dane.R")
source("regresja_logistyczna.R")
source("lasso.R")
source("pcr.R")
```

Wymagane pakiety: `readr`, `glmnet`, `grpreg`, `ggplot2`, `MASS`, `dplyr`, `caret`, `viridis`, `pls`, `reshape2`, `ggpubr`.

## Wyniki (zbiór testowy)

| Model | Accuracy | Sensitivity |
|-------|----------|-------------|
| Regresja logistyczna | 85,6% | 93,1% |
| LASSO | 86,2% | 95,3% |
| PCR | 85,8% | 98,8% |
