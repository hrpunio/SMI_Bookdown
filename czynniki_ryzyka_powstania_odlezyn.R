# 1. Instalacja i wczytanie potrzebnego pakietu (uruchom install.packages tylko raz)
# install.packages("epitools")
# install.packages("epitools", repos = "https://cran.r-universe.dev")
library(epitools)

# 2. Wczytanie danych (podmień ścieżkę i nazwę pliku na swoją)
# Jeśli masz plik CSV:
# Dane są stąd: https://data.mendeley.com/datasets/zbd4vjmzsy/3
dane <- read.csv("data_set_icu_pressure_injury_factor_pl.csv", sep = ";", header = TRUE)
# Jeśli masz plik Excel (.xlsx), użyj pakietu readxl:
# library(readxl)
# dane <- read_excel("sciezka_do_pliku.xlsx")

# --- PRZYGOTOWANIE ZMIENNYCH ---
# Podmień nazwy kolumn na dokładne nazwy z Twojego pliku!
# Zakładamy, że wiek to kolumna "Age", a odleżyna to "Lesion" (zakodowana jako 0 = Nie, 1 = Tak)

# Opcjonalnie: wykluczenie pacjentów z odleżyną przy przyjęciu (jeśli masz taką kolumnę, np. Ulcer_admission == 0)
# dane <- subset(dane, Ulcer_admission == 0)

# 3. Wyznaczenie progów tercyli (33.3% i 66.7% percentyl)
progi <- quantile(dane$wiek, probs = c(0, 1/3, 2/3, 1), na.rm = TRUE)
print("Granice tercyli wieku:")
print(progi)

# Podział wieku na 3 grupy tercylowe (T1 = najmłodsi jako grupa referencyjna)
dane$wiek_tercyle <- cut(dane$wiek,
                         breaks = progi,
                         include.lowest = TRUE,
                         labels = c("T1 (najmłodsi)", "T2 (średni)", "T3 (najstarsi)"))

# 4. Budowa tablicy wielodzielnej 3 x 2
# Ważne: w pakiecie epitools układ dla RR/OR wymaga:
# Wiersze: grupy narażenia (od referencyjnej T1 w dół)
# Kolumny: 1. kolumna = BRAK odleżyny (0), 2. kolumna = ODLEŻYNA (1)
#factor(dane$lddindegenza, levels = c(0,1))
tablica <- table(dane$wiek_tercyle,
                 factor(dane$odlezyna, levels = c('NO', 'SI'),
                        labels = c("Brak", "Odleżyna")))
print("Tablica wielodzielna 3 x 2:")
print(tablica)

# Procentowy udział odleżyn w każdym tercylu
print("Odsetek odleżyn w grupach (%):")
print(round(prop.table(tablica, margin = 1) * 100, 1))

# 5. Testy istotności statystycznej
# Standardowy test chi-kwadrat Pearsona
chi_test <- chisq.test(tablica)
print(chi_test)

# Test chi-kwadrat dla trendu (Cochrana-Armitage'a) - sprawdza czy ryzyko rośnie wraz z tercylem
trend_test <- prop.trend.test(x = tablica[, "Odleżyna"], n = rowSums(tablica))
print(trend_test)

# 6. Obliczenie Ryzyka Względnego (RR) i Ilorazu Szans (OR) względem T1
# T1 jest bazą porównań
wyniki_RR <- riskratio(tablica)
print("Ryzyko względne (RR) z 95% CI:")
print(wyniki_RR$measure)

wyniki_OR <- oddsratio(tablica)
print("Iloraz szans (OR) z 95% CI:")
print(wyniki_OR$measure)

## koniec

# 1. Wczytanie danych z pliku CSV
# Uwaga: Jeśli separatorem jest średnik, użyj read.csv2("dane.csv")
dane <- read.csv2("data_set_icu_pressure_injury_factor_pl.csv", stringsAsFactors = TRUE)

# 2. Definicja zmiennej zależnej oraz listy czynników ryzyka
zmienna_zalezna <- "odlezyna"
czynniki <- c("cukrzyca", "sztuczne_odzywianie", "plec")

# 3. Funkcja obliczająca statystyki dla pojedynczego czynnika
analizuj_czynnik <- function(czynnik, df_dane, cel) {
  # Utworzenie tablicy kontyngencji
  tablica <- table(df_dane[[czynnik]], df_dane[[cel]])

  # Test chi-kwadrat Pearsona (correct = FALSE wyłącza poprawkę Yatesa,
  # co zapewnia pełną zgodność wzorów dla phi i V Craméra)
  test <- chisq.test(tablica, correct = FALSE)

  chi2 <- as.numeric(test$statistic)
  df_val <- as.numeric(test$parameter)
  p_val <- as.numeric(test$p.value)
  n <- sum(tablica)

  # Obliczenie współczynnika fi (tylko dla tablic 2x2)
  if (nrow(tablica) == 2 && ncol(tablica) == 2) {
    phi <- sqrt(chi2 / n)
  } else {
    phi <- NA
  }

  # Obliczenie współczynnika V Craméra
  k <- min(nrow(tablica), ncol(tablica))
  v_cramer <- sqrt(chi2 / (n * (k - 1)))

  # Zwrócenie wyników jako jednowierszowa ramka danych
  data.frame(
    Czynnik = czynnik,
    Chi2 = round(chi2, 4),
    df = df_val,
    p = round(p_val, 4),
    Phi = round(phi, 4),
    V_Cramera = round(v_cramer, 4),
    stringsAsFactors = FALSE
  )
}

# 4. Wykonanie analizy dla wszystkich czynników i połączenie w jedną tabelę
wyniki_lista <- lapply(czynniki, analizuj_czynnik, df_dane = dane, cel = zmienna_zalezna)
tabela_wynikow <- do.call(rbind, wyniki_lista)

# 5. Wyświetlenie ostatecznej tabeli
print(tabela_wynikow, row.names = FALSE)
