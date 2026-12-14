# Funkcje do analizy temperatury.
# Korzystają z nich prezentacja (prezentacja/prezentacja.Rmd) i aplikacja (app/mod_temperatura.R).

library(dplyr)
library(trend)   # mk.test() - test Manna-Kendalla


# ---- 1. Wczytanie danych -----------------------------------------------------

# Wczytuje dane dobowe. Jeśli nie ma pliku dane/pogoda.rds,
# bierze plik dane/cleaned_data.rds ze skryptu czyszczącego.
wczytaj_dane <- function(plik = "dane/pogoda.rds") {
  if (!file.exists(plik)) {
    plik <- file.path(dirname(plik), "cleaned_data.rds")
  }
  dane <- readRDS(plik)

  # jeśli kolumny mają nazwy z pakietu climate, zmieniamy je na nasze
  if ("station" %in% names(dane)) {
    dane <- dane |>
      rename(stacja = station, data = date, rok = yy, miesiac = mm,
             tmax = tmax_daily, tmin = tmin_daily, tsr = t2m_mean_daily,
             opad = rr_daily, snieg = snowcover_height)
  }
  dane
}


# ---- 2. Dane roczne ----------------------------------------------------------

# Z danych dobowych robi tabelę: jedna stacja i jeden rok w wierszu.
#   dzień upalny: tmax >= 30 °C
#   dzień mroźny: tmax <  0 °C
dane_roczne <- function(dane) {
  dane |>
    group_by(stacja, rok) |>
    summarise(
      liczba_dni   = n(),
      temp_srednia = mean(tsr, na.rm = TRUE),
      temp_max     = mean(tmax, na.rm = TRUE),
      temp_min     = mean(tmin, na.rm = TRUE),
      dni_upalne   = sum(tmax >= 30, na.rm = TRUE),
      dni_mrozne   = sum(tmax < 0, na.rm = TRUE),
      .groups = "drop"
    ) |>
    filter(liczba_dni >= 365)   # tylko pełne lata
}

# Nazwy wskaźników do wykresów i do listy wyboru w aplikacji
WSKAZNIKI <- c(
  "Średnia roczna temperatura (°C)"            = "temp_srednia",
  "Średnia roczna temperatura maksymalna (°C)" = "temp_max",
  "Średnia roczna temperatura minimalna (°C)"  = "temp_min",
  "Liczba dni upalnych (tmax >= 30 °C)"        = "dni_upalne",
  "Liczba dni mroźnych (tmax < 0 °C)"          = "dni_mrozne"
)

# Zwraca opis wskaźnika, np. "temp_srednia" -> "Średnia roczna temperatura (°C)"
opis_wskaznika <- function(zmienna) {
  names(WSKAZNIKI)[WSKAZNIKI == zmienna]
}


# ---- 3. Trend ----------------------------------------------------------------

# Trend jednej serii: regresja liniowa i test Manna-Kendalla.
# Trend podajemy na dekadę (10 lat), bo tak zwykle podaje się zmiany klimatu.
policz_trend <- function(rok, wartosc) {
  # gdy wartość się nie zmienia (np. 0 dni upalnych co roku), testu nie policzymy
  if (sd(wartosc) == 0) {
    return(data.frame(trend_na_dekade = NA, p_regresja = NA,
                      r2 = NA, p_mann_kendall = NA))
  }

  model <- lm(wartosc ~ rok)
  podsumowanie <- summary(model)
  mk <- mk.test(wartosc)   # wartości muszą być ułożone od najstarszego roku

  data.frame(
    trend_na_dekade = 10 * coef(model)[["rok"]],
    p_regresja      = podsumowanie$coefficients["rok", "Pr(>|t|)"],
    r2              = podsumowanie$r.squared,
    p_mann_kendall  = mk$p.value
  )
}

# p-value do tekstu: "p = 0.012", a bardzo małe wartości jako "p < 0.001"
pokaz_p <- function(p) {
  ifelse(p < 0.001, "p < 0.001", paste("p =", round(p, 3)))
}

# Trend dla kilku stacji naraz (pętla for po stacjach).
trendy_stacji <- function(roczne, stacje, zmienna = "temp_srednia") {
  wynik <- data.frame()
  for (s in stacje) {
    d <- roczne[roczne$stacja == s, ]
    wynik <- rbind(wynik, data.frame(stacja = s, policz_trend(d$rok, d[[zmienna]])))
  }
  wynik
}


# ---- 4. Porównanie dwóch okresów -------------------------------------------

# Dodaje kolumnę "okres": np. "1966-1995" albo "1996-2023".
dodaj_okres <- function(roczne, rok_podzialu = 1995) {
  okres1 <- paste0(min(roczne$rok), "-", rok_podzialu)
  okres2 <- paste0(rok_podzialu + 1, "-", max(roczne$rok))
  roczne$okres <- ifelse(roczne$rok <= rok_podzialu, okres1, okres2)
  roczne
}

# Porównanie średnich w dwóch okresach:
#   1. normalność w każdym okresie   - test Shapiro-Wilka
#   2. równość wariancji             - test Bartletta
#   3. jeśli rozkłady są normalne    - test t-Studenta
#      jeśli nie                     - test Wilcoxona (nieparametryczny)
porownaj_okresy <- function(wartosc, okres) {
  p_normalnosc <- tapply(wartosc, okres, function(x) shapiro.test(x)$p.value)
  p_wariancje  <- bartlett.test(wartosc, okres)$p.value

  if (all(p_normalnosc > 0.05)) {
    test <- t.test(wartosc ~ okres, var.equal = (p_wariancje > 0.05))
  } else {
    test <- wilcox.test(wartosc ~ okres, exact = FALSE)
  }

  list(
    srednie      = tapply(wartosc, okres, mean),
    p_normalnosc = p_normalnosc,
    p_wariancje  = p_wariancje,
    test         = test
  )
}


# ---- 5. Wykresy (grafika podstawowa R) ---------------------------------------
# Każda funkcja dostaje dane jednej stacji (wiersze z dane_roczne()).

# Seria roczna z linią trendu (czerwona linia = regresja liniowa).
# typ = "b" (punkty i linie) albo "h" (słupki), np. dla liczby dni.
wykres_trendu <- function(d, zmienna = "temp_srednia", typ = "b") {
  y <- d[[zmienna]]
  zakres_y <- range(y)
  if (typ == "h") zakres_y <- c(0, max(y))   # słupki zaczynają się od zera
  plot(d$rok, y, type = typ, pch = 19, lwd = ifelse(typ == "h", 4, 1),
       col = "darkblue", ylim = zakres_y, xlab = "Rok", ylab = opis_wskaznika(zmienna),
       main = d$stacja[1])
  abline(lm(y ~ d$rok), col = "red", lwd = 3)
  grid()
}

# Dwie stacje na jednym wykresie, każda z własną linią trendu.
wykres_dwoch_stacji <- function(d1, d2, zmienna = "temp_srednia") {
  y1 <- d1[[zmienna]]
  y2 <- d2[[zmienna]]
  plot(d1$rok, y1, type = "b", pch = 19, col = "darkblue",
       ylim = range(c(y1, y2)), xlab = "Rok", ylab = opis_wskaznika(zmienna),
       main = paste(d1$stacja[1], "i", d2$stacja[1]))
  lines(d2$rok, y2, type = "b", pch = 17, col = "darkred")
  abline(lm(y1 ~ d1$rok), col = "darkblue", lwd = 3)
  abline(lm(y2 ~ d2$rok), col = "darkred", lwd = 3)
  legend("topleft", legend = c(d1$stacja[1], d2$stacja[1]),
         col = c("darkblue", "darkred"), pch = c(19, 17), bty = "n")
  grid()
}

# Paski ocieplenia: każdy pasek to jeden rok, kolor = o ile cieplej (czerwony)
# lub zimniej (niebieski) niż średnio w latach 1966-1995.
wykres_paskow <- function(d, rok_podzialu = 1995) {
  anomalia <- d$temp_srednia - mean(d$temp_srednia[d$rok <= rok_podzialu])
  paleta <- colorRampPalette(c("darkblue", "white", "darkred"))(101)
  m <- max(abs(anomalia))
  numer_koloru <- round((anomalia + m) / (2 * m) * 100) + 1   # od 1 do 101

  barplot(rep(1, nrow(d)), col = paleta[numer_koloru], border = NA, space = 0,
          axes = FALSE, main = d$stacja[1])
  co_10_lat <- which(d$rok %% 10 == 0)
  axis(1, at = co_10_lat - 0.5, labels = d$rok[co_10_lat])
}

# Rozkład temperatur dobowych w dwóch okresach (gęstość).
# dzienne = dane dobowe jednej stacji, np. tylko miesiące letnie.
wykres_rozkladu <- function(dzienne, zmienna = "tmax", rok_podzialu = 1995, tytul = "") {
  x1 <- dzienne[[zmienna]][dzienne$rok <= rok_podzialu]
  x2 <- dzienne[[zmienna]][dzienne$rok > rok_podzialu]
  g1 <- density(x1)
  g2 <- density(x2)

  plot(g1, col = "darkblue", lwd = 3, ylim = range(c(g1$y, g2$y)),
       main = tytul, xlab = "Temperatura (°C)", ylab = "Gęstość")
  lines(g2, col = "red", lwd = 3)
  abline(v = c(mean(x1), mean(x2)), col = c("darkblue", "red"), lty = "dotdash")
  legend("topleft", bty = "n", col = c("darkblue", "red"), lwd = 3,
         legend = c(paste0(min(dzienne$rok), "-", rok_podzialu),
                    paste0(rok_podzialu + 1, "-", max(dzienne$rok))))
  grid()
}
