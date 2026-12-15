# Funkcje do analizy opadów i pokrywy śnieżnej.
# Korzystają z nich prezentacja (sekcje/04_wyniki_opady.Rmd) i aplikacja (app/mod_opady.R).
# Wymaga wcześniejszego załadowania R/analiza_temperatura.R (funkcje policz_trend, porownaj_okresy itd.).

library(dplyr)


# ---- 1. Najdłuższy okres bez deszczu -----------------------------------------

# Liczy najdłuższy ciąg kolejnych dni z opadem równym 0 mm.
# rle() zlicza długości kolejnych serii TRUE i FALSE w wektorze logicznym.
max_dni_bez_deszczu <- function(opad) {
  bez_deszczu <- (opad == 0)
  bez_deszczu[is.na(bez_deszczu)] <- FALSE
  serie <- rle(bez_deszczu)
  if (any(serie$values)) max(serie$lengths[serie$values]) else 0
}


# ---- 2. Dane roczne (opady i śnieg) ------------------------------------------

# Z danych dobowych robimy tabelę: jedna stacja i jeden rok w wierszu.
# Przed liczeniem najdłuższego okresu bez deszczu sortujemy dni po dacie.
dane_roczne_opady <- function(dane) {
  dane |>
    arrange(stacja, data) |>
    group_by(stacja, rok) |>
    summarise(
      liczba_dni      = n(),
      suma_opadow     = sum(opad, na.rm = TRUE),
      dni_z_opadem    = sum(opad > 0, na.rm = TRUE),
      max_bez_deszczu = max_dni_bez_deszczu(opad),
      dni_ze_sniegiem = sum(snieg > 0, na.rm = TRUE),
      .groups = "drop"
    ) |>
    filter(liczba_dni >= 365)
}

# Współrzędne stacji do mapy leaflet (średnia na wypadek drobnych zmian w nazwach/latach)
wspolrzedne_stacji <- function(dane) {
  dane |>
    group_by(stacja) |>
    summarise(
      lon = mean(X, na.rm = TRUE),
      lat = mean(Y, na.rm = TRUE),
      srednia_temp   = round(mean(tsr, na.rm = TRUE), 1),
      sredni_opad    = round(sum(opad, na.rm = TRUE) / length(unique(rok)), 0),
      dni_snieg_rok  = round(sum(snieg > 0, na.rm = TRUE) / length(unique(rok)), 1),
      .groups = "drop"
    )
}

# Nazwy wskaźników do wykresów i listy wyboru w aplikacji
WSKAZNIKI_OPADY <- c(
  "Roczna suma opadów (mm)"                 = "suma_opadow",
  "Liczba dni z opadem (> 0 mm)"            = "dni_z_opadem",
  "Najdłuższy okres bez deszczu (dni)"      = "max_bez_deszczu",
  "Liczba dni z pokrywą śnieżną (> 0 cm)"   = "dni_ze_sniegiem"
)

opis_wskaznika_opady <- function(zmienna) {
  names(WSKAZNIKI_OPADY)[WSKAZNIKI_OPADY == zmienna]
}


# ---- 3. Wykresy (grafika podstawowa R) ---------------------------------------

# Wykres roczny z opcjonalną linią trendu i wyrównaniem średnią ruchomą (z ćw. 6).
#stats::filter(), bo dplyr ma własną funkcję filter().
wykres_trendu_opady <- function(d, zmienna = "suma_opadow", typ = "h",
                                pokaz_trend = TRUE, wyrownaj = FALSE, okno = 5) {
  y <- d[[zmienna]]
  
  if (typ == "h") {
    zakres_y <- c(0, max(y, na.rm = TRUE) * 1.2)
  } else {
    zakres_y <- c(min(y, na.rm = TRUE) * 0.9, max(y, na.rm = TRUE) * 1.15)
  }
  plot(d$rok, y, type = typ, pch = 19, lwd = ifelse(typ == "h", 4, 1.5),
       col = "steelblue", ylim = zakres_y,
       xlab = "Rok", ylab = opis_wskaznika_opady(zmienna),
       main = d$stacja[1])

  if (pokaz_trend) {
    abline(lm(y ~ d$rok), col = "red", lwd = 3)
  }

  if (wyrownaj && length(y) >= okno) {
    y_sr <- stats::filter(y, sides = 2, rep(1, okno) / okno)
    lines(d$rok, y_sr, col = "darkorange", lwd = 3, lty = "dashed")
  }

  # Legenda tylko dla włączonych linii
  etykiety <- c()
  kolory   <- c()
  typy_lin <- c()
  if (pokaz_trend) {
    etykiety <- c(etykiety, "Trend liniowy")
    kolory   <- c(kolory, "red")
    typy_lin <- c(typy_lin, 1)
  }
  if (wyrownaj) {
    etykiety <- c(etykiety, paste0("Średnia ruchoma (", okno, " lat)"))
    kolory   <- c(kolory, "darkorange")
    typy_lin <- c(typy_lin, 2)
  }
  if (length(etykiety) > 0) {
    legend("topleft", legend = etykiety, col = kolory, lty = typy_lin, lwd = 3, bty = "n")
  }
  grid()
}

# Dwie stacje na jednym wykresie, każda z własną linią trendu.
wykres_dwoch_stacji_opady <- function(d1, d2, zmienna = "suma_opadow") {
  y1 <- d1[[zmienna]]
  y2 <- d2[[zmienna]]
  plot(d1$rok, y1, type = "b", pch = 19, col = "darkblue",
       ylim = range(c(y1, y2), na.rm = TRUE),
       xlab = "Rok", ylab = opis_wskaznika_opady(zmienna),
       main = paste(d1$stacja[1], "i", d2$stacja[1]))
  lines(d2$rok, y2, type = "b", pch = 17, col = "darkred")
  abline(lm(y1 ~ d1$rok), col = "darkblue", lwd = 3)
  abline(lm(y2 ~ d2$rok), col = "darkred", lwd = 3)
  legend("topleft", legend = c(d1$stacja[1], d2$stacja[1]),
         col = c("darkblue", "darkred"), pch = c(19, 17), bty = "n")
  grid()
}

