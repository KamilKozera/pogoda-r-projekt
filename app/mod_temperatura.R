# Zakładka "Temperatura" w aplikacji Shiny (shinydashboard).
#   mod_temperatura_ui()      - wygląd zakładki
#   mod_temperatura_server()  - obliczenia i wykresy
#
# Dołączenie w app/app.R:
#   source("../R/analiza_temperatura.R")
#   source("mod_temperatura.R")
#   dane   <- wczytaj_dane("../dane/pogoda.rds")
#   roczne <- dane_roczne(dane)
#
#   w dashboardSidebar():  menuItem("Temperatura", tabName = "temperatura",
#                                   icon = icon("temperature-half"))
#   w dashboardBody():     tabItems(mod_temperatura_ui(roczne), ...)
#   w funkcji server:      mod_temperatura_server(input, output, roczne)
#
# Nazwy wejść i wyjść zaczynają się od "temp_", żeby nie mieszały się
# z resztą aplikacji.
#
# Uruchomienie samej zakładki (katalog roboczy = folder projektu):
#   source("R/analiza_temperatura.R")
#   source("app/mod_temperatura.R")
#   mod_temperatura_demo()

library(shiny)
library(shinydashboard)


# ---- Wygląd zakładki ---------------------------------------------------------

mod_temperatura_ui <- function(roczne) {
  stacje <- sort(unique(roczne$stacja))
  lata   <- range(roczne$rok)

  tabItem(
    tabName = "temperatura",
    h2("Temperatura: czy Polska się ociepla?"),

    fluidRow(
      box(title = "Wybór danych", width = 4, status = "primary", solidHeader = TRUE,
          selectInput("temp_stacja", "Stacja:", choices = stacje,
                      selected = "KRAKÓW-BALICE"),
          sliderInput("temp_lata", "Zakres lat:", min = lata[1], max = lata[2],
                      value = lata, step = 1, sep = ""),
          selectInput("temp_zmienna", "Wskaźnik:", choices = WSKAZNIKI)
      ),
      box(title = "Wykres z linią trendu", width = 8,
          plotOutput("temp_wykres"))
    ),

    fluidRow(
      box(title = "Statystyki opisowe", width = 4,
          tableOutput("temp_statystyki")),
      box(title = "Trend: regresja liniowa i test Manna-Kendalla", width = 8,
          tableOutput("temp_trend"),
          verbatimTextOutput("temp_mk"))
    ),

    fluidRow(
      box(title = "Dwa okresy: wykres ramka-wąsy", width = 5,
          plotOutput("temp_boxplot")),
      box(title = "Dwa okresy: założenia i test", width = 7,
          verbatimTextOutput("temp_test"))
    ),

    fluidRow(
      box(title = "Porównanie dwóch stacji", width = 12,
          selectInput("temp_stacja2", "Druga stacja:", choices = stacje,
                      selected = "ŁEBA"),
          plotOutput("temp_wykres_dwoch"),
          tableOutput("temp_tabela_dwoch"))
    )
  )
}


# ---- Obliczenia (serwer) -----------------------------------------------------

mod_temperatura_server <- function(input, output, roczne) {

  # Zostawia tylko lata wybrane suwakiem
  w_wybranych_latach <- function(d) {
    d[d$rok >= input$temp_lata[1] & d$rok <= input$temp_lata[2], ]
  }

  # Dane wybranej stacji. reactive() liczy je od nowa, gdy zmieni się wybór.
  dane_stacji <- reactive({
    d <- w_wybranych_latach(roczne[roczne$stacja == input$temp_stacja, ])
    validate(need(nrow(d) >= 10,
                  "Wybierz co najmniej 10 lat, żeby policzyć trend."))
    validate(need(sd(d[[input$temp_zmienna]]) > 0,
                  "Ten wskaźnik na tej stacji się nie zmienia (np. brak dni upalnych w górach), więc nie da się policzyć trendu."))
    d
  })

  # --- wykres z trendem ---
  output$temp_wykres <- renderPlot({
    d <- dane_stacji()
    typ <- ifelse(input$temp_zmienna %in% c("dni_upalne", "dni_mrozne"), "h", "b")
    wykres_trendu(d, input$temp_zmienna, typ)
  })

  # --- statystyki opisowe ---
  output$temp_statystyki <- renderTable({
    x <- dane_stacji()[[input$temp_zmienna]]
    data.frame(
      Statystyka = c("Liczba lat", "Minimum", "Średnia", "Odchylenie standardowe",
                     "Mediana", "Maksimum"),
      Wartość = c(length(x), min(x), mean(x), sd(x), median(x), max(x))
    )
  })

  # --- trend ---
  output$temp_trend <- renderTable({
    d <- dane_stacji()
    t <- policz_trend(d$rok, d[[input$temp_zmienna]])
    data.frame(
      Miara = c("Trend na dekadę (10 lat)", "R²", "Istotność: regresja liniowa",
                "Istotność: test Manna-Kendalla"),
      Wartość = c(round(t$trend_na_dekade, 3), round(t$r2, 3),
                  pokaz_p(t$p_regresja), pokaz_p(t$p_mann_kendall))
    )
  })

  output$temp_mk <- renderPrint({
    d <- dane_stacji()
    mk.test(d[[input$temp_zmienna]])
  })

  # --- dwa okresy ---
  dane_okresy <- reactive({
    d <- dodaj_okres(dane_stacji())
    x <- d[[input$temp_zmienna]]
    validate(need(length(unique(d$okres)) == 2,
                  "Zakres lat musi obejmować lata do 1995 i po 1995 roku."))
    validate(need(min(table(d$okres)) >= 3,
                  "Każdy okres musi mieć co najmniej 3 lata."))
    validate(need(all(tapply(x, d$okres, sd) > 0),
                  "W jednym z okresów wskaźnik się nie zmienia, więc nie da się sprawdzić założeń."))
    d
  })

  output$temp_boxplot <- renderPlot({
    d <- dane_okresy()
    boxplot(d[[input$temp_zmienna]] ~ d$okres, col = c("lightblue", "red"),
            border = "darkblue", xlab = "", ylab = opis_wskaznika(input$temp_zmienna),
            main = input$temp_stacja)
  })

  output$temp_test <- renderPrint({
    d <- dane_okresy()
    wynik <- porownaj_okresy(d[[input$temp_zmienna]], d$okres)

    cat("Średnie w okresach:\n")
    print(round(wynik$srednie, 2))
    cat("\nNormalność - test Shapiro-Wilka (p):\n")
    print(round(wynik$p_normalnosc, 4))
    cat("\nRówność wariancji - test Bartletta: p =", round(wynik$p_wariancje, 4), "\n")
    print(wynik$test)
  })

  # --- dwie stacje ---
  output$temp_wykres_dwoch <- renderPlot({
    validate(need(input$temp_stacja != input$temp_stacja2, "Wybierz dwie różne stacje."))
    d1 <- dane_stacji()
    d2 <- w_wybranych_latach(roczne[roczne$stacja == input$temp_stacja2, ])
    wykres_dwoch_stacji(d1, d2, input$temp_zmienna)
  })

  output$temp_tabela_dwoch <- renderTable({
    validate(need(input$temp_stacja != input$temp_stacja2, "Wybierz dwie różne stacje."))
    dane_stacji()   # te same warunki co wyżej (np. co najmniej 10 lat)
    t <- trendy_stacji(w_wybranych_latach(roczne),
                       c(input$temp_stacja, input$temp_stacja2), input$temp_zmienna)
    data.frame(
      Stacja = t$stacja,
      `Trend na dekadę` = round(t$trend_na_dekade, 3),
      `Istotność (Mann-Kendall)` = pokaz_p(t$p_mann_kendall),
      check.names = FALSE
    )
  })
}


# ---- Szybki test: sama zakładka temperatury -----------------------------------

mod_temperatura_demo <- function(plik = "dane/pogoda.rds") {
  dane   <- wczytaj_dane(plik)
  roczne <- dane_roczne(dane)

  ui <- dashboardPage(
    dashboardHeader(title = "Pogoda w Polsce"),
    dashboardSidebar(
      sidebarMenu(
        menuItem("Temperatura", tabName = "temperatura",
                 icon = icon("temperature-half"), selected = TRUE)
      )
    ),
    dashboardBody(
      tabItems(mod_temperatura_ui(roczne))
    )
  )

  server <- function(input, output) {
    mod_temperatura_server(input, output, roczne)
  }

  shinyApp(ui, server)
}
