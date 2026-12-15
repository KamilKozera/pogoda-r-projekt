# Zakładka "Opady i śnieg" w aplikacji Shiny (shinydashboard).
#   mod_opady_ui()      - wygląd zakładki
#   mod_opady_server()  - obliczenia i wykresy

library(shiny)
library(shinydashboard)


# ---- UI -> zakładki ---------------------------------------------------------


mod_opady_ui <- function(roczne_opady) {
  stacje <- sort(unique(roczne_opady$stacja))
  lata   <- range(roczne_opady$rok)
  
  domyslna1 <- if ("KRAKÓW-BALICE" %in% stacje) "KRAKÓW-BALICE" else stacje[1]
  domyslna2 <- if ("ŁEBA" %in% stacje) "ŁEBA" else stacje[min(2, length(stacje))]
  
  tabItem(
    tabName = "opady",
    h2("Opady i pokrywa śnieżna: Czy śniegu ubywa?"),
    
    fluidRow(
      # Lewa strona: panel wyboru 
      box(title = "Wybór danych i opcje wykresu", width = 4,
          status = "info", solidHeader = TRUE,
          selectInput("opad_stacja", "Stacja:", choices = stacje, selected = domyslna1),
          sliderInput("opad_lata", "Zakres lat:", min = lata[1], max = lata[2],
                      value = lata, step = 1, sep = ""),
          selectInput("opad_zmienna", "Wskaźnik:", choices = WSKAZNIKI_OPADY),
          checkboxInput("opad_trend_linia", "Pokaż linię trendu (lm)", value = TRUE),
          checkboxInput("opad_wyrownaj", "Wyrównaj średnią ruchomą", value = FALSE),
          radioButtons("opad_okno", "Okres wyrównania:",
                       choices = list("3 lata" = 3, "5 lat" = 5, "10 lat" = 10),
                       selected = 5, inline = TRUE)
      ),
      
      # Prawa strona: okno z zakładkami 
      tabBox(
        width = 8,
        id = "opad_zakladki",
        
        tabPanel("Wykres",
                 plotOutput("opad_wykres", height = 420)
        ),
        
        tabPanel("Statystyki i trend",
                 h4("Statystyki opisowe"),
                 tableOutput("opad_statystyki"),
                 hr(),
                 h4("Regresja liniowa i test Manna-Kendalla"),
                 tableOutput("opad_trend"),
                 verbatimTextOutput("opad_mk")
        ),
        
        tabPanel("Dwa okresy",
                 plotOutput("opad_boxplot", height = 320),
                 hr(),
                 h4("Założenia i test statystyczny"),
                 verbatimTextOutput("opad_test")
        ),
        
        tabPanel("Porównanie stacji",
                 selectInput("opad_stacja2", "Druga stacja:",
                             choices = stacje, selected = domyslna2),
                 plotOutput("opad_wykres_dwoch", height = 350),
                 tableOutput("opad_tabela_dwoch")
        )
      )
    )
  )
}

# ---- Obliczenia (serwer) -----------------------------------------------------

mod_opady_server <- function(input, output, roczne_opady) {

  w_wybranych_latach <- function(d) {
    d[d$rok >= input$opad_lata[1] & d$rok <= input$opad_lata[2], ]
  }

  dane_stacji <- reactive({
    d <- w_wybranych_latach(roczne_opady[roczne_opady$stacja == input$opad_stacja, ])
    validate(need(nrow(d) >= 10,
                  "Wybierz co najmniej 10 lat, żeby policzyć trend."))
    validate(need(sd(d[[input$opad_zmienna]], na.rm = TRUE) > 0,
                  "Ten wskaźnik się nie zmienia w wybranym okresie."))
    d
  })

  # --- wykres z trendem i średnią ruchomą ---
  output$opad_wykres <- renderPlot({
    d <- dane_stacji()
    typ <- ifelse(input$opad_zmienna == "suma_opadow", "h", "b")
    wykres_trendu_opady(
      d,
      zmienna     = input$opad_zmienna,
      typ         = typ,
      pokaz_trend = input$opad_trend_linia,
      wyrownaj    = input$opad_wyrownaj,
      okno        = as.numeric(input$opad_okno)
    )
  })

  # --- statystyki opisowe ---
  output$opad_statystyki <- renderTable({
    x <- dane_stacji()[[input$opad_zmienna]]
    data.frame(
      Statystyka = c("Liczba lat", "Minimum", "Średnia", "Odchylenie standardowe",
                     "Mediana", "Maksimum"),
      Wartość = round(c(length(x), min(x), mean(x), sd(x), median(x), max(x)), 2)
    )
  })

  # --- trend ---
  output$opad_trend <- renderTable({
    d <- dane_stacji()
    t <- policz_trend(d$rok, d[[input$opad_zmienna]])
    data.frame(
      Miara = c("Trend na dekadę (10 lat)", "R²", "Istotność: regresja liniowa",
                "Istotność: test Manna-Kendalla"),
      Wartość = c(round(t$trend_na_dekade, 2), round(t$r2, 3),
                  pokaz_p(t$p_regresja), pokaz_p(t$p_mann_kendall))
    )
  })

  output$opad_mk <- renderPrint({
    d <- dane_stacji()
    mk.test(d[[input$opad_zmienna]])
  })

  # --- dwa okresy ---
  dane_okresy <- reactive({
    d <- dodaj_okres(dane_stacji())
    x <- d[[input$opad_zmienna]]
    validate(need(length(unique(d$okres)) == 2,
                  "Zakres lat musi obejmować lata do 1995 i po 1995 roku."))
    validate(need(min(table(d$okres)) >= 3,
                  "Każdy okres musi mieć co najmniej 3 lata."))
    validate(need(all(tapply(x, d$okres, sd) > 0),
                  "W jednym z okresów wskaźnik się nie zmienia."))
    d
  })

  output$opad_boxplot <- renderPlot({
    d <- dane_okresy()
    boxplot(d[[input$opad_zmienna]] ~ d$okres, col = c("lightblue", "steelblue"),
            border = "darkblue", xlab = "",
            ylab = opis_wskaznika_opady(input$opad_zmienna),
            main = input$opad_stacja)
  })

  output$opad_test <- renderPrint({
    d <- dane_okresy()
    wynik <- porownaj_okresy(d[[input$opad_zmienna]], d$okres)

    cat("Średnie w okresach:\n")
    print(round(wynik$srednie, 2))
    cat("\nNormalność - test Shapiro-Wilka (p):\n")
    print(round(wynik$p_normalnosc, 4))
    cat("\nRówność wariancji - test Bartletta: p =", round(wynik$p_wariancje, 4), "\n")
    print(wynik$test)
  })

  # --- dwie stacje ---
  output$opad_wykres_dwoch <- renderPlot({
    validate(need(input$opad_stacja != input$opad_stacja2, "Wybierz dwie różne stacje."))
    d1 <- dane_stacji()
    d2 <- w_wybranych_latach(roczne_opady[roczne_opady$stacja == input$opad_stacja2, ])
    wykres_dwoch_stacji_opady(d1, d2, input$opad_zmienna)
  })

  output$opad_tabela_dwoch <- renderTable({
    validate(need(input$opad_stacja != input$opad_stacja2, "Wybierz dwie różne stacje."))
    dane_stacji()
    t <- trendy_stacji(w_wybranych_latach(roczne_opady),
                       c(input$opad_stacja, input$opad_stacja2), input$opad_zmienna)
    data.frame(
      Stacja = t$stacja,
      `Trend na dekadę` = round(t$trend_na_dekade, 2),
      `Istotność (Mann-Kendall)` = pokaz_p(t$p_mann_kendall),
      check.names = FALSE
    )
  })
}


# ---- Szybki test: sama zakładka opadów ---------------------------------------

mod_opady_demo <- function(plik = "dane/pogoda.rds") {
  dane         <- wczytaj_dane(plik)
  roczne_opady <- dane_roczne_opady(dane)

  ui <- dashboardPage(
    dashboardHeader(title = "Pogoda w Polsce"),
    dashboardSidebar(
      sidebarMenu(
        menuItem("Opady i śnieg", tabName = "opady",
                 icon = icon("cloud-rain"), selected = TRUE)
      )
    ),
    dashboardBody(
      tabItems(mod_opady_ui(roczne_opady))
    )
  )

  server <- function(input, output) {
    mod_opady_server(input, output, roczne_opady)
  }

  shinyApp(ui, server)
}

