# Główna aplikacja Shiny (shinydashboard).
# Uruchomienie: otwórz app/app.R w RStudio i kliknij "Run App".

library(shiny)
library(shinydashboard)
library(leaflet)
library(DT)

getwd()

# Ścieżki  niezależnie od tego, czy katalog roboczy to projekt/ czy projekt/app/
katalog_R    <- ifelse(dir.exists("../R")
katalog_app  <- ifelse(dir.exists("../app")
sciezka_dane <- ifelse(file.exists("../dane/pogoda.rds") || file.exists("../dane/cleaned_data.rds"),
                       "../dane/pogoda.rds", "dane/pogoda.rds")

source(file.path(katalog_R, "analiza_temperatura.R"))
source(file.path(katalog_R, "analiza_opady.R"))
source(file.path(katalog_app, "mod_temperatura.R"))
source(file.path(katalog_app, "mod_opady.R"))

# Jednorazowe wczytanie danych przy starcie aplikacji
dane         <- wczytaj_dane(sciezka_dane)
roczne_temp  <- dane_roczne(dane)
roczne_opady <- dane_roczne_opady(dane)
stacje_lista <- sort(unique(dane$stacja))
zakres_dat   <- range(dane$data)


# ---- Wygląd aplikacji (UI) ---------------------------------------------------

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Klimat Polski (IMGW)"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Start i mapa stacji", tabName = "start",
               icon = icon("map-location-dot")),
      menuItem("Temperatura", tabName = "temperatura",
               icon = icon("temperature-half"),
               badgeLabel = "A", badgeColor = "red"),
      menuItem("Opady i śnieg", tabName = "opady",
               icon = icon("cloud-rain"),
               badgeLabel = "B", badgeColor = "light-blue"),
      menuItem("Dane i eksport", tabName = "dane",
               icon = icon("table"),
               badgeLabel = "CSV", badgeColor = "olive")
    )
  ),

  dashboardBody(
    tabItems(

      # --- Zakładka 1: Start i mapa stacji w leaflet ---
      tabItem(
        tabName = "start",
        h2("Czy Polska się ociepla? Dane IMGW ", min(dane$rok), "–", max(dane$rok)),

        fluidRow(
          valueBox(length(stacje_lista), "Stacji synoptycznych",
                   icon = icon("broadcast-tower"), color = "blue"),
          valueBox(paste(min(dane$rok), max(dane$rok), sep = "–"), "Zakres lat",
                   icon = icon("calendar"), color = "olive"),
          valueBox(format(nrow(dane), big.mark = " "), "Dni pomiarowych",
                   icon = icon("database"), color = "purple")
        ),

        fluidRow(
          box(title = "Lokalizacja analizowanych stacji IMGW", width = 8,
              status = "primary", solidHeader = TRUE,
              leafletOutput("mapa_stacji", height = 460)),
          box(title = "O projekcie", width = 4, status = "info", solidHeader = TRUE,
              p("Aplikacja prezentuje analizę zmian klimatu w Polsce na podstawie dobowych pomiarów ze stacji synoptycznych IMGW-PIB."),
              tags$ul(
                tags$li(tags$b("Temperatura:"), " trendy średniej rocznej temperatury, dni upalne i mroźne oraz porównanie dwóch trzydziestoleci."),
                tags$li(tags$b("Opady i śnieg:"), " roczne sumy opadów, liczba dni z opadem, najdłuższe okresy bez deszczu, dni z pokrywą śnieżną i wyrównanie średnią ruchomą."),
                tags$li(tags$b("Dane:"), " filtrowanie po stacji i dokładnych datach, podstawowe statystyki oraz pobranie pliku CSV.")
              ),
              p("Kliknij punkt na mapie, aby zobaczyć średnią temperaturę, opad i liczbę dni ze śniegiem na danej stacji."))
        )
      ),

      # --- Zakładka 2: Temperatura (moduł Osoby A) ---
      mod_temperatura_ui(roczne_temp),

      # --- Zakładka 3: Opady i śnieg (moduł Osoby B) ---
      mod_opady_ui(roczne_opady),

      # --- Zakładka 4: Tabela DT, dateRangeInput i pobieranie CSV ---
      tabItem(
        tabName = "dane",
        h2("Przeglądanie i eksport danych dobowych"),

        fluidRow(
          box(title = "Filtry", width = 4, status = "primary", solidHeader = TRUE,
              selectInput("dane_stacja", "Stacja:",
                          choices = c("Wszystkie stacje" = "WSZYSTKIE", stacje_lista),
                          selected = stacje_lista[1]),
              dateRangeInput("dane_daty", "Zakres dat:",
                             start = as.Date(paste0(max(dane$rok) - 2, "-01-01")),
                             end   = zakres_dat[2],
                             min   = zakres_dat[1],
                             max   = zakres_dat[2],
                             format = "yyyy-mm-dd",
                             language = "pl"),
              downloadButton("dane_pobierz", "Pobierz wybrane dane (CSV)")
          ),
          box(title = "Podsumowanie wybranego okresu", width = 8,
              status = "info", solidHeader = TRUE,
              h4(textOutput("dane_opis_okresu")),
              code("summary(dane_filtr[, c('tsr', 'tmax', 'tmin', 'opad', 'snieg')])"),
              verbatimTextOutput("dane_summary"))
        ),

        fluidRow(
          box(title = "Tabela danych (DT)", width = 12,
              DTOutput("dane_tabela"))
        )
      )
    )
  )
)


# ---- Logika serwera (Server) -------------------------------------------------

server <- function(input, output) {

  # --- Zakładka 1: Mapa leaflet ---
  output$mapa_stacji <- renderLeaflet({
    validate(need(all(c("X", "Y") %in% names(dane)),
                  "Brak kolumn ze współrzędnymi (X, Y) w pliku danych. Dopisz X, Y do 02_czyszczenie_danych.R."))

    pkt <- wspolrzedne_stacji(dane)

    opis <- paste0(
      "<b>", pkt$stacja, "</b><br>",
      "Śr. temperatura: ", pkt$srednia_temp, " °C<br>",
      "Śr. opad roczny: ", pkt$sredni_opad, " mm<br>",
      "Śr. dni ze śniegiem: ", pkt$dni_snieg_rok, " / rok"
    )

    leaflet(pkt) |>
      addTiles() |>
      addCircleMarkers(
        lng = ~lon, lat = ~lat,
        radius = 7, color = "darkblue", fillColor = "orange",
        fillOpacity = 0.85, popup = opis, label = ~stacja
      )
  })

  # --- Zakładka 2 i 3: wywołanie serwerów obu modułów ---
  mod_temperatura_server(input, output, roczne_temp)
  mod_opady_server(input, output, roczne_opady)

  # --- Zakładka 4: filtrowanie danych dobowych, summary, DT i download ---
  dane_filtr <- reactive({
    validate(need(input$dane_daty[1] <= input$dane_daty[2],
                  "Data początkowa nie może być późniejsza niż końcowa."))

    d <- dane[dane$data >= input$dane_daty[1] & dane$data <= input$dane_daty[2], ]
    if (input$dane_stacja != "WSZYSTKIE") {
      d <- d[d$stacja == input$dane_stacja, ]
    }

    validate(need(nrow(d) > 0, "Brak danych dla wybranych filtrów."))
    d
  })

  output$dane_opis_okresu <- renderText({
    paste("Wybrano", format(nrow(dane_filtr()), big.mark = " "),
          "wierszy z okresu od", input$dane_daty[1], "do", input$dane_daty[2])
  })

  output$dane_summary <- renderPrint({
    d <- dane_filtr()
    summary(d[, c("tsr", "tmax", "tmin", "opad", "snieg")])
  })

  output$dane_tabela <- renderDT({
    kolumny <- intersect(c("stacja", "data", "tmax", "tmin", "tsr", "opad", "snieg"),
                         names(dane_filtr()))
    datatable(dane_filtr()[, kolumny],
              rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE))
  })

  output$dane_pobierz <- downloadHandler(
    filename = function() {
      paste0("imgw_", tolower(input$dane_stacja), "_",
             input$dane_daty[1], "_", input$dane_daty[2], ".csv")
    },
    content = function(file) {
      write.csv2(dane_filtr(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)