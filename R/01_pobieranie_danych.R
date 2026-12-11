# biblioteka do pobrania danych
library(climate)

# pobranie danych za cały okres, z dzienną granulacją
df <- meteo_imgw_daily(coords = TRUE, year = 1966:2026)

# zapisanie pobranych danych
saveRDS(df, "./dane/uncleaned_data.rds")