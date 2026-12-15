library(tidyverse)

setwd("./dane")


# ---- 1. Wczytanie i przygotowanie danych ----

raw <- readRDS("uncleaned_data.rds")


df <- raw |>
  select(
    station, X, Y, yy, mm, day,
    tmax_daily, tmin_daily, t2m_mean_daily,
    rr_daily, snowcover_height,
    rain_hours, snow_hours, snowcover_occur
  ) |>
  mutate(date = make_date(yy, mm, day)) |>
  relocate(date, .after = station)

# ---- 2. Stacje z tym samym id, ale różnymi nazwami ----

ids <- raw |>
  distinct(station, id) |>
  count(id) |>
  filter(n > 1) |>
  pull(id)

raw |>
  filter(id %in% ids) |>
  distinct(id, station)


# ---- 3. Ujednolicenie nazw ----

df <- df |>
  mutate(
    station = case_when(
      station == "KATOWICE-MUCHOWIEC"  ~ "KATOWICE",
      station == "WROCŁAW-STRACHOWICE" ~ "WROCŁAW",
      station == "ŁÓDŹ-LUBLINEK"       ~ "ŁÓDŹ",
      station == "POZNAŃ-ŁAWICA"       ~ "POZNAŃ",
      station == "WARSZAWA-OKĘCIE"     ~ "WARSZAWA",
      station == "KOŁOBRZEG-DŹWIRZYNO" ~ "KOŁOBRZEG",
      .default = station
    )
  )

# sprawdzenie duplikatów po złączeniu: ta sama stacja i ta sama data (powinno być puste)
df |> count(station, date) |> filter(n > 1)


# ---- 4. Kompletne wiersze i pełne lata ----

df_kompletne <- df |> drop_na()

# lata z niepełnymi danymi (mniej niż 365 dni)
df_kompletne |> count(station, yy) |> filter(n < 365)

maska <- df_kompletne |>
  count(station, yy) |>
  filter(n < 365) |>
  select(station, yy)

df_komplentne_lata <- df_kompletne |>
  anti_join(maska, by = c("station", "yy"))

# potwierdzenie pełnych danych za całe lata (365 dni +), powinno być puste
df_komplentne_lata |> count(station, yy) |> filter(n < 365)


# ---- 5. Pokrycie stacja x rok ----

pelne_lata <- df_komplentne_lata |>
  distinct(station, yy) |>
  mutate(pelny = 1)

siatka <- df |>
  expand(station, yy) |>
  left_join(pelne_lata, by = c("station", "yy")) |>
  mutate(pelny = replace_na(pelny, 0))

pelne_lata |>
  filter(pelny == 1) |>
  ggplot(aes(x = yy, y = station)) +
  geom_point()


# ---- 6. Stacje z pełnymi danymi w każdym roku ----

okno <- min(pelne_lata$yy):max(pelne_lata$yy)

stacje_zawsze_pelne <- pelne_lata |>
  group_by(station) |>
  summarise(wszystkie = all(okno %in% yy)) |>
  filter(wszystkie == TRUE) |>
  pull(station)

df_final <- df_komplentne_lata |>
  filter(station %in% stacje_zawsze_pelne)

df_final |>
  distinct(station, yy) |>
  ggplot(aes(x = yy, y = station)) +
  geom_point()

# ---- 7. Sprawdzenie wartości odstających i nierealnych ----

summary(df_final)

# ---- 8. Zapisanie danych do pliku ----

saveRDS(df_final, "cleaned_data.rds", compress = "xz")

