library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")

steam_raw <- read_csv("data/raw/steam.csv", show_col_types = FALSE)

portadas_steam <- read_csv("data/raw/steam_media_data.csv",
                           col_select = c(steam_appid, header_image),
                           show_col_types = FALSE) |>
  distinct(steam_appid, .keep_all = TRUE)

set.seed(semilla)
steam <- steam_raw |>
  mutate(
    nombre    = str_squish(name),
    anio      = as.integer(str_extract(release_date, "\\d{4}")),
    etiquetas = str_c(genres, steamspy_tags, sep = ";") |>
      str_to_lower() |>
      str_replace_all("[^a-z0-9;]+", "_") |>
      str_replace_all(";", "|"),
    rating    = 10 * positive_ratings / (positive_ratings + negative_ratings),
    fuente    = "Steam"
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas)) |>
  distinct(nombre, .keep_all = TRUE) |>
  filter(unificar_etiquetas(etiquetas) != "") |>
  slice_sample(n = n_por_fuente) |>
  left_join(portadas_steam, by = c("appid" = "steam_appid")) |>
  select(nombre, etiquetas, rating, anio, fuente, header_image)

write_rds(steam, "data/procesados/juegos_steam.rds")
