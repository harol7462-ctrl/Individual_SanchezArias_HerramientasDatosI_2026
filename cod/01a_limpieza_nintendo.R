library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")

nintendo_raw <- read_csv("data/raw/nintendo.csv", show_col_types = FALSE)

set.seed(semilla)
nintendo <- nintendo_raw |>
  mutate(
    nombre    = str_squish(title),
    anio      = as.integer(str_extract(date, "\\d{4}")),
    etiquetas = genres |>
      str_replace_all("[\\[\\]'\"]", "") |>
      str_to_lower() |>
      str_replace_all(",\\s*", "|") |>
      str_replace_all("[^a-z0-9|]+", "_"),
    rating    = case_when(
      is.na(meta_score) ~ user_score,
      is.na(user_score) ~ meta_score / 10,
      .default = (meta_score / 10 + user_score) / 2
    ),
    fuente    = "Nintendo"
  ) |>
  filter(!is.na(nombre), etiquetas != "") |>
  distinct(nombre, .keep_all = TRUE) |>
  filter(unificar_etiquetas(etiquetas) != "") |>
  slice_sample(n = n_por_fuente) |>
  select(nombre, etiquetas, rating, anio, fuente)

write_rds(nintendo, "data/procesados/juegos_nintendo.rds")
