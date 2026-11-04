library(tidyverse)
library(here)

source(here("config", "parametros.R"))

nintendo_raw <- read_csv(here("data", "raw", "nintendo.csv"), show_col_types = FALSE) 

limpiar_lista <- function(x) {
  x |>
    str_remove_all("[\\[\\]'\"]") |>
    str_to_lower() |>
    str_replace_all(",\\s*", "|") |>
    str_replace_all("[^a-z0-9|]+", "_")
} 

nintendo <- nintendo_raw |>
  filter(!is.na(meta_score)) |>
  mutate(
    nombre    = str_squish(title),
    anio      = as.integer(str_extract(as.character(date), "\\d{4}")),
    etiquetas = limpiar_lista(genres),
    rating    = if_else(is.na(user_score), meta_score / 10, (meta_score / 10 + user_score) / 2)
  ) |>
  filter(!is.na(nombre), etiquetas != "") |>
  arrange(nombre, desc(rating)) |>
  distinct(nombre, .keep_all = TRUE) |>
  slice_max(rating, n = n_por_fuente, with_ties = FALSE) |>
  mutate(fuente = "Nintendo") |>
  select(nombre, etiquetas, rating, anio, fuente) |>
  filter(!is.na(nombre), !is.na(etiquetas), etiquetas != "", !is.na(rating)) |>
  filter(!exigir_meta | tiene_meta) |>
  arrange(nombre, desc(rating)) |>
  distinct(nombre, .keep_all = TRUE) |>
  slice_max(rating, n = n_por_fuente, with_ties = FALSE) |>
  mutate(fuente = "Nintendo") |>
  select(nombre, etiquetas, rating, anio, fuente)

write_rds(nintendo, here("data", "procesados", "juegos_nintendo.rds"))
