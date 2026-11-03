library(tidyverse)
library(janitor)
library(here)

source(here("config", "parametros.R"))

nintendo_raw <- read_csv(here("data", "raw", "nintendo.csv"), show_col_types = FALSE) |>
  clean_names() 

limpiar_lista <- function(x) {
  x |>
    str_remove_all("[\\[\\]'\"]") |>
    str_to_lower() |>
    str_replace_all(",\\s*", "|") |>
    str_replace_all("[^a-z0-9|]+", "_")
} 

nintendo <- nintendo_raw |>
  mutate(across(c(meta_score, user_score), \(x) suppressWarnings(as.numeric(x)))) |>
  mutate(
    nombre     = str_squish(title),
    anio       = as.integer(str_extract(as.character(date), "\\d{4}")),
    etiquetas  = limpiar_lista(genres),
    tiene_meta = !is.na(meta_score),
    rating     = case_when(
      !is.na(meta_score) & !is.na(user_score) ~ (meta_score / 10 + user_score) / 2,
      !is.na(meta_score)                      ~ meta_score / 10,
      !is.na(user_score)                      ~ user_score
    )
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas), etiquetas != "", !is.na(rating)) |>
  filter(!exigir_meta | tiene_meta) |>
  arrange(nombre, desc(rating)) |>
  distinct(nombre, .keep_all = TRUE) |>
  slice_max(rating, n = n_por_fuente, with_ties = FALSE) |>
  mutate(fuente = "Nintendo") |>
  select(nombre, etiquetas, rating, anio, fuente)
write_rds(nintendo, here("data", "procesados", "juegos_nintendo.rds"))
