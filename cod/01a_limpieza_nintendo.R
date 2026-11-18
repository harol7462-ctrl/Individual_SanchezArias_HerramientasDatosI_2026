library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")

# Se obtienen los datos originales, sin modificar
nintendo_raw <- read_csv("data/raw/nintendo.csv", show_col_types = FALSE)

# Se convierte el texto a un formato donde los elementos están separados por "|"
limpiar_lista <- function(texto) {
  texto |>
    str_replace_all("[\\[\\]'\"]", "") |>
    str_to_lower() |>
    str_replace_all(",\\s*", "|") |>
    str_replace_all("[^a-z0-9|]+", "_")
}

# Se limpian los datos y se seleccionan los juegos
set.seed(semilla) 
nintendo <- nintendo_raw |>
  mutate(
    # Se quitan espacios sobrantes
    nombre    = str_squish(title),
    anio      = as.integer(str_extract(as.character(date), "\\d{4}")),
    etiquetas = limpiar_lista(genres),
    # Si no hay calificación de usuarios, se usa la de la crítica en escala de 0 a 10;
    # de lo contrario, se promedian las dos
    rating    = if_else(is.na(user_score), meta_score / 10, (meta_score / 10 + user_score) / 2)
  ) |>
  # Se dejan los juegos con nombre y con al menos una etiqueta
  filter(!is.na(nombre), etiquetas != "") |>
  # Si un juego esta en dos plataformas, se deja solo una 
  distinct(nombre, .keep_all=TRUE) |> 
  filter(unificar_etiquetas(etiquetas) != "") |>
  # Se escogen n juegos
  slice_sample(n = n_por_fuente) |>
  mutate(fuente = "Nintendo") |>
  select(nombre, etiquetas, rating, anio, fuente)

# Se guarda el resultado para el siguiente paso
write_rds(nintendo, "data/procesados/juegos_nintendo.rds")