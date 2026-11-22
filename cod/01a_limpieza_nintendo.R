# Entrada: la base de juegos de Nintendo (data/raw/nintendo.csv)
# Salida: la tabla limpia con los juegos de la muestra (data/procesados/juegos_nintendo.rds)

library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")

nintendo_raw <- read_csv("data/raw/nintendo.csv", show_col_types = FALSE)

set.seed(semilla)
nintendo <- nintendo_raw |>
  mutate(
    nombre    = str_squish(title),
    anio      = as.integer(str_extract(date, "\\d{4}")),
    # Se ponen las etiquetas en el mismo formato que las de Steam. Con str_replace_all()
    # se quitan los corchetes y las comillas, con str_to_lower() se pasan a minúsculas,
    # y finalmente se separan con "|" y se cambian los espacios y símbolos por "_".
    etiquetas = genres |>
      str_replace_all("[\\[\\]'\"]", "") |>
      str_to_lower() |>
      str_replace_all(",\\s*", "|") |>
      str_replace_all("[^a-z0-9|]+", "_"),
    # Calcula la calificación de 0 a 10 mediante case_when(): si falta una de las notas
    # se usa la otra, y si están las dos se promedian (meta_score viene sobre 100).
    rating    = case_when(
      is.na(meta_score) ~ user_score,
      is.na(user_score) ~ meta_score / 10,
      .default = (meta_score / 10 + user_score) / 2
    ),
    fuente    = "Nintendo"
  ) |>
  filter(!is.na(nombre), etiquetas != "") |>
  # Con distinct() se deja una sola fila por nombre, quitando los juegos repetidos
  # (este paso va antes del filtro de categorías, si no cambia la muestra).
  distinct(nombre, .keep_all = TRUE) |>
  filter(unificar_etiquetas(etiquetas) != "") |>
  # Con slice_sample() se escogen al azar los juegos de la muestra (siempre los mismos
  # por la semilla).
  slice_sample(n = n_por_fuente) |>
  select(nombre, etiquetas, rating, anio, fuente)

write_rds(nintendo, "data/procesados/juegos_nintendo.rds")
