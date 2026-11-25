# Entrada: la base de juegos de Steam y sus portadas (data/raw/steam.csv y data/raw/steam_media_data.csv)
# Salida: la tabla limpia con los juegos de la muestra (data/procesados/juegos_steam.rds)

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
    # Se juntan los géneros y las etiquetas de los usuarios en una sola columna mediante
    # str_c(), se pasan a minúsculas y se separan con "|", igual que en Nintendo.
    etiquetas = str_c(genres, steamspy_tags, sep = ";") |>
      str_to_lower() |>
      str_replace_all("[^a-z0-9;]+", "_") |>
      str_replace_all(";", "|"),
    # La calificación se calcula como la proporción de reseñas positivas multiplicada por 10 
    # para que esté en una escala de 0 a 10. Como solo es un dato para mostrar en la app, no
    # importa que se calcule diferente a Nintendo. 
    rating    = 10 * positive_ratings / (positive_ratings + negative_ratings),
    fuente    = "Steam"
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas)) |>
  # Se deja solo un juego si aparece en varias plataformas.
  distinct(nombre, .keep_all = TRUE) |>
  #Se verifica que el juego tenga etiquetas que pertenezcan a alguna categoria general. 
  filter(unificar_etiquetas(etiquetas) != "") |>
  slice_sample(n = n_por_fuente) |>
  # Con left_join() se le agrega la portada a cada juego según su appid
  # (los que no tienen portada quedan en NA).
  left_join(portadas_steam, by = c("appid" = "steam_appid")) |>
  select(nombre, etiquetas, rating, anio, fuente, header_image)

write_rds(steam, "data/procesados/juegos_steam.rds")
