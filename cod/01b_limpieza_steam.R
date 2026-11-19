library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")
set.seed(semilla)
# Se obtienen los datos originales, sin modificar
steam_raw <- read_csv("data/raw/steam.csv", show_col_types = FALSE)

portadas_steam <- read_csv(
  "data/raw/steam_media_data.csv",
  # Se dejan solo la imagen y el identificador
  col_select = c(steam_appid, header_image),
  # Se oculta el aviso con el tipo de cada columna
  show_col_types = FALSE
) |>
  # Se deja una imagen por identificador
  distinct(steam_appid, .keep_all = TRUE)

steam <- steam_raw |>
  mutate(
    # Se quitan espacios sobrantes
    nombre      = str_squish(name),
    anio        = as.integer(str_extract(as.character(release_date), "\\d{4}")),
    # Se unen los géneros con las etiquetas de los usuarios para tener más variedad
    etiquetas   = str_c(genres, steamspy_tags, sep = ";") |>
      str_to_lower() |>
      str_replace_all("[^a-z0-9;]+", "_") |>
      str_replace_all(";", "|"),
    # Como la data de steam no trae calificación, se calcula como el porcentaje de 
    #reseñas positivas, en escala de 0 a 10
    rating      = 10 * positive_ratings / (positive_ratings + negative_ratings) 
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas)) |>
  # Si un juego se repite, se deja una sola versión
  distinct(nombre, .keep_all = TRUE) |>
  filter(unificar_etiquetas(etiquetas) != "") |>
  #Se escogen n juegos al azar 
  slice_sample(n = n_por_fuente) |> 
  # Se agrega la portada de los juegos elegidos
  left_join(portadas_steam, by = c("appid" = "steam_appid")) |>
  mutate(fuente = "Steam") |>
  select(nombre, etiquetas, rating, anio, fuente, header_image)

# Se guardan los datos para el siguiente paso
write_rds(steam, "data/procesados/juegos_steam.rds")
