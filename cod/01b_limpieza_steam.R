library(tidyverse)
library(here)

source(here("config", "parametros.R"))

# Se obtienen los datos originales, sin modificar
steam_raw <- read_csv(here("data", "raw", "steam.csv"), show_col_types = FALSE)

portadas_steam <- read_csv(
  here("data", "raw", "steam_media_data.csv"),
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
      str_replace_all("\\s+", "_") |>
      str_replace_all(";", "|"),
    # El total de votos es la suma de las reseñas positivas y negativas
    total_votos = positive_ratings + negative_ratings,
    # La calificación es el porcentaje de reseñas positivas, en escala de 0 a 10
    rating      = 10 * positive_ratings / total_votos
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas), total_votos >= min_votos_steam) |>
  # Si un juego se repite, se deja la versión con más votos
  slice_max(total_votos, n = 1, by = nombre, with_ties = FALSE) |>
  # Se conservan los juegos con más votos
  slice_max(total_votos, n = n_por_fuente, with_ties = FALSE) |>
  # Se agrega la portada de los juegos elegidos
  left_join(portadas_steam, by = c("appid" = "steam_appid")) |>
  mutate(fuente = "Steam") |>
  select(nombre, etiquetas, rating, anio, fuente, header_image)

# Se guardan los datos para el siguiente paso
write_rds(steam, here("data", "procesados", "juegos_steam.rds"))
