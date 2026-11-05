library(tidyverse)
library(here)

source(here("config", "parametros.R"))
#Se obtienen datos originales, sin modificar
steam_raw <- read_csv(here("data", "raw", "steam.csv"), show_col_types = FALSE)

portadas_steam <- read_csv(
  here("data", "raw", "steam_media_data.csv"),
  #Se dejan solo la imagen y el identificador
  col_select = c(steam_appid, header_image),
  #Se oculta mensaje innecesario de la columna
  show_col_types = FALSE
) |>
  #Se deja una imagen por identificador
  distinct(steam_appid, .keep_all = TRUE)

steam <- steam_raw |>
  mutate(
    #Se quitan espacios sobrantes
    nombre    = str_squish(name),
    anio      = as.integer(str_extract(as.character(release_date), "\\d{4}")),
    #Se unen las etiquetas de steam con las de usuarios para tener más variedad
    etiquetas = str_c(genres, steamspy_tags, sep = ";") |>
      str_to_lower() |>
      str_replace_all("\\s+", "_") |>
      str_replace_all(";", "|"),
    #Se determinan los el total de votos como la suma de todas las calificaciones
    total_votos     = positive_ratings + negative_ratings,
    #La calificación se determina por el cociente de reseñas positivas entre el total de votos
    rating    = 10 * positive_ratings / total_votos
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas), total_votos >= min_votos_steam) |>
  group_by(nombre) |>
  #Si un juego se repite, se usa la versión con una mayor calificación
  slice_max(total_votos, n = 1, with_ties = FALSE) |>
  ungroup() |>
  #Se dejan los mejores juegos en cuanto a calificación
  slice_max(total_votos, n = n_por_fuente, with_ties = FALSE) |>
  #Se obtiene la portada de los juegos elegidos
  left_join(portadas_steam, by = c("appid" = "steam_appid")) |>
  mutate(fuente = "Steam") |>
  select(nombre, etiquetas, rating, anio, fuente, header_image)
  #Se guardan los datos para el siguiente paso
write_rds(steam, here("data", "procesados", "juegos_steam.rds"))
