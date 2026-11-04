library(tidyverse)
library(here)

source(here("config", "parametros.R"))

steam_raw <- read_csv(here("data", "raw", "steam.csv"), show_col_types = FALSE)

portadas_steam <- read_csv(
  here("data", "raw", "steam_media_data.csv"),
  col_select = c(steam_appid, header_image),
  show_col_types = FALSE
) |>
  distinct(steam_appid, .keep_all = TRUE)

steam <- steam_raw |>
  mutate(
    nombre    = str_squish(name),
    anio      = as.integer(str_extract(as.character(release_date), "\\d{4}")),
    etiquetas = str_c(genres, steamspy_tags, sep = ";") |>
      str_to_lower() |>
      str_replace_all("\\s+", "_") |>
      str_replace_all(";", "|"),
    votos     = positive_ratings + negative_ratings,
    rating    = 10 * positive_ratings / votos
  ) |>
  filter(!is.na(nombre), !is.na(etiquetas), votos >= min_votos_steam) |>
  group_by(nombre) |>
  slice_max(votos, n = 1, with_ties = FALSE) |>
  ungroup() |>
  slice_max(votos, n = n_por_fuente, with_ties = FALSE) |>
  left_join(portadas_steam, by = c("appid" = "steam_appid")) |>
  mutate(fuente = "Steam") |>
  select(nombre, etiquetas, rating, anio, fuente, header_image)

write_rds(steam, here("data", "procesados", "juegos_steam.rds"))