library(tidyverse)
library(jsonlite)
library(here)

nintendo <- read_rds(here("data", "procesados", "juegos_nintendo.rds")) |>
  select(-any_of("header_image"))

ruta_clave <- here("config", "clave_rawg.R")
ruta_cache <- here("data", "raw", "portadas_rawg.csv")

cache <- if (file.exists(ruta_cache)) {
  read_csv(ruta_cache, show_col_types = FALSE)
} else {
  tibble(nombre = character(), nombre_rawg = character(), header_image = character())
}

buscar_json <- possibly(fromJSON, otherwise = NULL)
buscar_portada <- function(nombre) {
  url <- str_c(
    "https://api.rawg.io/api/games?key=", rawg_key,
    "&search=", URLencode(nombre, reserved = TRUE),
    "&search_precise=true&page_size=1"
  )
  respuesta <- buscar_json(url)
  Sys.sleep(0.3)
  if (is.null(respuesta)) return(NULL)

  resultado <- respuesta$results
  if (!is.data.frame(resultado) || nrow(resultado) == 0) {
    return(tibble(nombre, nombre_rawg = NA_character_, header_image = NA_character_))
  }

  tibble(
    nombre,
    nombre_rawg  = resultado$name[1],
    header_image = resultado$background_image[1]
  )
}

if (file.exists(ruta_clave)) {
  source(ruta_clave)

  pendientes <- setdiff(nintendo$nombre, cache$nombre)
  nuevos     <- map(pendientes, buscar_portada) |> list_rbind()

  cache <- bind_rows(cache, nuevos) |>
    distinct(nombre, .keep_all = TRUE)
  write_csv(cache, ruta_cache)
}

nintendo <- nintendo |>
  left_join(select(cache, nombre, header_image), by = "nombre")

write_rds(nintendo, here("data", "procesados", "juegos_nintendo.rds"))
