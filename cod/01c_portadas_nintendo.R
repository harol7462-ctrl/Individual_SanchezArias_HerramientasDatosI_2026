library(tidyverse)
library(jsonlite)

nintendo <- read_rds("data/procesados/juegos_nintendo.rds") |>
  select(nombre, etiquetas, rating, anio, fuente)

ruta.cache <- "data/raw/portadas_rawg.csv"

if (file.exists(ruta.cache)) {
  cache <- read.csv(ruta.cache, fileEncoding = "UTF-8")
} else {
  cache <- data.frame(nombre = character(), nombre_rawg = character(),
                      header_image = character())
}

buscar_json <- possibly(fromJSON, otherwise = NULL)
buscar_portada <- function(nombre) {
  url <- str_c("https://api.rawg.io/api/games?key=", rawg_key,
               "&search=", URLencode(nombre, reserved = TRUE),
               "&search_precise=true&page_size=1")
  respuesta <- buscar_json(url)
  Sys.sleep(0.3)
  if (is.null(respuesta)) return(NULL)
  resultado <- respuesta$results
  if (!is.data.frame(resultado) || nrow(resultado) == 0) {
    return(tibble(nombre, nombre_rawg = NA_character_, header_image = NA_character_))
  }
  tibble(nombre, nombre_rawg = resultado$name[1], header_image = resultado$background_image[1])
}

if (file.exists("config/clave_rawg.R")) {
  source("config/clave_rawg.R")
  pendientes <- setdiff(nintendo$nombre, cache$nombre)
  nuevos <- map(pendientes, buscar_portada) |> list_rbind()
  cache <- list_rbind(list(cache, nuevos)) |> distinct(nombre, .keep_all = TRUE)
  write_csv(cache, ruta.cache)
}

nintendo <- nintendo |> left_join(select(cache, nombre, header_image), by = "nombre")

write_rds(nintendo, "data/procesados/juegos_nintendo.rds")
