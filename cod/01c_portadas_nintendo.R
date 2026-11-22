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

buscar.portada <- function(nombre, clave) {
  url <- paste0("https://api.rawg.io/api/games?key=", clave,
                "&search=", URLencode(nombre, reserved = TRUE),
                "&search_precise=true&page_size=1")
  resultados <- fromJSON(url)$results

  if (length(resultados) == 0) {
    return(data.frame(nombre = nombre, nombre_rawg = NA, header_image = NA))
  }

  data.frame(nombre = nombre,
             nombre_rawg = resultados$name[1],
             header_image = resultados$background_image[1])
}

if (file.exists("config/clave_rawg.R")) {
  source("config/clave_rawg.R")
  pendientes <- nintendo$nombre[!(nintendo$nombre %in% cache$nombre)]
  for (nombre in pendientes) {
    cache <- rbind(cache, buscar.portada(nombre, rawg_key))
    write.csv(cache, ruta.cache, row.names = FALSE, fileEncoding = "UTF-8")
    Sys.sleep(0.3)
  }
}

nintendo <- nintendo |> left_join(select(cache, nombre, header_image), by = "nombre")

write_rds(nintendo, "data/procesados/juegos_nintendo.rds")
