# Entrada: los juegos de Nintendo y la caché de portadas de RAWG (data/raw/portadas_rawg.csv)
# Salida: los juegos de Nintendo con su portada (data/procesados/juegos_nintendo.rds)

library(dplyr)
library(jsonlite)

nintendo <- readRDS("data/procesados/juegos_nintendo.rds") |>
  select(nombre, etiquetas, rating, anio, fuente)
portadas <- read.csv("data/raw/portadas_rawg.csv", fileEncoding = "UTF-8")

# Busca en RAWG los juegos que no están en la caché, si existe el archivo con la clave.
if (file.exists("config/clave_rawg.R")) {
  source("config/clave_rawg.R")
  for (nombre in setdiff(nintendo$nombre, portadas$nombre)) {
    url <- paste0("https://api.rawg.io/api/games?key=", rawg_key, "&page_size=1&search=",
                  URLencode(nombre, reserved = TRUE))
    imagen <- fromJSON(url)$results$background_image[1]
    portadas <- rbind(portadas, data.frame(nombre = nombre, nombre_rawg = NA,
                                           header_image = if (is.null(imagen)) NA else imagen))
  }
  write.csv(portadas, "data/raw/portadas_rawg.csv", row.names = FALSE, fileEncoding = "UTF-8")
}

nintendo <- nintendo |> left_join(select(portadas, nombre, header_image), by = "nombre")
saveRDS(nintendo, "data/procesados/juegos_nintendo.rds")
