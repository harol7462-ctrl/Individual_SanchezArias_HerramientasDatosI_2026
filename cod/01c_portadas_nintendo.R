library(dplyr)

nintendo <- readRDS("data/procesados/juegos_nintendo.rds") |>
  select(nombre, etiquetas, rating, anio, fuente)

portadas <- read.csv("data/raw/portadas_rawg.csv", fileEncoding = "UTF-8")

nintendo <- nintendo |> left_join(select(portadas, nombre, header_image), by = "nombre")

saveRDS(nintendo, "data/procesados/juegos_nintendo.rds")
