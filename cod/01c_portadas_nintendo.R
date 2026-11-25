# Entrada: los juegos de Nintendo y la caché de portadas de RAWG (data/raw/portadas_rawg.csv)
# Salida: los juegos de Nintendo con su portada (data/procesados/juegos_nintendo.rds)

library(dplyr)

# Se quita la portada, por si el script ya se había corrido, para que no se repita.
nintendo <- readRDS("data/procesados/juegos_nintendo.rds") |>
  select(nombre, etiquetas, rating, anio, fuente)

portadas <- read.csv("data/raw/portadas_rawg.csv", fileEncoding = "UTF-8")

# Con left_join() se le agrega la portada a cada juego según su nombre
# (los que no tienen portada quedan en NA).
nintendo <- nintendo |> left_join(select(portadas, nombre, header_image), by = "nombre")
# Se guarda la tabla de Nintendo. 
saveRDS(nintendo, "data/procesados/juegos_nintendo.rds")
