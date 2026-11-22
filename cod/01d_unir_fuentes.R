# Entrada: los juegos limpios de cada tienda (data/procesados/juegos_nintendo.rds y juegos_steam.rds)
# Salida: una sola tabla con los juegos de ambas tiendas (data/procesados/juegos.rds)

library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")

nintendo <- read_rds("data/procesados/juegos_nintendo.rds")
steam    <- read_rds("data/procesados/juegos_steam.rds")

set.seed(semilla) 
juegos <- bind_rows(nintendo, steam) |>
  mutate(etiquetas = unificar_etiquetas(etiquetas),
         titulo    = str_c(nombre, " (", fuente, ")")) |>
# Se ordena al azar para que el desempate no favorezca a ninguna tienda 
  arrange(sample(n())) |> 
  select(titulo, nombre, fuente, etiquetas, rating, anio, header_image)

write_rds(juegos, "data/procesados/juegos.rds")