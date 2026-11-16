library(tidyverse)

source("config/parametros.R")

nintendo <- read_rds("data/procesados/juegos_nintendo.rds")
steam    <- read_rds("data/procesados/juegos_steam.rds")

source("config/equivalencias.R")

set.seed(semilla) 
juegos <- list_rbind(list(nintendo, steam)) |>
  mutate(etiquetas = unificar_etiquetas(etiquetas)) |>
  filter(etiquetas != "") |>
  mutate(titulo = str_c(nombre, " (", fuente, ")")) |>
# Se ordena al azar para que el desempate no favorezca a ninguna tienda 
  arrange(sample(n())) |> 
  select(titulo, nombre, fuente, etiquetas, rating, anio, header_image)

write_rds(juegos, "data/procesados/juegos.rds")