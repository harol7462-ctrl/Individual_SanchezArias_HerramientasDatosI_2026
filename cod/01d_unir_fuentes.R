# Entrada: los juegos limpios de cada tienda (data/procesados/juegos_nintendo.rds y juegos_steam.rds)
# Salida: una sola tabla con los juegos de ambas tiendas (data/procesados/juegos.rds)

library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")
# Se leen los datos almacenados anteriormente. 
nintendo <- read_rds("data/procesados/juegos_nintendo.rds")
steam    <- read_rds("data/procesados/juegos_steam.rds")
# Se establece la semilla
set.seed(semilla) 
# Se ponen los juegos de ambas tiendas en una sola tabla, se cambian las etiquetas por 
# categorias comunes y se pone el titulo del juego junto a la tienda. Esto ultimo permite
# distinguir en caso de que un juego pertenezca a dos tiendas.
juegos <- bind_rows(nintendo, steam) |>
  mutate(etiquetas = unificar_etiquetas(etiquetas),
         titulo    = str_c(nombre, " (", fuente, ")")) |>
# Se ordena al azar para que el desempate no favorezca a ninguna tienda 
  arrange(sample(n())) |> 
  select(titulo, nombre, fuente, etiquetas, rating, anio, header_image)

write_rds(juegos, "data/procesados/juegos.rds")