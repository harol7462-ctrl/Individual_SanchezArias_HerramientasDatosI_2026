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
# categorías comunes y se pone el título del juego junto a la tienda. Esto último permite
# distinguir en caso de que un juego pertenezca a dos tiendas.
juegos <- bind_rows(nintendo, steam) |>
  mutate(etiquetas = unificar.etiquetas(etiquetas),
         titulo    = str_c(nombre, " (", fuente, ")")) |>
  # bind_rows() deja primero los juegos de Nintendo y, en los empates, se recomienda el
  # juego que aparece antes en la tabla. Entonces se ordena al azar con sample() para que
  # los juegos de Nintendo no tengan ventaja de ser recomendados con respecto a Steam. 
  arrange(sample(n())) |> 
  select(titulo, nombre, fuente, etiquetas, rating, anio, header_image)

write_rds(juegos, "data/procesados/juegos.rds")