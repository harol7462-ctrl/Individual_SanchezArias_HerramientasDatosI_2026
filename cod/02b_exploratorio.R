# Entrada: la tabla con los juegos de ambas tiendas (data/procesados/juegos.rds)
# Salida: los datos del análisis exploratorio (data/procesados/exploratorio.rds)

library(tidyverse)

juegos <- read_rds("data/procesados/juegos.rds")

# Se cuenta la cantidad de etiquetas de cada juego (una más que la cantidad de "|") y,
# con add_count(), cuántos juegos de ambas tiendas tienen la misma combinación.
juegos_etiquetas <- juegos |>
  mutate(n_etiquetas = str_count(etiquetas, fixed("|")) + 1) |>
  add_count(etiquetas, name = "misma_combinacion")

# Un juego con combinación repetida la comparte con al menos otros cinco, es decir,
# la tienen seis o más contándolo a él.
resumen_tienda <- juegos_etiquetas |>
  group_by(fuente) |>
  summarise(
    promedio_etiquetas = mean(n_etiquetas),
    combinaciones      = n_distinct(etiquetas),
    pct_repetida       = mean(misma_combinacion >= 6),
    pct_unica          = mean(misma_combinacion == 1)
  )

# Porcentaje de juegos de cada tienda según su cantidad de etiquetas.
distribucion <- juegos_etiquetas |>
  count(fuente, n_etiquetas, name = "juegos") |>
  group_by(fuente) |>
  mutate(pct = juegos / sum(juegos)) |>
  ungroup()

combinaciones <- juegos |>
  count(fuente, etiquetas, name = "juegos", sort = TRUE)

# Con separate_rows() se pone cada etiqueta en su propia fila para poder contarlas.
categorias <- juegos |>
  separate_rows(etiquetas, sep = "[|]") |>
  count(fuente, etiquetas, name = "juegos", sort = TRUE)

exploratorio <- list(
  resumen       = resumen_tienda,
  distribucion  = distribucion,
  combinaciones = combinaciones,
  categorias    = categorias
)

write_rds(exploratorio, "data/procesados/exploratorio.rds")
