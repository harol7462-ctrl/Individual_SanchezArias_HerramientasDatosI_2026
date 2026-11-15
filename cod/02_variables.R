library(tidyverse)
# Se almacena en la variable juegos los datos procesados anteriormente
juegos <- read_rds("data/procesados/juegos.rds")
# Se separan las etiquetas unificadas en filas, para posteriormente 
# eliminar las combinaciones juego-etiqueta que estén repetidas. El 
# resultado se almacena en juegos_etiquetas.
juegos_etiquetas <- juegos |>
  separate_rows(etiquetas, sep = "\\|") |>
  distinct(titulo, etiqueta = etiquetas)
# La matriz binaria se construye a partir de juegos_etiquetas.Se pone
# valor 1 a las etiquetas que tiene el juego. Al usar pivotwider, se usan
# los nombres de las etiquetas para las columnas y los valores salen de la
# columna valor;1 si tiene la etiqueta, 0 sino. Por ultimo, a las filas
# se les pone el nombre de cada juego y el resultado se convierte a matriz.
matriz_bin <- juegos_etiquetas |>
  mutate(valor = 1) |>
  pivot_wider(names_from = etiqueta, values_from = valor, values_fill = 0) |>
  column_to_rownames("titulo") |>
  as.matrix() 
write_rds(matriz_bin, "data/procesados/matriz_binaria.rds")