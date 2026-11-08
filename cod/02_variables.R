library(tidyverse)

juegos <- read_rds("data/procesados/juegos.rds")

etiquetas_largo <- juegos |>
  separate_rows(etiquetas, sep = "\\|") |>
  distinct(titulo, etiqueta = etiquetas)

matriz_bin <- etiquetas_largo |>
  mutate(valor = 1) |>
  pivot_wider(names_from = etiqueta, values_from = valor, values_fill = 0) |>
  column_to_rownames("titulo") |>
  as.matrix() 

write_rds(matriz_bin, "data/procesados/matriz_binaria.rds")