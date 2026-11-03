library(tidyverse)
library(here)

source(here("config", "parametros.R"))

juegos <- read_rds(here("data", "procesados", "juegos.rds"))

etiquetas_largo <- juegos |>
  separate_rows(etiquetas, sep = "\\|") |>
  distinct(titulo, etiqueta = etiquetas)

etiquetas_validas <- etiquetas_largo |>
  count(etiqueta) |>
  filter(n >= min_juegos_etiqueta) |>
  pull(etiqueta) 

matriz_bin <- etiquetas_largo |>
  filter(etiqueta %in% etiquetas_validas) |>
  mutate(valor = 1) |>
  pivot_wider(names_from = etiqueta, values_from = valor, values_fill = 0) |>
  column_to_rownames("titulo") |>
  as.matrix() 

write_rds(matriz_bin, here("data", "procesados", "matriz_binaria.rds"))