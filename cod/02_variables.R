library(tidyverse)

juegos <- read_rds("data/procesados/juegos.rds")

etiquetas_por_juego <- str_split(juegos$etiquetas, "\\|")
nombres_etiquetas <- unique(unlist(etiquetas_por_juego))

matriz_binaria <- matrix(0, nrow = nrow(juegos), ncol = length(nombres_etiquetas),
                     dimnames = list(juegos$titulo, nombres_etiquetas))

for (i in seq_len(nrow(juegos))) {
  matriz_binaria[i, etiquetas_por_juego[[i]]] <- 1
}

write_rds(matriz_binaria, "data/procesados/matriz_binaria.rds")
