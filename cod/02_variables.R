library(tidyverse)

juegos <- read_rds("data/procesados/juegos.rds")

lista_etiquetas <- str_split(juegos$etiquetas, "\\|")
nombres_etiquetas <- unique(unlist(lista_etiquetas))

matriz.binaria <- matrix(0, nrow = nrow(juegos), ncol = length(nombres_etiquetas),
                     dimnames = list(juegos$titulo, nombres_etiquetas))

for (i in seq_len(nrow(juegos))) {
  matriz.binaria[i, lista_etiquetas[[i]]] <- 1
}

write_rds(matriz.binaria, "data/procesados/matriz_binaria.rds")
