# Entrada: la tabla con los juegos de ambas tiendas (data/procesados/juegos.rds)
# Salida: la matriz binaria de juegos por etiquetas (data/procesados/matriz_binaria.rds)

library(tidyverse)

juegos <- read_rds("data/procesados/juegos.rds")

# Con str_split() se separan las etiquetas de cada juego, con unlist() se juntan en un
# solo vector y con unique() se quitan las repetidas.
etiquetas.por.juego <- str_split(juegos$etiquetas, "\\|")
nombres.etiquetas <- unique(unlist(etiquetas.por.juego))

# Se crea una matriz con ceros para después rellenarla. Sus dimensiones son el número de
# juegos y el de etiquetas.
matriz.binaria <- matrix(0, nrow = nrow(juegos), ncol = length(nombres.etiquetas),
                         dimnames = list(juegos$titulo, nombres.etiquetas))

# Se recorre cada juego (fila), se pone un 1 si el juego tiene la etiqueta o 0 de lo
# contrario.
for (i in seq_len(nrow(juegos))) {
  matriz.binaria[i, etiquetas.por.juego[[i]]] <- 1
}

write_rds(matriz.binaria, "data/procesados/matriz_binaria.rds")
