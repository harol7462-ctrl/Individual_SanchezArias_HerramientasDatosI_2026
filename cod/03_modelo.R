# Entrada: la matriz binaria y los juegos (data/procesados/matriz_binaria.rds y juegos.rds)
# Salida: las matrices de similitud de Jaccard y coseno, junto con las funciones para recomendar

library(tidyverse)

source("config/parametros.R")

matriz.binaria <- read_rds("data/procesados/matriz_binaria.rds")
juegos <- read_rds("data/procesados/juegos.rds")

n.juegos <- nrow(matriz.binaria)
# El producto de la matriz binaria por su transpuesta da la cantidad de etiquetas que
# comparte cada par de juegos.
etiquetas.compartidas <- matriz.binaria %*% t(matriz.binaria)
# Cantidad de etiquetas de cada juego.
n.etiquetas <- rowSums(matriz.binaria)
# Con matrix() se repite el vector anterior en cada columna, de modo que cada celda de
# etiquetas.fila tiene la cantidad del juego de la fila; con t() se obtiene la del juego de
# la columna. Como las operaciones son celda por celda, así se calculan todos los pares a la vez.
etiquetas.fila <- matrix(n.etiquetas, nrow = n.juegos, ncol = n.juegos)
etiquetas.columna <- t(etiquetas.fila)

# Se redondea a 10 decimales para que dos similitudes iguales no difieran por errores de
# redondeo de la computadora, lo cual impediría detectar los empates.
sim.jaccard <- round(etiquetas.compartidas / (etiquetas.fila + etiquetas.columna - etiquetas.compartidas), 10)
sim.coseno  <- round(etiquetas.compartidas / sqrt(etiquetas.fila * etiquetas.columna), 10)
# La diagonal contiene la similitud de cada juego consigo mismo, que siempre vale 1.
# Se reemplaza por NA para que un juego no se recomiende a sí mismo.
diag(sim.jaccard) <- NA
diag(sim.coseno)  <- NA

# Devuelve las posiciones de los n juegos más similares al elegido. Se ordena su fila de
# la matriz de mayor a menor; na.last = NA descarta el propio juego y, si hay empate, se
# conserva el orden de la tabla. Si se indica una tienda, solo quedan los juegos de esa
# tienda. Finalmente, head() toma los primeros n.
posiciones.recomendadas <- function(indice.juego, matriz.similitud, n = n.recomendaciones, solo.fuente = NULL) {
  posiciones <- order(matriz.similitud[indice.juego, ], decreasing = TRUE, na.last = NA)
  if (!is.null(solo.fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo.fuente]
  }
  head(posiciones, n)
}
# Devuelve para cada recomendado las etiquetas que comparte con el juego elegido,
# separadas por comas. map_chr() recorre los recomendados y en.comun marca las etiquetas
# que tienen ambos; colnames() obtiene sus nombres, str_replace_all() cambia "_" por
# espacios y str_c() las une.
etiquetas.comunes <- function(indice.juego, posiciones) {
  map_chr(posiciones, \(j) {
    en.comun <- matriz.binaria[indice.juego, ] & matriz.binaria[j, ]
    colnames(matriz.binaria)[en.comun] |>
      str_replace_all("_", " ") |>
      str_c(collapse = ", ")
  })
}
# Devuelve la tabla de recomendados para un título. which() encuentra la fila del juego en
# la tabla juegos, posiciones.recomendadas() obtiene los recomendados y mutate() agrega la
# similitud y las etiquetas en común.
recomendar <- function(titulo, matriz.similitud, n = n.recomendaciones, solo.fuente = NULL){
  indice.juego <- which(juegos$titulo == titulo)
  posiciones <- posiciones.recomendadas(indice.juego, matriz.similitud, n, solo.fuente)
  juegos[posiciones, ] |>
    mutate(
      similitud = matriz.similitud[indice.juego, posiciones],
      comunes   = etiquetas.comunes(indice.juego, posiciones)
    )
}
