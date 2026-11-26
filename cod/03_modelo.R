# Entrada: la matriz binaria y los juegos (data/procesados/matriz_binaria.rds y juegos.rds)
# Salida: las matrices de similitud de Jaccard y coseno, junto con las funciones para recomendar

library(tidyverse)

source("config/parametros.R")

matriz_binaria <- read_rds("data/procesados/matriz_binaria.rds")
juegos <- read_rds("data/procesados/juegos.rds")

n_juegos <- nrow(matriz_binaria)
# El producto de la matriz binaria por su transpuesta da la cantidad de etiquetas que
# comparte cada par de juegos.
etiquetas_compartidas <- matriz_binaria %*% t(matriz_binaria)
# Cantidad de etiquetas de cada juego.
n_etiquetas <- rowSums(matriz_binaria)
# Con matrix() se repite el vector anterior en cada columna, de modo que cada celda de
# etiquetas_fila tiene la cantidad del juego de la fila; con t() se obtiene la del juego de
# la columna. Como las operaciones son celda por celda, así se calculan todos los pares a la vez.
etiquetas_fila <- matrix(n_etiquetas, nrow = n_juegos, ncol = n_juegos)
etiquetas_columna <- t(etiquetas_fila)

# Se redondea a 10 decimales para que dos similitudes iguales no difieran por errores de
# redondeo de la computadora, lo cual impediría detectar los empates.
sim_jaccard <- round(etiquetas_compartidas / (etiquetas_fila + etiquetas_columna - etiquetas_compartidas), 10)
sim_coseno  <- round(etiquetas_compartidas / sqrt(etiquetas_fila * etiquetas_columna), 10)
# La diagonal contiene la similitud de cada juego consigo mismo, que siempre vale 1.
# Se reemplaza por NA para que un juego no se recomiende a sí mismo.
diag(sim_jaccard) <- NA
diag(sim_coseno)  <- NA

# Devuelve las posiciones de los n juegos más similares al elegido. Se ordena su fila de
# la matriz de mayor a menor; na.last = NA descarta el propio juego y, si hay empate, se
# conserva el orden de la tabla. Si se indica una tienda, solo quedan los juegos de esa
# tienda. Finalmente, head() toma los primeros n.
posiciones_recomendadas <- function(indice_juego, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL) {
  posiciones <- order(matriz_similitud[indice_juego, ], decreasing = TRUE, na.last = NA)
  if (!is.null(solo_fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo_fuente]
  }
  head(posiciones, n)
}
# Devuelve, para cada recomendado, las etiquetas que comparte con el juego elegido,
# separadas por comas. map_chr() recorre los recomendados y en_comun marca las etiquetas
# que tienen ambos; colnames() obtiene sus nombres, str_replace_all() cambia "_" por
# espacios y str_c() las une.
etiquetas_comunes <- function(indice_juego, posiciones) {
  map_chr(posiciones, \(j) {
    en_comun <- matriz_binaria[indice_juego, ] & matriz_binaria[j, ]
    colnames(matriz_binaria)[en_comun] |>
      str_replace_all("_", " ") |>
      str_c(collapse = ", ")
  })
}
# Devuelve la tabla de recomendados para un título. which() encuentra la fila del juego en
# la tabla juegos, posiciones_recomendadas() obtiene los recomendados y mutate() agrega la
# similitud y las etiquetas en común.
recomendar <- function(titulo, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL){
  indice_juego <- which(juegos$titulo == titulo)
  posiciones <- posiciones_recomendadas(indice_juego, matriz_similitud, n, solo_fuente)
  juegos[posiciones, ] |>
    mutate(
      similitud = matriz_similitud[indice_juego, posiciones],
      comunes   = etiquetas_comunes(indice_juego, posiciones)
    )
}
