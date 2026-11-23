# Entrada: la matriz binaria y los juegos (data/procesados/matriz_binaria.rds y juegos.rds)
# Salida: las matrices de similitud de Jaccard y coseno, junto con las funciones para recomendar

library(tidyverse)

source("config/parametros.R")

matriz_binaria <- read_rds("data/procesados/matriz_binaria.rds")
juegos <- read_rds("data/procesados/juegos.rds")

n_juegos <- nrow(matriz_binaria)
#Al multiplicar la matriz binaria por su transpuesta se obtiene una matriz con la cantidad de etiquetas que 
#comparte un juego con otro
etiquetas_compartidas <- matriz_binaria %*% t(matriz_binaria)
#Vector con la cantidad de etiquetas de cada juego
n_etiquetas <- rowSums(matriz_binaria)
# Con outer() se forman las matrices con la suma y el producto de la cantidad de
# etiquetas de cada par de juegos (se usan en los divisores de Jaccard y coseno).
suma_etiquetas     <- outer(n_etiquetas, n_etiquetas, "+")
producto_etiquetas <- outer(n_etiquetas, n_etiquetas, "*")

# Se redondea a 10 decimales para que dos similitudes iguales no queden distintas
# por errores de la computadora, si no los empates no se detectan bien.
sim_jaccard <- round(etiquetas_compartidas / (suma_etiquetas - etiquetas_compartidas), 10)
sim_coseno  <- round(etiquetas_compartidas / sqrt(producto_etiquetas), 10)
# En la diagonal de la matriz se encuentra la similitud de un juego consigo mismo.
# Se pone NA para evitar que salga en las recomendaciones principales (por ser el
# mismo juego debería tener similitud 1). 
diag(sim_jaccard) <- NA
diag(sim_coseno)  <- NA

# Entrada: la posición del juego elegido, la matriz de similitud, la cantidad de
# recomendaciones y la tienda (opcional).
# Salida: las posiciones de los juegos más similares, de mayor a menor.
# La función ordena los juegos mediante order() y, con na.last = NA, deja fuera el
# propio juego. Finalmente, si se escogió una tienda, se quedan solo los de esa tienda.
posiciones_recomendadas <- function(indice_juego, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL) {
  posiciones <- order(-matriz_similitud[indice_juego, ], na.last = NA)
  if (!is.null(solo_fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo_fuente]
  }
  head(posiciones, n)
}
# Devuelve las etiquetas que el juego elegido comparte con cada recomendado, separadas por comas.

etiquetas_comunes <- function(indice_juego, posiciones) {
  map_chr(posiciones, \(j) {
    en_comun <- matriz_binaria[indice_juego, ] > 0 & matriz_binaria[j, ] > 0
    str_c(str_replace_all(colnames(matriz_binaria)[en_comun], "_", " "), collapse = ", ")
  })
}

recomendar <- function(titulo, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL){
  # Con which se encuentra la posición del juego elegido. 
  indice_juego <- which(juegos$titulo == titulo)
  posiciones <- posiciones_recomendadas(indice_juego, matriz_similitud, n, solo_fuente)
  # A la tabla con los juegos recomendados se le añade la similitud entre 0 y 1, junto
  # con las etiquetas en comun, calculadas con una función anterior.
  juegos[posiciones, ] |>
    mutate(
      similitud = matriz_similitud[indice_juego, posiciones],
      comunes   = etiquetas_comunes(indice_juego, posiciones)
    )
}
