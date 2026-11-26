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
# Con matrix() se repite en cada columna el vector con la cantidad de etiquetas de cada
# juego, por lo que etiquetas_fila tiene en cada celda la cantidad del juego de la fila.
# Con t() se transpone la matriz, cambiando filas por columnas, con lo que etiquetas_columna
# tiene la del juego de la columna. Dado que las operaciones son celda por celda, esto
# permite comparar todos los pares a la vez.
etiquetas_fila <- matrix(n_etiquetas, nrow = n_juegos, ncol = n_juegos)
etiquetas_columna <- t(etiquetas_fila)

# Se redondea a 10 decimales para que dos similitudes iguales no queden distintas
# por errores de la computadora, si no los empates no se detectan bien.
sim_jaccard <- round(etiquetas_compartidas / (etiquetas_fila + etiquetas_columna - etiquetas_compartidas), 10)
sim_coseno  <- round(etiquetas_compartidas / sqrt(etiquetas_fila * etiquetas_columna), 10)
# En la diagonal de la matriz se encuentra la similitud de un juego consigo mismo.
# Se pone NA para evitar que salga en las recomendaciones principales (por ser el
# mismo juego debería tener similitud 1). 
diag(sim_jaccard) <- NA
diag(sim_coseno)  <- NA


# Se buscan los juegos que más etiquetas comparten con el juego elegido. Para obtener las 
# primeras n_recomendaciones se extrae la fila del juego indicado dentro de la matriz de 
# similitud y se ordena de mayor a menor. Por ultimo se usa head() para mostrar solo las 
# recomendaciones requeridas. 
posiciones_recomendadas <- function(indice_juego, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL) {
  posiciones <- order(matriz_similitud[indice_juego, ], decreasing = TRUE, na.last = NA)
  if (!is.null(solo_fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo_fuente]
  }
  head(posiciones, n)
}
# Esta función determina cuáles etiquetas comparte el juego con cada recomendado. Con
# map_chr() se recorren los recomendados y en_comun indica las etiquetas que tienen ambos.
# Con colnames() se obtienen los nombres, str_replace_all() cambian los "_" por espacios
# y str_c() los une. Devuelve un texto por recomendado, con las etiquetas en común separado
# por comas.
etiquetas_comunes <- function(indice_juego, posiciones) {
  map_chr(posiciones, \(j) {
    en_comun <- matriz_binaria[indice_juego, ] & matriz_binaria[j, ]
    colnames(matriz_binaria)[en_comun] |>
      str_replace_all("_", " ") |>
      str_c(collapse = ", ")
  })
}
# Esta función recomienda juegos a partir de un título. which() encuentra la posición
# del juego en la matriz juegos y con posiciones_recomendadas() obtiene las recomendaciones
# . Con mutate() se agrega la similitud y etiquetas compartidas. 

recomendar <- function(titulo, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL){
  indice_juego <- which(juegos$titulo == titulo)
  posiciones <- posiciones_recomendadas(indice_juego, matriz_similitud, n, solo_fuente)
  juegos[posiciones, ] |>
    mutate(
      similitud = matriz_similitud[indice_juego, posiciones],
      comunes   = etiquetas_comunes(indice_juego, posiciones)
    )
}
