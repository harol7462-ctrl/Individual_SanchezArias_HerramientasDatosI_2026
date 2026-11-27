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
etiquetas.fila    <- matrix(n.etiquetas, nrow = n.juegos, ncol = n.juegos)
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
# la matriz de mayor a menor; na.last = NA descarta completamente el propio juego y, si
# hay empate, se conserva el orden de la tabla. Si se indica una tienda, solo quedan los
# juegos de esa tienda. Finalmente, head() toma los primeros n.
posiciones.recomendadas <- function(indice.juego, matriz.similitud,
                                    n = n.recomendaciones, solo.fuente = NULL) {
  posiciones <- order(matriz.similitud[indice.juego, ], decreasing = TRUE, na.last = NA)
  if (!is.null(solo.fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo.fuente]
  }
  head(posiciones, n)
}

# Recibe la posición del juego elegido y las posiciones de sus
# recomendados. Devuelve un vector de textos con las etiquetas
# que comparte el elegido con cada recomendado.
etiquetas.comunes <- function(indice.juego, posiciones) {
  # Recorre las posiciones de los recomendados, donde j representa la posición
  # del recomendado que se está comparando.
  map_chr(posiciones, \(j) {
    # Compara las filas de ambos juegos en la matriz binaria.
    # Dentro de en.comun se almacena TRUE si los juegos tienen
    # la etiqueta o FALSE si no.
    en.comun <- matriz.binaria[indice.juego, ] & matriz.binaria[j, ]
    # Extrae los nombres de las categorías compartidas, donde en.comun es TRUE, sustituye
    # los guiones bajos por espacios y los pone en un solo texto.
    colnames(matriz.binaria)[en.comun] |>
      str_replace_all("_", " ") |>
      str_c(collapse = ", ")
  })
}

# Recibe el título del juego elegido, una matriz de similitud,
# la cantidad de recomendaciones y, opcionalmente, una tienda.
# Devuelve una tabla con los datos de los recomendados, sus
# similitudes y las etiquetas que comparten con el escogido.
recomendar <- function(titulo, matriz.similitud,
                       n = n.recomendaciones, solo.fuente = NULL) {
  # Busca en qué posición está el juego elegido en la tabla juegos.
  indice.juego <- which(juegos$titulo == titulo)
  # Obtiene las posiciones de los juegos más similares con la medida y la tienda indicadas.
  posiciones <- posiciones.recomendadas(indice.juego, matriz.similitud, n, solo.fuente)
  # Extrae las filas de los recomendados y agrega su similitud
  # con el elegido y las etiquetas que comparten.
  juegos[posiciones, ] |>
    mutate(
      similitud = matriz.similitud[indice.juego, posiciones],
      comunes   = etiquetas.comunes(indice.juego, posiciones)
    )
}
