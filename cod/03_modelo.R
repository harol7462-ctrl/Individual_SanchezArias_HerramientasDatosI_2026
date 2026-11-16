library(tidyverse)

source("config/parametros.R")

matriz_bin <- read_rds("data/procesados/matriz_binaria.rds")
# Se construye juegos como un tibble cuya columna "titulo" posee los nombres de losjuegos
# .Con leftjoin se añade la info de juegos.rds(portadas,fuente, entre otras).
juegos <- tibble(titulo = rownames(matriz_bin)) |>
  left_join(read_rds("data/procesados/juegos.rds"), by = "titulo")

n_juegos <- nrow(matriz_bin)
#Al multiplicar la matriz binaria por su transpuesta se obtiene una matriz con la cantidad de etiquetas que 
#comparte un juego con otro
etiquetas_compartidas <- matriz_bin %*% t(matriz_bin)
#Vector con la cantidad de etiquetas de cada juego
n_etiquetas <- rowSums(matriz_bin)
#Se forma una matriz con la candidad de etiquetas de cada juego, repetida n_juegos veces
etiquetas_a <- matrix(n_etiquetas, nrow = n_juegos, ncol = n_juegos)
etiquetas_b <- t(etiquetas_a)

sim_jaccard <- round(etiquetas_compartidas / (etiquetas_a + etiquetas_b - etiquetas_compartidas), 10)
sim_coseno  <- round(etiquetas_compartidas / sqrt(etiquetas_a * etiquetas_b), 10)
# En la diagonal de la matriz se encuentra la similitud de un juego consigo mismo.
# Se pone NA para evitar que salga en las recomendaciones principales (por ser el
# mismo juego debería tener similitud 1). 
diag(sim_jaccard) <- NA
diag(sim_coseno)  <- NA
# La función ordena de manera descendente la fila(vector) del juego elegido. Posteriormente,
# se devuelven las posiciones que estan en el rango de 1 a n_recomendaciones.
lista_top <- function(indice_juego, matriz_similitud) {
  order(-matriz_similitud[indice_juego, ])[seq_len(n_recomendaciones)]
}
# La función determina cuáles etiquetas comparten los juegos. map_chr recorre las 
# posiciones de los juegos recomendados, donde j representa la posición de cada uno. 
# en_comun compara las etiquetas de ambos juegos y devuelve TRUE si ambos tienen la 
# etiqueta y FALSE de lo contrario. Finalmente, se obtienen los nombres de las etiquetas 
# compartidas, se reemplazan los guiones bajos por espacios y se unen con comas.

etiquetas_comunes <- function(indice_juego, posiciones) {
  map_chr(posiciones, \(j) {
    en_comun <- matriz_bin[indice_juego, ] > 0 & matriz_bin[j, ] > 0
    str_c(str_replace_all(colnames(matriz_bin)[en_comun], "_", " "), collapse = ", ")
  })
}

recomendar <- function(titulo, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL){
  # Con which se encuentra la posición del juego elegido. 
  indice_juego <- which(juegos$titulo == titulo)
  # Se ordenan todos los juegos de mayor a menor similitud, sin cortar todavía, puesto
  # que si se filtra por tienda después de tomar los primeros podrían quedar menos de n.
  # Con na.last = NA se quita el propio juego, que tiene NA en la diagonal.
  posiciones <- order(-matriz_similitud[indice_juego, ], na.last = NA)
  # Si se especifica solo recomendaciones de Nintendo o Steam, se escogen las posiciones
  # cuya fuente coincida.
  if (!is.null(solo_fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo_fuente]
  }
  # Se muestran solo las primeras n recomendaciones.
  posiciones <- head(posiciones, n)
  # A la tabla con los juegos recomendados se le añade la similitud entre 0 y 1, junto
  # con las etiquetas en comun, calculadas con una función anterior.
  juegos[posiciones, ] |>
    mutate(
      similitud = matriz_similitud[indice_juego, posiciones],
      comunes   = etiquetas_comunes(indice_juego, posiciones)
    )
}