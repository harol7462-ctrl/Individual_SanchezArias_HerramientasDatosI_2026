library(tidyverse)

source("config/parametros.R")

matriz_bin <- read_rds("data/procesados/matriz_binaria.rds")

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

diag(sim_jaccard) <- NA
diag(sim_coseno)  <- NA

lista_top <- function(indice_juego, matriz_similitud) {
  order(-matriz_similitud[indice_juego, ])[seq_len(n_recomendaciones)]
}

etiquetas_comunes <- function(indice_juego, posiciones) {
  map_chr(posiciones, \(j) {
    en_comun <- matriz_bin[indice_juego, ] > 0 & matriz_bin[j, ] > 0
    str_c(str_replace_all(colnames(matriz_bin)[en_comun], "_", " "), collapse = ", ")
  })
}

recomendar <- function(titulo, matriz_similitud, n = n_recomendaciones, solo_fuente = NULL) {
  indice_juego <- which(juegos$titulo == titulo)

  posiciones <- lista_top(indice_juego, matriz_similitud)
  if (!is.null(solo_fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo_fuente]
  }
  posiciones <- head(posiciones, n)

  juegos[posiciones, ] |>
    mutate(
      similitud = matriz_similitud[indice_juego, posiciones],
      comunes   = etiquetas_comunes(indice_juego, posiciones)
    )
}
