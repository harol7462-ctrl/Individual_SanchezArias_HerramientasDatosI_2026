library(tidyverse)
library(here)

source(here("config", "parametros.R"))

matriz_bin <- read_rds(here("data", "procesados", "matriz_binaria.rds"))

juegos <- tibble(titulo = rownames(matriz_bin)) |>
  left_join(read_rds(here("data", "procesados", "juegos.rds")), by = "titulo")

n_juegos <- nrow(matriz_bin)

interseccion <- matriz_bin %*% t(matriz_bin)

n_etiquetas <- rowSums(matriz_bin)
n_i <- matrix(n_etiquetas, nrow = n_juegos, ncol = n_juegos)
n_j <- t(n_i)

sim_jaccard <- round(interseccion / (n_i + n_j - interseccion), 10)
sim_coseno  <- round(interseccion / sqrt(n_i * n_j), 10)

diag(sim_jaccard) <- NA
diag(sim_coseno)  <- NA

ordenar_vecinos <- function(i, sim) {
  order(-sim[i, ])
}

lista_top <- function(i, sim) {
  ordenar_vecinos(i, sim)[seq_len(n_recomendaciones)]
}

etiquetas_comunes <- function(i, posiciones) {
  map_chr(posiciones, \(j) {
    en_comun <- matriz_bin[i, ] > 0 & matriz_bin[j, ] > 0
    str_c(str_replace_all(colnames(matriz_bin)[en_comun], "_", " "), collapse = ", ")
  })
}

recomendar <- function(titulo, sim, n = n_recomendaciones, solo_fuente = NULL) {
  i <- which(juegos$titulo == titulo)

  posiciones <- ordenar_vecinos(i, sim)
  posiciones <- posiciones[posiciones != i]
  if (!is.null(solo_fuente)) {
    posiciones <- posiciones[juegos$fuente[posiciones] == solo_fuente]
  }
  posiciones <- head(posiciones, n)

  juegos[posiciones, ] |>
    mutate(
      similitud = sim[i, posiciones],
      comunes   = etiquetas_comunes(i, posiciones)
    )
}
