library(tidyverse)

source("cod/03_modelo.R")

medidas <- list(jaccard = sim_jaccard, coseno = sim_coseno)

listas.recomendacion <- map(medidas, \(sim) map(seq_len(n_juegos), posiciones.recomendadas, matriz_similitud = sim))

tamano_empate <- function(indice_juego, matriz_similitud) {
  similitudes.ordenadas <- sort(matriz_similitud[indice_juego, ], decreasing = TRUE)
  if (similitudes.ordenadas[n_recomendaciones] == similitudes.ordenadas[n_recomendaciones + 1]) {
    sum(similitudes.ordenadas == similitudes.ordenadas[n_recomendaciones])
  } else {
    1L
  }
}

metricas.por.juego <- tibble(
  fuente         = juegos$fuente,
  tamano_jaccard = map_int(seq_len(n_juegos), tamano_empate, matriz_similitud = sim_jaccard),
  tamano_coseno  = map_int(seq_len(n_juegos), tamano_empate, matriz_similitud = sim_coseno),
  juegos.en.comun = map2_int(listas.recomendacion$jaccard, listas.recomendacion$coseno,
                             \(lista.jaccard, lista.coseno) sum(lista.jaccard %in% lista.coseno)),
  mismo_primero  = map2_lgl(listas.recomendacion$jaccard, listas.recomendacion$coseno,
                            \(lista.jaccard, lista.coseno) lista.jaccard[1] == lista.coseno[1])
)

tabla_empates <- metricas.por.juego |>
  group_by(fuente) |>
  summarise(
    juegos            = n(),
    pct_empate        = mean(tamano_jaccard > 1),
    promedio_jaccard  = mean(tamano_jaccard),
    promedio_coseno   = mean(tamano_coseno),
    pct_coseno_menor  = mean(tamano_coseno < tamano_jaccard),
    pct_jaccard_menor = mean(tamano_jaccard < tamano_coseno)
  )

tabla.coincidencia <- metricas.por.juego |>
  group_by(fuente) |>
  summarise(
    promedio          = mean(juegos.en.comun),
    pct_identicas     = mean(juegos.en.comun == n_recomendaciones),
    pct_mismo_primero = mean(mismo_primero)
  )

origen <- map(listas.recomendacion, \(lista) {
  tibble(
    fuente_elegido     = rep(juegos$fuente, each = n_recomendaciones),
    fuente_recomendado = juegos$fuente[unlist(lista)]
  )
}) |>
  list_rbind(names_to = "medida") |>
  count(medida, fuente_elegido, fuente_recomendado) |>
  group_by(medida, fuente_elegido) |>
  mutate(pct = n / sum(n)) |>
  ungroup()

veces_recomendado <- map(listas.recomendacion, \(lista) {
  tibble(
    fuente = juegos$fuente,
    veces  = tabulate(unlist(lista), nbins = n_juegos)
  )
}) |>
  list_rbind(names_to = "medida")

cobertura <- veces_recomendado |>
  group_by(medida, fuente) |>
  summarise(cobertura = mean(veces > 0), .groups = "drop")

concentracion <- veces_recomendado |>
  arrange(medida, fuente, desc(veces)) |>
  group_by(medida, fuente) |>
  summarise(
    concentracion = sum(head(veces, round(0.1 * n()))) / sum(veces),
    .groups = "drop"
  )

resultados <- list(
  empates       = tabla_empates,
  cobertura     = cobertura,
  concentracion = concentracion,
  coincidencia  = tabla.coincidencia,
  origen        = origen
)

write_rds(resultados, "data/procesados/resultados.rds")
