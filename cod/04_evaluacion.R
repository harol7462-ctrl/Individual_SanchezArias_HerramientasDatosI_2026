library(tidyverse)

source("cod/03_modelo.R")

medidas <- list(jaccard = sim_jaccard, coseno = sim_coseno)

listas <- map(medidas, \(sim) map(seq_len(n_juegos), lista_top, matriz_similitud = sim))

tamano_empate <- function(indice_juego, matriz_similitud) {
  valores <- sort(matriz_similitud[indice_juego, ], decreasing = TRUE)
  if (valores[n_recomendaciones] == valores[n_recomendaciones + 1]) {
    sum(valores == valores[n_recomendaciones])
  } else {
    1L
  }
}

por_juego <- tibble(
  fuente         = juegos$fuente,
  tamano_jaccard = map_int(seq_len(n_juegos), tamano_empate, matriz_similitud = sim_jaccard),
  tamano_coseno  = map_int(seq_len(n_juegos), tamano_empate, matriz_similitud = sim_coseno)
)

tabla_empates <- por_juego |>
  group_by(fuente) |>
  summarise(
    juegos            = n(),
    promedio_jaccard  = mean(tamano_jaccard),
    promedio_coseno   = mean(tamano_coseno),
    maximo_jaccard    = max(tamano_jaccard),
    maximo_coseno     = max(tamano_coseno),
    pct_coseno_menor  = mean(tamano_coseno < tamano_jaccard),
    pct_jaccard_menor = mean(tamano_jaccard < tamano_coseno)
  )

coincidencia <- tibble(
  fuente        = juegos$fuente,
  coinciden     = map2_int(listas$jaccard, listas$coseno, \(a, b) sum(a %in% b)),
  mismo_primero = map2_lgl(listas$jaccard, listas$coseno, \(a, b) a[1] == b[1])
)

coincidencia_fuente <- coincidencia |>
  group_by(fuente) |>
  summarise(
    promedio          = mean(coinciden),
    pct_identicas     = mean(coinciden == n_recomendaciones),
    pct_mismo_primero = mean(mismo_primero)
  )

origen <- map(listas, \(lista) {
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

veces_recomendado <- map(listas, \(lista) {
  tibble(
    fuente = juegos$fuente,
    veces  = map_int(seq_len(n_juegos), \(j) sum(unlist(lista) == j))
  )
}) |>
  list_rbind(names_to = "medida")

cobertura <- veces_recomendado |>
  summarise(cobertura = mean(veces > 0), .by = c(medida, fuente))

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
  coincidencia  = coincidencia_fuente,
  origen        = origen
)

write_rds(resultados, "data/procesados/resultados.rds")
