library(tidyverse)
library(here)

source(here("cod", "03_modelo.R"))

medidas <- list(jaccard = sim_jaccard, coseno = sim_coseno)

listas <- map(medidas, \(sim) map(seq_len(n_juegos), lista_top, sim = sim))

hay_empate <- function(i, sim) {
  v <- sort(sim[i, ], decreasing = TRUE)
  v[n_recomendaciones] == v[n_recomendaciones + 1]
}

empates <- tibble(
  fuente  = juegos$fuente,
  jaccard = map_lgl(seq_len(n_juegos), hay_empate, sim = sim_jaccard),
  coseno  = map_lgl(seq_len(n_juegos), hay_empate, sim = sim_coseno)
)

tabla_empates <- empates |>
  group_by(fuente) |>
  summarise(
    juegos      = n(),
    n_jaccard   = sum(jaccard),
    n_coseno    = sum(coseno),
    pct_jaccard = mean(jaccard),
    pct_coseno  = mean(coseno)
  )

valores_distintos <- tibble(
  fuente  = juegos$fuente,
  jaccard = map_int(seq_len(n_juegos), \(i) n_distinct(sim_jaccard[i, ], na.rm = TRUE)),
  coseno  = map_int(seq_len(n_juegos), \(i) n_distinct(sim_coseno[i, ], na.rm = TRUE))
) |>
  group_by(fuente) |>
  summarise(jaccard = mean(jaccard), coseno = mean(coseno))

perfil_repetido <- duplicated(matriz_bin) | duplicated(matriz_bin, fromLast = TRUE)

perfiles <- tibble(fuente = juegos$fuente, perfil_repetido) |>
  group_by(fuente) |>
  summarise(pct_perfil_repetido = mean(perfil_repetido))

nunca_recomendados <- map(listas, \(lista) {
  veces <- tabulate(list_c(lista), nbins = n_juegos)
  tibble(fuente = juegos$fuente, nunca = veces == 0)
}) |>
  list_rbind(names_to = "medida") |>
  group_by(medida, fuente) |>
  summarise(pct_nunca = mean(nunca), .groups = "drop")

coincidencia <- tibble(
  fuente        = juegos$fuente,
  n_etiquetas   = n_etiquetas,
  coinciden     = map2_int(listas$jaccard, listas$coseno, \(a, b) length(intersect(a, b))),
  mismo_primero = map2_lgl(listas$jaccard, listas$coseno, \(a, b) a[1] == b[1])
)

coincidencia_fuente <- coincidencia |>
  group_by(fuente) |>
  summarise(
    promedio          = mean(coinciden),
    pct_identicas     = mean(coinciden == n_recomendaciones),
    pct_mismo_primero = mean(mismo_primero)
  )

coincidencia_etiquetas <- coincidencia |>
  group_by(n_etiquetas) |>
  summarise(juegos = n(), promedio = mean(coinciden))

resultados <- list(
  empates                = tabla_empates,
  valores_distintos      = valores_distintos,
  perfiles               = perfiles,
  nunca_recomendados     = nunca_recomendados,
  coincidencia_fuente    = coincidencia_fuente,
  coincidencia_etiquetas = coincidencia_etiquetas
)

write_rds(resultados, here("data", "procesados", "resultados.rds"))

