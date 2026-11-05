library(tidyverse)
library(here)

source(here("cod", "03_modelo.R"))

medidas <- list(jaccard = sim_jaccard, coseno = sim_coseno)

listas <- map(medidas, \(sim) map(seq_len(n_juegos), lista_top, sim = sim))

hay_empate <- function(i, sim) {
  v <- sort(sim[i, ], decreasing = TRUE)
  v[n_recomendaciones] == v[n_recomendaciones + 1]
}

por_juego <- tibble(
  fuente            = juegos$fuente,
  empate_jaccard    = map_lgl(seq_len(n_juegos), hay_empate, sim = sim_jaccard),
  empate_coseno     = map_lgl(seq_len(n_juegos), hay_empate, sim = sim_coseno),
  distintos_jaccard = map_int(seq_len(n_juegos), \(i) n_distinct(sim_jaccard[i, ], na.rm = TRUE)),
  distintos_coseno  = map_int(seq_len(n_juegos), \(i) n_distinct(sim_coseno[i, ], na.rm = TRUE)),
  perfil_repetido   = map_lgl(seq_len(n_juegos), \(i) any(sim_jaccard[i, ] == 1, na.rm = TRUE))
)

tabla_empates <- por_juego |>
  group_by(fuente) |>
  summarise(
    juegos      = n(),
    n_jaccard   = sum(empate_jaccard),
    n_coseno    = sum(empate_coseno),
    pct_jaccard = mean(empate_jaccard),
    pct_coseno  = mean(empate_coseno)
  )

valores_distintos <- por_juego |>
  group_by(fuente) |>
  summarise(jaccard = mean(distintos_jaccard), coseno = mean(distintos_coseno))

perfiles <- por_juego |>
  group_by(fuente) |>
  summarise(pct_perfil_repetido = mean(perfil_repetido))

nunca_recomendados <- map(listas, \(lista) {
  tibble(
    fuente = juegos$fuente,
    nunca  = !(seq_len(n_juegos) %in% unlist(lista))
  )
}) |>
  list_rbind(names_to = "medida") |>
  group_by(medida, fuente) |>
  summarise(pct_nunca = mean(nunca), .groups = "drop")

coincidencia <- tibble(
  fuente        = juegos$fuente,
  n_etiquetas   = n_etiquetas,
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

coincidencia_etiquetas <- coincidencia |>
  group_by(n_etiquetas) |>
  summarise(juegos = n(), promedio = mean(coinciden))

veces_recomendado <- map(listas, \(lista) {
  tibble(
    fuente = juegos$fuente,
    veces  = map_int(seq_len(n_juegos), \(j) sum(map_lgl(lista, \(rec) j %in% rec)))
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

n_comunes <- matriz_bin %*% t(matriz_bin)

comunes_promedio <- map(listas, \(lista) {
  tibble(
    fuente  = juegos$fuente,
    comunes = map2_dbl(seq_len(n_juegos), lista, \(i, recomendados) mean(n_comunes[i, recomendados]))
  )
}) |>
  list_rbind(names_to = "medida") |>
  summarise(promedio = mean(comunes), .by = c(medida, fuente))

resultados <- list(
  empates          = tabla_empates,
  cobertura        = cobertura,
  concentracion    = concentracion,
  comunes_promedio = comunes_promedio
)

write_rds(resultados, here("data", "procesados", "resultados.rds"))

