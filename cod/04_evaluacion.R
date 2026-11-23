# Entrada: las matrices de similitud y los juegos (cod/03_modelo.R)
# Salida: las métricas para comparar las medidas (data/procesados/resultados.rds)

library(tidyverse)

source("cod/03_modelo.R")

medidas <- list(jaccard = sim_jaccard, coseno = sim_coseno)

# Con map() se recorren las dos medidas y, para cada una, se obtienen los
# recomendados de todos los juegos.
listas_recomendacion <- map(medidas, \(sim) map(seq_len(n_juegos), posiciones_recomendadas, matriz_similitud = sim))

# Entrada: la posición de un juego y la matriz de similitud.
# Salida: la cantidad de juegos empatados en el quinto lugar (1 si no hay empate).
# La función ordena las similitudes de mayor a menor y revisa si el quinto y el
# sexto valen lo mismo; si es así, cuenta todos los que tienen ese valor.
tamano_empate <- function(indice_juego, matriz_similitud) {
  similitudes_ordenadas <- sort(matriz_similitud[indice_juego, ], decreasing = TRUE)
  if (similitudes_ordenadas[n_recomendaciones] == similitudes_ordenadas[n_recomendaciones + 1]) {
    sum(similitudes_ordenadas == similitudes_ordenadas[n_recomendaciones])
  } else {
    1L
  }
}

# Entrada: la posición de un juego.
# Salida: el primer lugar en que Jaccard y coseno ordenan distinto a los demás juegos
# (NA si los ordenan igual).
# La función ordena todos los juegos con cada medida y, mediante which(), busca los
# lugares en que no coinciden. Finalmente, se queda con el primero.
primera_diferencia <- function(indice_juego) {
  orden_jaccard <- posiciones_recomendadas(indice_juego, sim_jaccard, n = n_juegos)
  orden_coseno  <- posiciones_recomendadas(indice_juego, sim_coseno, n = n_juegos)
  which(orden_jaccard != orden_coseno)[1]
}

metricas_por_juego <- tibble(
  fuente         = juegos$fuente,
  tamano_jaccard = map_int(seq_len(n_juegos), tamano_empate, matriz_similitud = sim_jaccard),
  tamano_coseno  = map_int(seq_len(n_juegos), tamano_empate, matriz_similitud = sim_coseno),
  # Con map2_int() se recorren a la vez las listas de Jaccard y coseno de cada juego,
  # y se cuenta con %in% cuántos recomendados están en ambas.
  juegos_en_comun = map2_int(listas_recomendacion$jaccard, listas_recomendacion$coseno,
                             \(lista_jaccard, lista_coseno) sum(lista_jaccard %in% lista_coseno)),
  mismo_primero  = map2_lgl(listas_recomendacion$jaccard, listas_recomendacion$coseno,
                            \(lista_jaccard, lista_coseno) lista_jaccard[1] == lista_coseno[1]),
  primera_dif    = map_int(seq_len(n_juegos), primera_diferencia)
)

tabla_empates <- metricas_por_juego |>
  group_by(fuente) |>
  summarise(
    juegos            = n(),
    pct_empate        = mean(tamano_jaccard > 1),
    promedio_jaccard  = mean(tamano_jaccard),
    promedio_coseno   = mean(tamano_coseno),
    pct_coseno_menor  = mean(tamano_coseno < tamano_jaccard),
    pct_jaccard_menor = mean(tamano_jaccard < tamano_coseno)
  )

tabla_coincidencia <- metricas_por_juego |>
  group_by(fuente) |>
  summarise(
    promedio          = mean(juegos_en_comun),
    pct_identicas     = mean(juegos_en_comun == n_recomendaciones),
    pct_mismo_primero = mean(mismo_primero)
  )

tabla_orden <- metricas_por_juego |>
  group_by(fuente) |>
  summarise(
    juegos_distintos = sum(!is.na(primera_dif)),
    primer_lugar     = min(primera_dif, na.rm = TRUE)
  )

origen <- map(listas_recomendacion, \(lista) {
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

veces_recomendado <- map(listas_recomendacion, \(lista) {
  tibble(
    fuente = juegos$fuente,
    # Cuenta cuántas veces fue recomendado cada juego mediante tabulate().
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
    # Se suma lo que recibe el 10 % de los juegos más recomendados (head() toma los
    # primeros, que ya están ordenados) y se divide entre el total de recomendaciones.
    concentracion = sum(head(veces, round(0.1 * n()))) / sum(veces),
    .groups = "drop"
  )

resultados <- list(
  empates       = tabla_empates,
  cobertura     = cobertura,
  concentracion = concentracion,
  coincidencia  = tabla_coincidencia,
  orden         = tabla_orden,
  origen        = origen
)

write_rds(resultados, "data/procesados/resultados.rds")
