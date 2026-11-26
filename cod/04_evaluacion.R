# Entrada: las matrices de similitud y los juegos (cod/03_modelo.R)
# Salida: las métricas para comparar las medidas (data/procesados/resultados.rds)

library(tidyverse)

source("cod/03_modelo.R")

# Se ponen ambas medidas (matrices) en una lista para poder recorrerlas.
medidas <- list(jaccard = sim.jaccard, coseno = sim.coseno)

# Se obtienen las recomendaciones de todos los juegos de la muestra con cada medida.
# El primer map() recorre las dos medidas y, para cada una, el segundo recorre los
# juegos y busca sus recomendados. Queda una lista por medida, con las posiciones
# de los recomendados de cada juego.
listas_recomendacion <- map(medidas, \(sim) map(seq_len(n.juegos), posiciones.recomendadas, matriz.similitud = sim))

# Aquí se obtiene el número de juegos empatados, es decir, los que compiten por el quinto lugar.
# Primero se extrae la fila del juego en la matriz de similitud, luego se ordena descendentemente
# con sort() y se revisa si el quinto y el sexto tienen la misma similitud. Si es así, hay empate y
# con sum() se cuentan todos los juegos que tienen esa similitud. Si no, devuelve 1, pues
# nadie compite con el quinto (solo él mismo).
tamano_empate <- function(indice.juego, matriz.similitud) {
  similitudes_ordenadas <- sort(matriz.similitud[indice.juego, ], decreasing = TRUE)
  if (similitudes_ordenadas[n.recomendaciones] == similitudes_ordenadas[n.recomendaciones + 1]) {
    sum(similitudes_ordenadas == similitudes_ordenadas[n.recomendaciones])
  } else {
    1L
  }
}

# Se busca el primer lugar en que Jaccard y coseno ordenan diferente, si existe. Se ordenan
# todos los juegos con cada medida, con which() se encuentran los lugares en que no coinciden y
# con [1] se toma el primero. Devuelve NA si el orden es igual.
primera_diferencia <- function(indice.juego) {
  orden_jaccard <- posiciones.recomendadas(indice.juego, sim.jaccard, n = n.juegos)
  orden_coseno  <- posiciones.recomendadas(indice.juego, sim.coseno, n = n.juegos)
  which(orden_jaccard != orden_coseno)[1]
}

# Se hace una tabla con las métricas de cada juego. Con map_int() se recorren los juegos
# para obtener el tamaño de sus empates. Con map2_int() y map2_lgl() se recorren a la vez
# las listas de Jaccard y coseno para poder compararlas.
metricas_por_juego <- tibble(
  fuente         = juegos$fuente,
  tamano_jaccard = map_int(seq_len(n.juegos), tamano_empate, matriz.similitud = sim.jaccard),
  tamano_coseno  = map_int(seq_len(n.juegos), tamano_empate, matriz.similitud = sim.coseno),
  # Con %in% se revisa cuáles recomendados de Jaccard están en los de coseno y sum() los cuenta.
  juegos_en_comun = map2_int(listas_recomendacion$jaccard, listas_recomendacion$coseno,
                             \(lista_jaccard, lista_coseno) sum(lista_jaccard %in% lista_coseno)),
  # Se revisa si el primer recomendado es el mismo con ambas medidas.
  mismo_primero  = map2_lgl(listas_recomendacion$jaccard, listas_recomendacion$coseno,
                            \(lista_jaccard, lista_coseno) lista_jaccard[1] == lista_coseno[1]),
  primera_dif    = map_int(seq_len(n.juegos), primera_diferencia)
)

# Se resumen los empates de cada tienda. Como TRUE vale 1 y FALSE vale 0, mean() da la
# proporción de juegos que cumplen la condición.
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

# Se resume cuánto coinciden las recomendaciones de ambas medidas en cada tienda: el promedio
# de juegos en común, las listas idénticas y el mismo primer lugar.
tabla_coincidencia <- metricas_por_juego |>
  group_by(fuente) |>
  summarise(
    promedio          = mean(juegos_en_comun),
    pct_identicas     = mean(juegos_en_comun == n.recomendaciones),
    pct_mismo_primero = mean(mismo_primero)
  )

# Se cuentan los juegos que las medidas ordenan distinto (los que no tienen NA) y con min()
# se obtiene el primer lugar donde ocurre.
tabla_orden <- metricas_por_juego |>
  group_by(fuente) |>
  summarise(
    juegos_distintos = sum(!is.na(primera_dif)),
    primer_lugar     = min(primera_dif, na.rm = TRUE)
  )

# Se determina de qué tienda provienen las recomendaciones. Con rep() se repite la tienda
# del juego elegido para que quede junto a la de cada recomendado y con unlist() se pasan
# los recomendados a un solo vector. Con list_rbind() se unen las tablas de ambas medidas
# y por último se calcula la proporción de cada tienda.
origen <- map(listas_recomendacion, \(lista) {
  tibble(
    fuente_elegido     = rep(juegos$fuente, each = n.recomendaciones),
    fuente_recomendado = juegos$fuente[unlist(lista)]
  )
}) |>
  list_rbind(names_to = "medida") |>
  count(medida, fuente_elegido, fuente_recomendado) |>
  group_by(medida, fuente_elegido) |>
  mutate(pct = n / sum(n)) |>
  ungroup()

# Se cuenta cuántas veces se recomienda cada juego, lo cual se usa para la cobertura y la
# concentración. tabulate() cuenta las veces que aparece cada juego en las listas y pone 0
# a los que nunca se recomiendan.
veces_recomendado <- map(listas_recomendacion, \(lista) {
  tibble(
    fuente = juegos$fuente,
    veces  = tabulate(unlist(lista), nbins = n.juegos)
  )
}) |>
  list_rbind(names_to = "medida")

# Se calcula la proporción de juegos que se recomiendan al menos una vez.
cobertura <- veces_recomendado |>
  group_by(medida, fuente) |>
  summarise(cobertura = mean(veces > 0), .groups = "drop")

# Se calcula qué parte de las recomendaciones se lleva el 10 % de los juegos más recomendados.
# Primero se ordenan de mayor a menor con arrange(), head() toma el 10 % y se divide
# entre el total de recomendaciones.
concentracion <- veces_recomendado |>
  arrange(medida, fuente, desc(veces)) |>
  group_by(medida, fuente) |>
  summarise(
    concentracion = sum(head(veces, round(0.1 * n()))) / sum(veces),
    .groups = "drop"
  )

# Se juntan todas las tablas en una lista para guardarlas en un solo archivo.
resultados <- list(
  empates       = tabla_empates,
  cobertura     = cobertura,
  concentracion = concentracion,
  coincidencia  = tabla_coincidencia,
  orden         = tabla_orden,
  origen        = origen
)

# Se guardan los resultados.
write_rds(resultados, "data/procesados/resultados.rds")
