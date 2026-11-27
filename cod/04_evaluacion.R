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
listas.recomendacion <- map(medidas, \(sim) map(seq_len(n.juegos), posiciones.recomendadas, matriz.similitud = sim))

# Aquí se obtiene el número de juegos empatados, es decir, los que compiten por el quinto lugar.
# Primero se extrae la fila del juego en la matriz de similitud, luego se ordena descendentemente
# con sort() y se revisa si el quinto y el sexto tienen la misma similitud. Si es así, hay empate y
# con sum() se cuentan todos los juegos que tienen esa similitud. Si no, devuelve 1, pues
# nadie compite con el quinto (solo él mismo).
tamano.empate <- function(indice.juego, matriz.similitud) {
  similitudes.ordenadas <- sort(matriz.similitud[indice.juego, ], decreasing = TRUE)
  if (similitudes.ordenadas[n.recomendaciones] == similitudes.ordenadas[n.recomendaciones + 1]) {
    sum(similitudes.ordenadas == similitudes.ordenadas[n.recomendaciones])
  } else {
    1L
  }
}

# Se busca el primer lugar en que Jaccard y coseno ordenan diferente, si existe. Se ordenan
# todos los juegos con cada medida, con which() se encuentran los lugares en que no coinciden y
# con [1] se toma el primero. Devuelve NA si el orden es igual.
primera.diferencia <- function(indice.juego) {
  orden.jaccard <- posiciones.recomendadas(indice.juego, sim.jaccard, n = n.juegos)
  orden.coseno  <- posiciones.recomendadas(indice.juego, sim.coseno, n = n.juegos)
  which(orden.jaccard != orden.coseno)[1]
}

# Se hace una tabla con las métricas de cada juego. Con map_int() se recorren los juegos
# para obtener el tamaño de sus empates. Con map2_int() y map2_lgl() se recorren a la vez
# las listas de Jaccard y coseno para poder compararlas.
metricas.por.juego <- tibble(
  fuente         = juegos$fuente,
  tamano.jaccard = map_int(seq_len(n.juegos), tamano.empate, matriz.similitud = sim.jaccard),
  tamano.coseno  = map_int(seq_len(n.juegos), tamano.empate, matriz.similitud = sim.coseno),
  # Con %in% se revisa cuáles recomendados de Jaccard están en los de coseno, sin importar
  # la posición y sum() los cuenta.
  juegos.en.comun = map2_int(listas.recomendacion$jaccard, listas.recomendacion$coseno,
                             \(lista.jaccard, lista.coseno) sum(lista.jaccard %in% lista.coseno)),
  # Se revisa si el primer recomendado es el mismo con ambas medidas.
  mismo.primero  = map2_lgl(listas.recomendacion$jaccard, listas.recomendacion$coseno,
                            \(lista.jaccard, lista.coseno) lista.jaccard[1] == lista.coseno[1]),
  primera.dif    = map_int(seq_len(n.juegos), primera.diferencia)
)

# Se resumen los empates de cada tienda. Como TRUE vale 1 y FALSE vale 0, mean() da la
# proporción de juegos que cumplen la condición.
tabla.empates <- metricas.por.juego |>
  group_by(fuente) |>
  summarise(
    juegos            = n(),
    pct.empate        = mean(tamano.jaccard > 1),
    promedio.jaccard  = mean(tamano.jaccard),
    promedio.coseno   = mean(tamano.coseno),
    pct.coseno.menor  = mean(tamano.coseno < tamano.jaccard),
    pct.jaccard.menor = mean(tamano.jaccard < tamano.coseno)
  )

# Se resume cuánto coinciden las recomendaciones de ambas medidas en cada tienda: el promedio
# de juegos en común, las listas idénticas y el mismo primer lugar.
tabla.coincidencia <- metricas.por.juego |>
  group_by(fuente) |>
  summarise(
    promedio          = mean(juegos.en.comun),
    pct.identicas     = mean(juegos.en.comun == n.recomendaciones),
    pct.mismo.primero = mean(mismo.primero)
  )

# Se cuentan los juegos que las medidas ordenan distinto (los que no tienen NA) y con min()
# se obtiene el primer lugar donde ocurre.
tabla.orden <- metricas.por.juego |>
  group_by(fuente) |>
  summarise(
    juegos.distintos = sum(!is.na(primera.dif)),
    primer.lugar     = min(primera.dif, na.rm = TRUE)
  )

# Se determina de qué tienda provienen las recomendaciones. Map recorre las dos medidas
# , con rep() se repite la tienda del juego elegido para que quede junto a la de cada 
# recomendado y con unlist() se pasan los recomendados a un solo vector. Con list_rbind() 
# se unen las tablas de ambas medidas y por último se calcula la proporción de cada tienda.
origen <- map(listas.recomendacion, \(lista) {
  tibble(
    fuente.elegido     = rep(juegos$fuente, each = n.recomendaciones),
    fuente.recomendado = juegos$fuente[unlist(lista)]
  )
}) |>
  list_rbind(names_to = "medida") |>
  count(medida, fuente.elegido, fuente.recomendado) |>
  group_by(medida, fuente.elegido) |>
  mutate(pct = n / sum(n)) |>
  ungroup()

# Se cuenta cuántas veces se recomienda cada juego, lo cual se usa para la cobertura y la
# concentración. tabulate() cuenta las veces que aparece cada juego en las listas y pone 0
# a los que nunca se recomiendan.El unlist pone las 5 recomendaciones de cada juego en un
# vector, lo que lo deja con 1000 posiciones. List_rbind pone una tabla (lista de recomendacion)
# y pone el nombre de la medida.
veces.recomendado <- map(listas.recomendacion, \(lista) {
  tibble(
    fuente = juegos$fuente,
    veces  = tabulate(unlist(lista), nbins = n.juegos)
  )
}) |>
  list_rbind(names_to = "medida")

# Se calcula la proporción de juegos que se recomiendan al menos una vez. Esto se consigue 
# aplicando mean a los juegos que salen al menos una vez. 
cobertura <- veces.recomendado |>
  group_by(medida, fuente) |>
  summarise(cobertura = mean(veces > 0), .groups = "drop")

# Se calcula qué parte de las recomendaciones se lleva el 10 % de los juegos más recomendados.
# Primero se ordenan de mayor a menor, respecto a la cantidad de veces que salen, con arrange()
# yhead() toma el 10 % y se divide
# entre el total de recomendaciones.
concentracion <- veces.recomendado |>
  arrange(medida, fuente, desc(veces)) |>
  group_by(medida, fuente) |>
  summarise(
    concentracion = sum(head(veces, round(0.1 * n()))) / sum(veces),
    .groups = "drop"
  )

# Se juntan todas las tablas en una lista para guardarlas en un solo archivo.
resultados <- list(
  empates       = tabla.empates,
  cobertura     = cobertura,
  concentracion = concentracion,
  coincidencia  = tabla.coincidencia,
  orden         = tabla.orden,
  origen        = origen,
  por.juego     = metricas.por.juego
)

# Se guardan los resultados.
write_rds(resultados, "data/procesados/resultados.rds")
