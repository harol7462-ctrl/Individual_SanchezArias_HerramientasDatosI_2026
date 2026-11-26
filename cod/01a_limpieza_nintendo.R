# Entrada: la base de juegos de Nintendo (data/raw/nintendo.csv)
# Salida: la tabla limpia con los juegos de la muestra (data/procesados/juegos_nintendo.rds)

library(tidyverse)

source("config/parametros.R")
source("config/equivalencias.R")

nintendo.raw <- read_csv("data/raw/nintendo.csv", show_col_types = FALSE)
#Se establece una semilla para después seleccionar la muestra.
set.seed(semilla)
nintendo <- nintendo.raw |>
  mutate(
    nombre    = str_squish(title),
    anio      = as.integer(str_extract(date, "\\d{4}")),
    # Se ponen las etiquetas en el mismo formato que las de Steam. Con str_replace_all()
    # se quitan los corchetes y las comillas, con str_to_lower() se pasan a minúsculas,
    # y finalmente se separan con "|" y se cambian los espacios y símbolos por "_".
    etiquetas = genres |>
      str_replace_all("[\\[\\]'\"]", "") |>
      str_to_lower() |>
      str_replace_all(",\\s*", "|") |>
      str_replace_all("[^a-z0-9|]+", "_"),
    #Para Nintendo, las calificaciones no vienen en una sola, por lo que se promedian la de crítica (esta se 
    #pasa a escala de 0 a 10) y la de usuario. En caso de que falte una, se usa solo la otra. El proyecto no compara 
    #respecto a la calificación, por lo que no afecta al resultado que las calificaciones de Nintendo se calculen diferentes.
    rating    = case_when(
      is.na(meta_score) ~ user_score,
      is.na(user_score) ~ meta_score / 10,
      .default = (meta_score / 10 + user_score) / 2
    ),
    fuente    = "Nintendo"
  ) |>
  filter(!is.na(nombre), etiquetas != "") |>
  # Con distinct() se deja solo un juego en caso de que esté en varias plataformas.

  distinct(nombre, .keep_all = TRUE) |>
  filter(unificar.etiquetas(etiquetas) != "") |>
  # Con slice_sample() se escogen al azar los juegos de la muestra (siempre son 
  #los mismos por la semilla).
  slice_sample(n = n.por.fuente) |>
  select(nombre, etiquetas, rating, anio, fuente)
#Se guardan los resultados. 
write_rds(nintendo, "data/procesados/juegos_nintendo.rds")
