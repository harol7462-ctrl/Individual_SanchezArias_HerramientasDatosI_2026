library(tidyverse)

source("config/parametros.R")

nintendo <- read_rds("data/procesados/juegos_nintendo.rds")
steam    <- read_rds("data/procesados/juegos_steam.rds")

equivalencias <- c(
  action       = "action|beat_em_up|hack_and_slash",
  adventure    = "adventure",
  rpg          = "rpg|role_playing",
  strategy     = "strateg|tactic|turn_based|real_time|tower_defense",
  simulation   = "simulat|management|farming",
  sports       = "sport|soccer|football|basketball|golf|baseball|tennis",
  racing       = "racing|driving|automobile|kart",
  puzzle       = "puzzle",
  platformer   = "platform",
  shooter      = "shooter|fps",
  fighting     = "fighting",
  rhythm_music = "rhythm|music",
  horror       = "horror",
  survival     = "survival",
  open_world   = "open_world",
  multiplayer  = "multiplayer|co_op",
  fantasy      = "fantasy",
  sci_fi       = "sci_fi|science_fiction|space",
  family       = "family|casual|party"
)

unificar_etiquetas <- function(texto) {
  map_chr(texto, \(e) str_c(names(equivalencias)[str_detect(e, equivalencias)], collapse = "|"))
}

set.seed(semilla) 
juegos <- list_rbind(list(nintendo, steam)) |>
  mutate(etiquetas = unificar_etiquetas(etiquetas)) |>
  filter(etiquetas != "") |>
  mutate(titulo = str_c(nombre, " (", fuente, ")")) |>
  distinct(titulo, .keep_all = TRUE) |>
# Se ordena al azar para que el desempate no favorezca a ninguna tienda 
  mutate(orden = sample(n())) |> 
  arrange(orden) |> 
  select(titulo, nombre, fuente, etiquetas, rating, anio, header_image)

write_rds(juegos, "data/procesados/juegos.rds")

count(juegos, fuente)