library(tidyverse)

source("config/parametros.R")

nintendo <- read_rds("data/procesados/juegos_nintendo.rds")
steam    <- read_rds("data/procesados/juegos_steam.rds")

equivalencias <- c(
  action       = "action|beat_em_up|hack_and_slash",
  adventure    = "adventure|point_click|point_and_click|visual_novel",
  rpg          = "rpg|role_playing",
  strategy     = "strateg|tactic|turn_based|real_time|^rts$|tower_defense",
  simulation   = "simulat|management|farming",
  sports       = "sport|soccer|football|basketball|golf|baseball|tennis|boxing",
  racing       = "racing|driving|automobile|kart",
  puzzle       = "puzzle|hidden_object",
  platformer   = "platform",
  shooter      = "shooter|fps|shoot_em_up|bullet_hell",
  fighting     = "fighting",
  rhythm_music = "rhythm|music",
  horror       = "horror",
  survival     = "survival",
  open_world   = "open_world",
  multiplayer  = "multiplayer|co_op",
  fantasy      = "fantasy",
  sci_fi       = "sci_fi|science_fiction|space",
  casual_family = "family|casual|party|board|card|pinball|parlor|clicker"
)
# La función recorre las etiquetas de cada videojuego mediante map_chr().
# Con str_detect(), se detecta si las etiquetas coinciden con alguna equivalencia
# y, si es el caso, hace el reemplazo. Finalmente, une las etiquetas generalizadas
# en un solo texto, separándolas con "|".
unificar_etiquetas <- function(texto) {
  map_chr(texto, \(e) str_c(names(equivalencias)[str_detect(e, equivalencias)], collapse = "|"))
}

set.seed(semilla) 
juegos <- list_rbind(list(nintendo, steam)) |>
  mutate(etiquetas = unificar_etiquetas(etiquetas)) |>
  filter(etiquetas != "") |>
  mutate(titulo = str_c(nombre, " (", fuente, ")")) |>
# Se ordena al azar para que el desempate no favorezca a ninguna tienda 
  arrange(sample(n())) |> 
  select(titulo, nombre, fuente, etiquetas, rating, anio, header_image)

write_rds(juegos, "data/procesados/juegos.rds")