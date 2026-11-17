# ------------------------------------------------------------------------------
# equivalencias.R
# Categorías comunes para las etiquetas de Nintendo y Steam. Se guardan aparte
# puesto que las usan la limpieza de cada tienda y la unión de las fuentes.
# ------------------------------------------------------------------------------

equivalencias <- c(
  action       = "action|beat_em_up|hack_and_slash",
  adventure    = "adventure|point_click|point_and_click|visual_novel",
  rpg          = "rpg|role_playing",
  strategy     = "strateg|tactic|turn_based|real_time|^rts$|tower_defense",
  simulation   = "simulat|management|farming|^sim$|_sim$|flight|city_build",
  sports       = "sport|soccer|football|basketball|golf|baseball|tennis|boxing|wrestling|hockey|volleyball|athletics|snowboarding|skateboarding|skating",
  racing       = "racing|driving|automobile|kart|motocross|motorcycle|motorbike|bikes|offroad|rally",
  puzzle       = "puzzle|hidden_object",
  platformer   = "platform",
  shooter      = "shooter|fps|shoot_em_up|bullet_hell",
  fighting     = "fighting|fighter",
  rhythm_music = "rhythm|music",
  horror       = "horror",
  survival     = "survival",
  open_world   = "open_world",
  multiplayer  = "multiplayer|co_op",
  fantasy      = "fantasy",
  sci_fi       = "sci_fi|science_fiction|space",
  arcade       = "arcade",
  roguelike    = "rogue",
  casual_family = "family|casual|^party$|party_minigame|board_|card|pinball|parlor|clicker"
)
# La función recorre las etiquetas de cada videojuego mediante map_chr().
# Con str_detect(), se detecta si las etiquetas coinciden con alguna equivalencia
# y, si es el caso, hace el reemplazo. Finalmente, une las etiquetas generalizadas
# en un solo texto, separándolas con "|".
unificar_etiquetas <- function(texto) {
  map_chr(texto, \(e) str_c(names(equivalencias)[str_detect(e, equivalencias)], collapse = "|"))
}
