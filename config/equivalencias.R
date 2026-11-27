# ------------------------------------------------------------------------------
# equivalencias.R
# Categorías comunes para las etiquetas de Nintendo y Steam. Se guardan aparte
# puesto que las usan la limpieza de cada tienda y la unión de las fuentes.
# ------------------------------------------------------------------------------

# Las etiquetas se ponen en categorías más generales para poder comparar juegos de Steam con juegos de Nintendo.
equivalencias <- c(
  action        = "action|beat_em_up|hack_and_slash",
  adventure     = "adventure|point_click|point_and_click|visual_novel|otome|detective|mystery|text_based|fmv|choices_matter",
  rpg           = "rpg|role_playing|dungeon_crawler",
  strategy      = "strateg|tactic|turn_based|real_time|^rts$|tower_defense|4x|base_building",
  simulation    = "simulat|management|farming|^sim$|_sim$|flight|city_build|trains|agriculture|virtual_life",
  sports        = "sport|soccer|football|basketball|golf|baseball|tennis|boxing|wrestling|hockey|volleyball|athletics|snowboarding|skateboarding|skating",
  racing        = "racing|driving|automobile|kart|motocross|motorcycle|motorbike|bikes|offroad|rally",
  puzzle        = "puzzle|hidden_object|match_3|matching",
  platformer    = "platform|metroidvania",
  shooter       = "shooter|fps|shoot_em_up|bullet_hell|battle_royale",
  fighting      = "fighting|fighter",
  rhythm_music  = "rhythm|music",
  horror        = "horror|zombie|lovecraft",
  survival      = "survival",
  open_world    = "open_world|sandbox|exploration",
  multiplayer   = "multiplayer|co_op|4_player_local|battle_royale",
  fantasy       = "fantasy",
  sci_fi        = "sci_fi|science_fiction|space|cyberpunk|mechs|post_apocalyptic|star_wars|warhammer_40k",
  arcade        = "arcade",
  roguelike     = "rogue",
  casual_family = "family|casual|^party$|party_minigame|board_|card|pinball|parlor|clicker|traditional",
  stealth       = "stealth",
  historical    = "historical|medieval|world_war|pirates|western|naval",
  educational   = "edutainment|education"
)

# Esta función determina a qué categorías pertenece el juego mediante sus etiquetas.
# Con map_chr() se recorren los juegos, con str_detect() se buscan palabras clave que
# coincidan con las categorías comunes y str_c() une sus nombres, separados por "|".
# Devuelve un texto vacío si sus etiquetas no coinciden con ninguna equivalencia.
unificar.etiquetas <- function(texto) {
  map_chr(texto, \(e) str_c(names(equivalencias)[str_detect(e, equivalencias)], collapse = "|"))
}
