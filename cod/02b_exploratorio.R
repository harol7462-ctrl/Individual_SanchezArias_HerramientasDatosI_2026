# Entrada: la tabla con los juegos de ambas tiendas (data/procesados/juegos.rds)
# Salida: los datos del análisis exploratorio (data/procesados/exploratorio.rds) y la
# figura 1 (info/figura_1.png)

library(tidyverse)

juegos <- read_rds("data/procesados/juegos.rds")
matriz_binaria <- read_rds("data/procesados/matriz_binaria.rds")

# Se cuenta la cantidad de etiquetas de cada juego (una más que la cantidad de "|") y,
# con add_count(), cuántos juegos de ambas tiendas tienen la misma combinación.
juegos_etiquetas <- juegos |>
  mutate(n_etiquetas = rowSums(matriz_binaria)) |>
  add_count(etiquetas, name = "misma_combinacion")

# Un juego con combinación repetida la comparte con al menos otros cinco, es decir,
# la tienen seis o más contándolo a él.
resumen_tienda <- juegos_etiquetas |>
  group_by(fuente) |>
  summarise(
    promedio_etiquetas = mean(n_etiquetas),
    combinaciones      = n_distinct(etiquetas),
    pct_repetida       = mean(misma_combinacion >= 6),
    pct_unica          = mean(misma_combinacion == 1)
  )

# Porcentaje de juegos de cada tienda según su cantidad de etiquetas.
distribucion <- juegos_etiquetas |>
  count(fuente, n_etiquetas, name = "juegos") |>
  group_by(fuente) |>
  mutate(pct = juegos / sum(juegos)) |>
  ungroup()

combinaciones <- juegos |>
  count(fuente, etiquetas, name = "juegos", sort = TRUE)

# Con separate_rows() se pone cada etiqueta en su propia fila para poder contarlas.
categorias <- juegos |>
  separate_rows(etiquetas, sep = "[|]") |>
  count(fuente, etiquetas, name = "juegos", sort = TRUE)

exploratorio <- list(
  resumen       = resumen_tienda,
  distribucion  = distribucion,
  combinaciones = combinaciones,
  categorias    = categorias
)

write_rds(exploratorio, "data/procesados/exploratorio.rds")

# Figura 1: distribución de la cantidad de etiquetas por juego, según la fuente.
# Con position_dodge2() las barras de ambas tiendas quedan una al lado de la otra.
figura_1 <- ggplot(distribucion, aes(x = factor(n_etiquetas), y = pct * 100, fill = fuente)) +
  geom_col(position = position_dodge2(preserve = "single"), width = 0.8) +
  geom_text(aes(label = format(pct * 100, nsmall = 1, decimal.mark = ",", trim = TRUE)),
            position = position_dodge2(width = 0.8, preserve = "single"),
            vjust = -0.3, family = "serif", size = 3.5) +
  scale_fill_manual(values = c(Nintendo = "#AE372D", Steam = "#2E6088")) +
  scale_y_continuous(labels = \(y) str_c(y, " %"), limits = c(0, 65), breaks = seq(0, 60, 20)) +
  labs(x = "Cantidad de etiquetas del juego", y = "Porcentaje de juegos", fill = NULL) +
  theme_minimal(base_size = 12, base_family = "serif") +
  theme(
    legend.position    = "top",
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank()
  )

ggsave("info/figura_1.png", figura_1, width = 6, height = 3.05, dpi = 300, bg = "white")
