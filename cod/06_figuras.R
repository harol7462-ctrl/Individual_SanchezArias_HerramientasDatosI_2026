# Entrada: los resultados de la evaluación (data/procesados/resultados.rds)
# Salida: la Figura 1 del informe (info/figura_1.png)

library(tidyverse)

resultados <- read_rds("data/procesados/resultados.rds")

# Se agrupa el tamaño de los empates con Jaccard en rangos. Con cut() se asigna cada juego
# a un rango y con count() se cuentan los juegos de cada tienda en cada rango; .drop = FALSE
# conserva los rangos que no tienen juegos.
empates.por.rango <- resultados$por.juego |>
  mutate(rango = cut(tamano.jaccard, c(0, 1, 5, 10, 20, Inf),
                     labels = c("Sin empate", "2 a 5", "6 a 10", "11 a 20", "Más de 20"))) |>
  count(fuente, rango, .drop = FALSE)

# Se hace un gráfico de barras con una barra por tienda en cada rango. geom_text() pone la
# cantidad sobre cada barra y la leyenda va dentro del gráfico para ahorrar espacio.
figura.1 <- ggplot(empates.por.rango, aes(x = rango, y = n, fill = fuente)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = n), position = position_dodge(width = 0.75), vjust = -0.4,
            family = "serif", size = 12 / .pt) +
  scale_fill_manual(values = c(Nintendo = "#AE372D", Steam = "#2E6088"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(x = "Juegos que compiten por el quinto lugar", y = "Juegos") +
  theme_minimal(base_size = 12, base_family = "serif") +
  theme(panel.grid.major.x     = element_blank(),
        panel.grid.minor       = element_blank(),
        legend.position        = "inside",
        legend.position.inside = c(0.99, 1),
        legend.justification   = c(1, 1),
        legend.key.size        = unit(0.35, "cm"),
        axis.text              = element_text(colour = "black", size = 12),
        axis.title             = element_text(size = 12),
        legend.text            = element_text(size = 12))

# Se guarda la figura con el tamaño que ocupa en el informe.
ggsave("info/figura_1.png", figura.1, width = 6.3, height = 1.75, dpi = 300, bg = "white")
