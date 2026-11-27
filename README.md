# Recomendador de videojuegos: índice de Jaccard y similitud coseno

Proyecto individual del curso Herramientas de Ciencia de Datos I (UCR, II semestre 2026).

**Estudiante:** Harol Sánchez Arias (C5J614)

**Profesor:** Luis Alberto Juárez Potoy

## Descripción

Se comparan los resultados del índice de Jaccard y la similitud coseno en un sistema de 
recomendación de videojuegos de Nintendo y Steam. Las etiquetas de cada tienda se agrupan 
en 24 categorías comunes y el sistema recomienda los cinco juegos más parecidos al elegido. 
Incluye una aplicación en shiny para consultar las recomendaciones.

## Estructura

| Carpeta o archivo | Contenido |
|---|---|
| `cod/` | Scripts del proyecto y estilo de la aplicación |
| `config/` | Parámetros y equivalencias de las etiquetas |
| `data/raw/` | Bases originales y caché de portadas de Nintendo |
| `data/procesados/` | Tablas y matrices que generan los scripts |
| `info/` | Informe (`.qmd` y `.pdf`) y su figura |
| `Proyecto final.Rproj` | Proyecto de RStudio |

## Datos

Las bases de Nintendo y Steam no están en el repositorio. Se descargan y se guardan 
en `data/raw/` con estos nombres:

| Archivo | Fuente |
|---|---|
| `nintendo.csv` | [Nintendo Games Dataset](https://www.kaggle.com/datasets/mrmorj/nintendo-games-dataset) (Kaggle) |
| `steam.csv` | [Steam Store Games](https://www.kaggle.com/datasets/nikdavis/steam-store-games) (Kaggle) |
| `steam_media_data.csv` | [Steam Store Games](https://www.kaggle.com/datasets/nikdavis/steam-store-games) (Kaggle) |

El archivo `portadas_rawg.csv` sí se incluye. Guarda las portadas de los juegos de Nintendo, 
obtenidas de [RAWG](https://rawg.io/apidocs), para no tener que buscarlas de nuevo.

## Requisitos

Se necesita R con los paquetes tidyverse, shiny y jsonlite:

```r
install.packages(c("tidyverse", "shiny", "jsonlite"))
```

## Cómo ejecutarlo

Se abre `Proyecto final.Rproj` en RStudio y se corren los scripts en este orden:

| Script | Qué hace |
|---|---|
| `01a_limpieza_nintendo.R` | Limpia la base de Nintendo y escoge la muestra |
| `01b_limpieza_steam.R` | Limpia la base de Steam y escoge la muestra |
| `01c_portadas_nintendo.R` | Agrega las portadas a los juegos de Nintendo |
| `01d_unir_fuentes.R` | Une los juegos de ambas tiendas y agrupa las etiquetas en categorías |
| `02a_variables.R` | Crea la matriz binaria de juegos por categorías |
| `03_modelo.R` | Calcula las similitudes y define las funciones para recomendar |
| `04_evaluacion.R` | Calcula las métricas para comparar las medidas |
| `05_app.R` | Abre la aplicación |
| `06_figuras.R` | Crea la figura del informe (`info/figura_1.png`) |

Los scripts `04` y `05` cargan `03_modelo.R`, así que no hace falta correrlo aparte. 
La aplicación se abre con el botón **Run App** en `05_app.R`.

El informe se genera con el botón **Render** en `info/Individual_SanchezArias_HerramientasDatosI_2026.qmd`, 
después de correr `04_evaluacion.R` y `06_figuras.R`, pues lee sus resultados y la figura.

### Portadas de RAWG (opcional)

Si un juego de Nintendo de la muestra no está en `portadas_rawg.csv`, `01c_portadas_nintendo.R` 
lo busca en RAWG, siempre que exista el archivo `config/clave_rawg.R` con una clave de la API:

```r
rawg.key <- "su_clave"
```

Ese archivo no se sube al repositorio. Sin él, los juegos que falten quedan sin portada, 
lo cual no afecta las similitudes.

## Parámetros

Se cambian en `config/parametros.R`:

| Parámetro | Valor | Significado |
|---|---|---|
| `n.recomendaciones` | 5 | Juegos que se recomiendan |
| `n.por.fuente` | 100 | Juegos que se escogen de cada tienda |
| `semilla` | 2007 | Número fijo para obtener siempre la misma muestra |

## Resultados principales

- Las listas de Jaccard y coseno son idénticas en 197 de los 200 juegos, y el primer recomendado siempre coincide.
- El quinto recomendado empata con el sexto en el 90 % de los juegos; en promedio, 13 juegos compiten por el último lugar.
- El 71 % de los juegos de Nintendo y el 86 % de los de Steam aparecen en al menos una lista, con ambas medidas.
- El origen y la concentración de las recomendaciones difieren menos de medio punto porcentual entre medidas.
