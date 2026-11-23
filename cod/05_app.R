# Entrada: las matrices de similitud, los juegos y las funciones de cod/03_modelo.R
# Salida: la aplicación para consultar las recomendaciones

library(shiny)
library(tidyverse)

# Con el botón Run App, R queda dentro de cod/; se vuelve a la carpeta del proyecto
if (basename(getwd()) == "cod") setwd("..")

source("cod/03_modelo.R")

medidas <- list(jaccard = sim_jaccard, coseno = sim_coseno)

acento <- "#66C0F4"

opciones_juegos <- juegos |>
  arrange(titulo) |>
  mutate(value = titulo, label = titulo, header_image = replace_na(header_image, "")) |>
  select(value, label, header_image)

# Entrada: una fila de la tabla de juegos recomendados.
# Salida: la tarjeta del juego, con su portada, sus datos y las etiquetas en común.
tarjeta <- function(r) {
  portada <- if (is.na(r$header_image)) {
    div(class = "tarjeta-img sin-imagen")
  } else {
    div(class = "tarjeta-img",
        style = str_c("background-image: url('", r$header_image, "');"))
  }

  comunes <- if (r$comunes != "") {
    str_c("En común: ", r$comunes)
  } else {
    "Sin etiquetas en común"
  }

  div(class = "tarjeta",
    portada,
    div(class = "tarjeta-cuerpo",
      div(class = "tarjeta-titulo", r$nombre),
      div(class = "tarjeta-meta",
        span(class = "chip chip-fuente", str_to_upper(r$fuente)),
        if (!is.na(r$anio)) span(r$anio),
        span(str_c("similitud ", round(r$similitud * 100), "%")),
        if (!is.na(r$rating)) span(str_c("★ ", round(r$rating, 1)))
      ),
      div(class = "tarjeta-comunes", comunes)
    )
  )
}

ui <- fluidPage(
  title = "Sistema de recomendación de videojuegos",
  tags$head(includeCSS("cod/estilo_app.css")),

  div(class = "pagina",

    div(class = "cabecera",
      div(class = "contenedor",
        div(class = "marca", "Sistema de recomendación", tags$small("de videojuegos"))
      )
    ),

    div(class = "barra",
      div(class = "contenedor controles",
        div(class = "ctl ctl-juego",
          selectizeInput(
            "juego", "Elige un juego", choices = NULL, width = "100%",
            options = list(
              maxOptions = 30,
              # Código en JavaScript para que el buscador muestre la portada junto al nombre
              # de cada juego (si no tiene, deja un espacio vacío).
              render = I("{
                option: function(item, escape) {
                  var img = item.header_image
                    ? '<img src=\"' + escape(item.header_image) + '\">'
                    : '<span class=\"sin-img\"></span>';
                  return '<div class=\"opcion\">' + img + '<span>' + escape(item.label) + '</span></div>';
                }
              }")
            )
          )
        ),
        div(class = "ctl",
          sliderInput("n", "Recomendaciones", min = 1, max = 5, value = 5,
                      step = 1, ticks = FALSE, width = "100%")
        ),
        div(class = "ctl ctl-radio",
          radioButtons("medida", "Medida de similitud",
                       choices = c("Jaccard" = "jaccard", "Coseno" = "coseno"),
                       inline = TRUE)
        ),
        div(class = "ctl ctl-radio",
          radioButtons("fuente_rec", "Recomendar juegos de",
                       choices = c("Todas" = "todas", "Steam", "Nintendo"),
                       inline = TRUE)
        )
      )
    ),

    div(class = "contenedor principal",
      uiOutput("hero"),

      div(class = "titulo-bloque", "Si te gustó, prueba con"),
      uiOutput("galeria"),

      div(class = "seccion-clara",
        h3("Similitud de las recomendaciones"),
        plotOutput("grafico", height = "auto")
      ),

      div(class = "pie",
        "Datos: catálogos de Nintendo y Steam (Kaggle). ",
        "Imágenes: RAWG (rawg.io) y Steam. "
      )
    )
  )
)

server <- function(input, output, session) {

  updateSelectizeInput(session, "juego", choices = opciones_juegos,
                       selected = opciones_juegos$value[1], server = TRUE)

  recs <- reactive({
    req(input$juego)
    recomendar(
      input$juego,
      matriz_similitud = medidas[[input$medida]],
      n           = input$n,
      solo_fuente = if (input$fuente_rec == "todas") NULL else input$fuente_rec
    )
  })

  output$hero <- renderUI({
    req(input$juego)
    j   <- filter(juegos, titulo == input$juego)
    img <- j$header_image

    fondo <- if (is.na(img)) {
      "background-image: linear-gradient(135deg, #316282, #171A21);"
    } else {
      str_c(
        "background-image: linear-gradient(to top, rgba(0,0,0,.92) 4%, ",
        "rgba(0,0,0,.05) 68%), url('", img, "');"
      )
    }

    chips <- str_split(j$etiquetas, "\\|")[[1]] |>
      map(\(e) span(class = "chip", str_to_upper(str_replace_all(e, "_", " "))))

    div(class = "hero", style = fondo,
      div(class = "hero-texto",
        div(span(class = "chip chip-fuente", str_to_upper(j$fuente)), chips),
        h2(j$nombre),
        div(class = "meta",
          if (!is.na(j$anio)) str_c(j$anio, if (!is.na(j$rating)) "  ·  "),
          if (!is.na(j$rating)) str_c("Calificación ", round(j$rating, 1), "/10")
        )
      )
    )
  })

  output$galeria <- renderUI({
    r <- recs()
    div(class = "rejilla", map(seq_len(nrow(r)), \(i) tarjeta(r[i, ])))
  })

  output$grafico <- renderPlot({
    d <- recs()
    validate(need(nrow(d) > 0, "No hay recomendaciones con estos filtros."))

    elegido <- filter(juegos, titulo == input$juego)
    medida  <- if (input$medida == "jaccard") "Jaccard" else "coseno"

    d <- d |>
      mutate(
        destacado = similitud == max(similitud),
        y         = fct_rev(fct_inorder(str_trunc(titulo, 40))),
        etiqueta  = str_c(round(similitud * 100), "%")
      )

    ggplot(d, aes(x = similitud, y = y, fill = destacado)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = etiqueta), hjust = -0.25, size = 4.5, colour = "#FFFFFF") +
      scale_fill_manual(values = c(`TRUE` = acento, `FALSE` = "#3D5870"), guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(
        title    = str_c("Recomendaciones para ", elegido$nombre),
        subtitle = str_c("Similitud por etiquetas (", medida, "). En color, los más parecidos."),
        x = NULL, y = NULL
      ) +
      theme_minimal(base_size = 13) +
      theme(
        text                = element_text(colour = "#C6D4DF"),
        plot.background     = element_rect(fill = NA, colour = NA),
        panel.background    = element_rect(fill = NA, colour = NA),
        panel.grid          = element_blank(),
        axis.text.x         = element_blank(),
        axis.text.y         = element_text(face = "bold", size = 12.5, colour = "#FFFFFF"),
        plot.title.position = "plot",
        plot.title          = element_text(face = "bold", colour = "#FFFFFF")
      )
    # La altura del gráfico crece según la cantidad de recomendaciones.
  }, height = function() 120 + 36 * input$n, bg = "transparent")
}

shinyApp(ui, server)
