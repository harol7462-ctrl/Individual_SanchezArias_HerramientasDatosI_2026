library(shiny)
library(tidyverse)
library(here)

source(here("cod", "03_modelo.R"))

lista_juegos <- sort(juegos$titulo)
acento       <- "#66C0F4"

opciones_juegos <- juegos |>
  arrange(titulo) |>
  mutate(value = titulo, label = titulo, header_image = replace_na(header_image, "")) |>
  select(value, label, header_image)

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
        span(str_c("similitud ", round(r$similitud * 100), "%")),
        span(str_c("★ ", round(r$rating, 1)))
      ),
      div(class = "tarjeta-comunes", comunes)
    )
  )
}

ui <- fluidPage(
  title = "Sistema de recomendación de videojuegos",
  tags$head(includeCSS(here("cod", "estilo_app.css"))),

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
          sliderInput("n", "Recomendaciones", min = 3, max = 10, value = 6,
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
        h3("Recomendaciones en detalle", tags$small("tabla y similitudes")),
        tableOutput("tabla"),
        plotOutput("grafico", height = "auto")
      ),

      div(class = "pie",
        "Datos: catálogos de Nintendo y Steam (Kaggle). ",
        "Imágenes: RAWG (rawg.io) y Steam. ",
        "Cuando varios juegos empatan en similitud, el orden sigue el de la tabla de juegos."
      )
    )
  )
)

server <- function(input, output, session) {

  updateSelectizeInput(session, "juego", choices = opciones_juegos,
                       selected = lista_juegos[1], server = TRUE)

  recs <- reactive({
    req(input$juego)
    recomendar(
      input$juego,
      sim         = if (input$medida == "jaccard") sim_jaccard else sim_coseno,
      n           = input$n,
      solo_fuente = if (input$fuente_rec == "todas") NULL else input$fuente_rec
    )
  })

  output$hero <- renderUI({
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
        div(class = "meta", str_c("Calificación ", round(j$rating, 1), "/10"))
      )
    )
  })

  output$galeria <- renderUI({
    r <- recs()
    div(class = "rejilla", map(seq_len(nrow(r)), \(i) tarjeta(r[i, ])))
  })

  output$tabla <- renderTable({
    recs() |>
      select(
        Juego        = titulo,
        Fuente       = fuente,
        Similitud    = similitud,
        Calificación = rating,
        `En común`   = comunes
      ) |>
      mutate(
        Similitud    = round(Similitud, 3),
        Calificación = round(Calificación, 1)
      )
  })

  output$grafico <- renderPlot({
    d <- recs()
    shiny::validate(shiny::need(nrow(d) > 0, "No hay recomendaciones con estos filtros."))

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
        panel.grid.major    = element_blank(),
        panel.grid.minor    = element_blank(),
        axis.text.x         = element_blank(),
        axis.text.y         = element_text(face = "bold", size = 12.5, colour = "#FFFFFF"),
        plot.title.position = "plot",
        plot.title          = element_text(face = "bold", colour = "#FFFFFF")
      )
  }, height = function() 120 + 36 * input$n, bg = "transparent")
}

shinyApp(ui, server)
