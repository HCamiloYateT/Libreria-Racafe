# Demostración interactiva de preloaders ----
.rsh_demo_preloaders_ui <- function(id, ns = shiny::NS(id)) {
  etiquetas <- sprintf("%02d \u00b7 %s", seq_along(.rsh_gifs), .rsh_acciones)
  opciones <- stats::setNames(names(.rsh_gifs), etiquetas)
  shiny::tagList(
    shiny::tags$p("Elige una animaci\u00f3n y personaliza el mensaje antes de probarla a pantalla completa."),
    shiny::tags$div(
      class = "rsh-demo-grid",
      racafeForms::racafePanel(
        "Configuraci\u00f3n",
        shiny::selectInput(ns("gif"), "Estado", opciones, selectize = FALSE, width = "100%"),
        shiny::textInput(ns("texto"), "Texto de la acci\u00f3n", placeholder = .rsh_acciones[[1]], width = "100%"),
        shiny::checkboxInput(ns("tiempo"), "Mostrar tiempo transcurrido", value = FALSE),
        racafeForms::racafeButton("probar", "Probar durante 4 segundos", icon = "play", ns = ns, size = "md")
      ),
      racafeForms::racafePanel("Vista previa", shiny::uiOutput(ns("vista"), class = "rsh-demo-vista"))
    ),
    racafeForms::racafePanel(
      "C\u00f3mo integrarlo en Shiny",
      shiny::p("Guarda este ejemplo como app.R y ejec\u00fatalo con shiny::runApp(). ",
               "La espera de cuatro segundos simula una tarea. En tu aplicaci\u00f3n, llama a ",
               shiny::tags$code("loader$hide()"), " al terminar la tarea, incluso si falla."),
      racafeForms::racafeButtonDownload("descargar", "Descargar app.R", ns = ns),
      shiny::verbatimTextOutput(ns("codigo"))
    )
  )
}

.rsh_demo_preloaders_server <- function(input, output, session) {
  activo <- shiny::reactiveVal(FALSE)

  # La tarjeta y el ejemplo de código usan la misma selección.
  seleccion <- shiny::reactive({
    gif <- shiny::req(input$gif)
    shiny::req(length(gif) == 1L, gif %in% names(.rsh_gifs), length(input$texto) == 1L)
    texto <- trimws(sub("([.]{3}|\u2026)+$", "", trimws(input$texto)))
    list(gif = gif, text = if (nzchar(texto)) texto else NULL, tiempo = isTRUE(input$tiempo))
  })

  tarjeta <- shiny::reactive(do.call(racafePreloaderAnimado, seleccion()))

  shiny::observeEvent(input$gif, {
    indice <- match(input$gif, names(.rsh_gifs))
    shiny::req(length(indice) == 1L, !is.na(indice))
    shiny::updateTextInput(session, "texto", value = "", placeholder = .rsh_acciones[[indice]])
  }, ignoreInit = TRUE)

  output$vista <- shiny::renderUI(tarjeta()$html)
  codigo <- shiny::reactive({
    datos <- seleccion()
    texto <- if (is.null(datos$text)) "NULL" else encodeString(datos$text, quote = '"')
    sprintf(r"---(tarjeta <- racafeShiny::racafePreloaderAnimado(
  gif = "%s", text = %s, tiempo = %s
)

ui <- shiny::fluidPage(
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = FALSE),
  shiny::actionButton("probar", "Probar durante 4 segundos")
)

server <- function(input, output, session) {
  loader <- racafeShiny::racafeLoader(session, preloader = tarjeta)
  activo <- shiny::reactiveVal(FALSE)

  shiny::observeEvent(input$probar, {
    if (activo()) return(invisible(NULL))
    activo(TRUE)
    loader$show()
    later::later(function() {
      if (session$isClosed()) return(invisible(NULL))
      loader$hide()
      activo(FALSE)
    }, delay = 4)
  })
}

shiny::shinyApp(ui, server))---", datos$gif, texto, datos$tiempo)
  })

  output$codigo <- shiny::renderText(codigo())
  output$descargar <- shiny::downloadHandler("app.R", function(file) {
    writeLines(enc2utf8(codigo()), file, useBytes = TRUE)
  })

  # Mantener la selección de cada prueba y liberar la sesión durante la espera.
  shiny::observeEvent(input$probar, {
    if (activo()) return(invisible(NULL))
    loader <- racafeLoader(session, preloader = tarjeta())
    activo(TRUE)
    loader$show()
    later::later(function() {
      if (session$isClosed()) return(invisible(NULL))
      loader$hide()
      activo(FALSE)
    }, delay = 4)
  })
}

#' Explorar los 15 preloaders animados de Racafé
#'
#' Permite elegir una animación, editar su mensaje, activar el contador y probar la tarjeta
#' durante cuatro segundos. El ejemplo de Shiny se puede copiar o descargar como `app.R`.
#' @details Usa APP_SINGLE de PlantillaBs4Dash con bs4Dash y racafeForms. Los recursos de Compartido
#'   se leen por HTTPS o desde una copia local configurada con la opción racafeForms.shared_path
#'   o la variable RACAFE_SHARED_PATH. El ejemplo usa `later::later()` para cerrar la tarjeta.
#' @return Aplicación Shiny de clase `shiny.appobj`. Al ejecutar la función en la consola
#'   se abre la aplicación. También se puede pasar el resultado a `shiny::runApp()`.
#' @examples
#' if (interactive()) racafeDemoPreloaders()
#' @export
racafeDemoPreloaders <- function() {
  if (!requireNamespace("bs4Dash", quietly = TRUE) || !requireNamespace("racafeForms", quietly = TRUE)) {
    stop("La demo APP_SINGLE requiere bs4Dash y racafeForms.", call. = FALSE)
  }
  if (utils::packageVersion("bs4Dash") < "2.3.0" || utils::packageVersion("racafeForms") < "0.8.0") {
    stop("Actualice bs4Dash a 2.3.0 o superior y racafeForms a 0.8.0 o superior.", call. = FALSE)
  }
  shiny::shinyApp(ui = .rsh_single_ui(), server = .rsh_single_server)
}
