# Demostración interactiva de preloaders ----
.rsh_demo_preloaders_ui <- function(id, ns = shiny::NS(id)) {
  etiquetas <- sprintf("%02d · %s", seq_along(.rsh_gifs), .rsh_acciones)
  opciones <- stats::setNames(names(.rsh_gifs), etiquetas)
  shiny::tagList(
    shiny::tags$p("Elige una animación y personaliza el mensaje antes de probarla a pantalla completa."),
    shiny::tags$div(
      class = "rsh-demo-grid",
      racafeForms::racafePanel(
        "Configuración",
        shiny::selectInput(ns("gif"), "Estado", opciones, selectize = FALSE, width = "100%"),
        shiny::textInput(ns("texto"), "Texto de la acción", placeholder = .rsh_acciones[[1]], width = "100%"),
        shiny::checkboxInput(ns("tiempo"), "Mostrar tiempo transcurrido", value = FALSE),
        racafeForms::racafeButton("probar", "Probar durante 4 segundos", icon = "play", ns = ns, size = "md")
      ),
      racafeForms::racafePanel("Vista previa", shiny::uiOutput(ns("vista"), class = "rsh-demo-vista"))
    ),
    racafeForms::racafePanel("Código en R", shiny::verbatimTextOutput(ns("codigo")))
  )
}

.rsh_demo_preloaders_server <- function(input, output, session) {
  espera <- shiny::reactiveVal(NULL)
  revision <- shiny::reactiveVal(0L)

  # La tarjeta y el ejemplo de código usan la misma selección.
  seleccion <- shiny::reactive({
    gif <- shiny::req(input$gif)
    shiny::req(length(gif) == 1L, gif %in% names(.rsh_gifs), length(input$texto) == 1L)
    texto <- trimws(sub("([.]{3}|…)+$", "", trimws(input$texto)))
    list(gif = gif, text = if (nzchar(texto)) texto else NULL, tiempo = isTRUE(input$tiempo))
  })

  tarjeta <- shiny::reactive(do.call(racafePreloaderAnimado, seleccion()))

  shiny::observeEvent(input$gif, {
    indice <- match(input$gif, names(.rsh_gifs))
    shiny::req(length(indice) == 1L, !is.na(indice))
    shiny::updateTextInput(session, "texto", value = "", placeholder = .rsh_acciones[[indice]])
  }, ignoreInit = TRUE)

  output$vista <- shiny::renderUI({
    revision()
    tarjeta()$html
  })
  codigo <- shiny::reactive({
    datos <- seleccion()
    texto <- if (is.null(datos$text)) "NULL" else encodeString(datos$text, quote = '"')
    sprintf('racafeShiny::racafePreloaderAnimado(gif = "%s", text = %s, tiempo = %s)', datos$gif, texto, datos$tiempo)
  })

  output$codigo <- shiny::renderText(codigo())

  # Usar el mismo waiter que en una aplicación, sin bloquear otras sesiones.
  shiny::observeEvent(input$probar, {
    if (!is.null(espera())) return(invisible(NULL))
    loader <- racafeLoader(session, preloader = tarjeta())
    loader$show()
    espera(list(loader = loader, fin = Sys.time() + 4))
  })

  shiny::observe({
    activa <- shiny::req(espera())
    restante <- as.numeric(difftime(activa$fin, Sys.time(), units = "secs"))
    if (restante > 0) {
      shiny::invalidateLater(ceiling(1000 * restante), session)
    } else {
      activa$loader$hide()
      espera(NULL)
    }
  })

  list(codigo = codigo, actualizar = function() revision(revision() + 1L))
}

#' Explorar los 15 preloaders animados de Racafé
#'
#' Permite elegir una animación, editar su mensaje, activar el contador y probar la tarjeta
#' durante cuatro segundos. La vista previa muestra el código R correspondiente a la selección.
#' @details Usa APP_SINGLE de PlantillaBs4Dash con bs4Dash y racafeForms. Los recursos de Compartido
#'   se leen por HTTPS o desde una copia local configurada con la opción racafeForms.shared_path
#'   o la variable RACAFE_SHARED_PATH. La descarga del encabezado guarda el código de la selección.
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
