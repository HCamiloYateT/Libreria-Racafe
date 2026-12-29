# Demostración interactiva de preloaders ----
.rsh_demo_preloaders_ui <- function() {
  etiquetas <- sprintf("%02d · %s", seq_along(.rsh_gifs), .rsh_acciones)
  opciones <- stats::setNames(names(.rsh_gifs), etiquetas)
  estilos <- system.file("demo-preloaders", "demo.css", package = "racafeShiny", mustWork = TRUE)
  tags <- shiny::tags

  shiny::fluidPage(
    shiny::includeCSS(estilos),
    racafeLoaderUI(startup = FALSE, busy = FALSE),
    tags$main(
      class = "rsh-demo",
      tags$header(tags$strong("Racafé"), tags$span("Analítica  /  Shiny")),
      tags$h1("Preloaders animados"),
      tags$div(
        class = "rsh-demo-grid",
        tags$section(
          shiny::selectInput("gif", "Estado", opciones, selectize = FALSE, width = "100%"),
          shiny::textInput("texto", "Texto de la acción", placeholder = .rsh_acciones[[1]], width = "100%"),
          shiny::checkboxInput("tiempo", "Mostrar tiempo transcurrido", value = FALSE),
          shiny::actionButton("probar", "Probar durante 4 segundos")
        ),
        shiny::uiOutput("vista", class = "rsh-demo-vista")
      ),
      tags$h2("Código en R"),
      shiny::verbatimTextOutput("codigo")
    ),
    title = "Preloaders de Racafé"
  )
}

.rsh_demo_preloaders_server <- function(input, output, session) {
  espera <- shiny::reactiveVal(NULL)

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

  output$vista <- shiny::renderUI(tarjeta()$html)
  output$codigo <- shiny::renderText({
    datos <- seleccion()
    texto <- if (is.null(datos$text)) "NULL" else encodeString(datos$text, quote = '"')
    sprintf('racafeShiny::racafePreloaderAnimado(gif = "%s", text = %s, tiempo = %s)', datos$gif, texto, datos$tiempo)
  })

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
}

#' Explorar los 15 preloaders animados de Racafé
#'
#' Permite elegir una animación, editar su mensaje, activar el contador y probar la tarjeta
#' durante cuatro segundos. La vista previa muestra el código R correspondiente a la selección.
#' @return Aplicación Shiny de clase `shiny.appobj`. Al ejecutar la función en la consola
#'   se abre la aplicación. También se puede pasar el resultado a `shiny::runApp()`.
#' @examples
#' if (interactive()) racafeDemoPreloaders()
#' @export
racafeDemoPreloaders <- function() {
  shiny::shinyApp(ui = .rsh_demo_preloaders_ui(), server = .rsh_demo_preloaders_server)
}
