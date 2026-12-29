# Demostración local de las 15 animaciones ----
.claves <- c("inicio", "general", "modulo", "consultar", "actualizar", "procesar", "calculando", "validar",
             "guardar", "cargar", "descargar", "generar", "enviar", "ia", "sincronizar")
.tarjetas <- lapply(.claves, function(clave) racafeShiny::racafePreloaderAnimado(clave, tiempo = TRUE))
names(.tarjetas) <- .claves
.tarjetas$general <- racafeShiny::racafePreloaderAnimado("general", "Preparando la consulta")
.ids <- stats::setNames(paste0("probar_", .claves), .claves)

ui <- shiny::fluidPage(
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = FALSE, triggers = .ids, animaciones = .tarjetas),
  shiny::h2("Preloaders de Racafé"),
  shiny::p("Elige una acción para ver la tarjeta durante cuatro segundos."),
  lapply(seq_along(.ids), function(i) {
    shiny::actionButton(.ids[[i]], sprintf("%02d · %s", i, .claves[[i]]), style = "margin: 4px;")
  })
)

server <- function(input, output, session) {
  lapply(.ids, function(id) {
    shiny::observeEvent(input[[id]], {
      # Simular una tarea síncrona para comprobar que el reloj sigue activo.
      Sys.sleep(4)
    })
  })
}

shiny::shinyApp(ui, server)
