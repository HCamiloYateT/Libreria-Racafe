# Demostración local de las 15 animaciones ----
.claves <- c("inicio", "general", "modulo", "consultar", "actualizar", "procesar", "calculando", "validar",
             "guardar", "cargar", "descargar", "generar", "enviar", "ia", "sincronizar")
.tarjetas <- lapply(.claves, racafeShiny::racafePreloaderAnimado)
names(.tarjetas) <- .claves
.tarjetas$inicio <- racafeShiny::racafePreloaderAnimado("inicio", "Cargando aplicación")
.tarjetas$sincronizar <- racafeShiny::racafePreloaderAnimado("sincronizar", "Sincronizando pedidos", tiempo = TRUE)
.ids <- stats::setNames(paste0("probar_", .claves), .claves)

ui <- shiny::fluidPage(
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = FALSE, triggers = .ids, animaciones = .tarjetas),
  shiny::h2("Preloaders de Racafé"),
  shiny::p("Prueba cada acción durante cuatro segundos. La opción 15 incluye el contador."),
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
