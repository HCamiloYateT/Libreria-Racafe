# Loaders corporativos ----
.rsh_loader_scalar <- function(value, name) {
  if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) {
    stop(name, " debe ser un texto no vacío.", call. = FALSE)
  }
  as.vector(value, mode = "character")
}

.rsh_loader_messages <- c(
  inicio = "Cargando aplicación…", actualizar = "Actualizando información…",
  consultar = "Consultando información…",
  calculando = "Procesando cálculos…", guardar = "Guardando información…", enviar = "Enviando información…",
  generar = "Generando documento…", descargar = "Preparando descarga…", validar = "Validando información…",
  importar = "Importando información…", eliminar = "Eliminando registro…",
  sincronizar = "Sincronizando información…"
)
.rsh_loader_types <- function() names(.rsh_loader_messages)
.rsh_loader_flag <- function(value, name) {
  if (!is.logical(value) || length(value) != 1L || is.na(value)) stop(name, " debe ser lógico.", call. = FALSE)
}
.rsh_loader_logo <- "racafe-shiny-loaders-1.2.0/logo2.png"

.rsh_loader_dependency <- function() {
  htmltools::htmlDependency("racafe-shiny-loaders", "1.2.0",
    src = c(file = system.file("loaders", package = "racafeShiny")),
    script = "loaders.js", stylesheet = "loaders.css")
}

#' Contenido corporativo para los preloaders de bs4Dash
#' @param type Operación: inicio, actualizar, consultar, calculando, guardar, enviar,
#'   generar, descargar, validar, importar, eliminar o sincronizar.
#' @param text Mensaje de texto plano; NULL usa el mensaje de la variante.
#' @param logo Ruta o URL del logotipo; NULL usa logo2.png incluido en el paquete.
#' @param show_logo Mostrar el logotipo; FALSE lo oculta explícitamente.
#' @return Lista html/color compatible con el argumento preloader de bs4Dash.
#' @details No activa loaders automáticos. Use racafeLoaderUI para activar la detección
#'   en el navegador. Los recursos son locales y no requieren Compartido ni Bootstrap.
#' @examples
#' racafePreloader("inicio")
#' @export
racafePreloader <- function(type = "inicio", text = NULL, logo = NULL, show_logo = TRUE) {
  type <- match.arg(type, .rsh_loader_types())
  .rsh_loader_flag(show_logo, "show_logo")
  if (is.null(text)) text <- .rsh_loader_messages[[type]]
  text <- .rsh_loader_scalar(text, "text")
  # bs4Dash inserta este HTML en JavaScript: preserva también comillas y barras.
  text <- htmltools::htmlEscape(text)
  text <- gsub("'", "&#39;", text, fixed = TRUE)
  text <- gsub(intToUtf8(92L), "&#92;", text, fixed = TRUE)
  text <- gsub(intToUtf8(13L), "&#13;", text, fixed = TRUE)

  if (is.null(logo)) logo <- .rsh_loader_logo
  logo <- .rsh_loader_scalar(logo, "logo")
  card <- shiny::tags$div(class = paste("rsh-loader-card", paste0("rsh-loader--", type)),
    role = "status", `aria-live` = "polite", `aria-atomic` = "true",
    if (show_logo) shiny::tags$img(class = "rsh-loader-logo", src = logo, alt = "Racafé",
      `data-rsh-fallback` = .rsh_loader_logo),
    shiny::tags$p(class = "rsh-loader-text", htmltools::HTML(text)),
    shiny::tags$span(class = "rsh-loader-spinner", `aria-hidden` = "true"))
  .rsh_loader_preset(card, if (type == "inicio") "#e5e7e9" else "rgba(255,255,255,0.65)")
}

.rsh_loader_preset <- function(card, color) {
  # La lista preloader de bs4Dash se serializa dentro de un literal JavaScript.
  safe <- as.character(card)
  safe <- gsub("'", "&#39;", safe, fixed = TRUE)
  safe <- gsub(intToUtf8(92L), "&#92;", safe, fixed = TRUE)
  safe <- gsub(intToUtf8(13L), "&#13;", safe, fixed = TRUE)
  list(html = htmltools::attachDependencies(htmltools::HTML(safe), .rsh_loader_dependency()),
       color = color)
}

# Preloaders animados ----
.rsh_gifs <- c(
  inicio = "loading_initial", general = "loading_general", modulo = "loading_module", consultar = "querying_data",
  actualizar = "updating_data", procesar = "processing_data", calculando = "calculating", validar = "validating_data",
  guardar = "saving_data", cargar = "uploading_file", descargar = "downloading_file", generar = "generating_document",
  enviar = "sending_email", ia = "executing_ai", sincronizar = "synchronizing_data"
)

.rsh_acciones <- c(
  "Inicializando aplicación", "Cargando", "Cargando módulo", "Consultando información", "Actualizando información",
  "Procesando información", "Realizando cálculos", "Validando información", "Guardando información", "Cargando archivo",
  "Descargando archivo", "Generando documento", "Enviando correo electrónico", "Ejecutando inteligencia artificial",
  "Sincronizando información"
)

#' Tarjeta animada para Shiny, bs4Dash y waiter
#' @param gif Número del 1 al 15, clave, nombre base del WebP o ruta local o HTTPS a un GIF o WebP.
#' @param text Texto plano. NULL usa la acción del catálogo. Los puntos suspensivos se añaden automáticamente.
#' @param tiempo Mostrar el tiempo transcurrido desde la aparición de la tarjeta.
#' @param size Ancho y alto de la imagen en píxeles.
#' @return Lista html/color para bs4Dash, racafeLoaderUI o racafeLoader.
#' @details Claves en orden del 01 al 15: inicio, general, modulo, consultar, actualizar, procesar,
#'   calculando, validar, guardar, cargar, descargar, generar, enviar, ia y sincronizar.
#'   Los WebP de 128 px son locales. Para otra resolución indique una ruta explícita.
#'   Incluya racafeLoaderUI en el cuerpo de la página para cargar los recursos.
#' @examples
#' racafePreloaderAnimado("sincronizar", "Sincronizando pedidos", tiempo = TRUE)
#' racafePreloaderAnimado(14)
#' @export
racafePreloaderAnimado <- function(gif = "inicio", text = NULL, tiempo = FALSE, size = 96) {
  .rsh_loader_flag(tiempo, "tiempo")
  if (!is.numeric(size) || length(size) != 1L || !is.finite(size) || size <= 0) {
    stop("size debe ser un número positivo.", call. = FALSE)
  }
  if (is.numeric(gif)) gif <- as.character(gif)
  gif <- .rsh_loader_scalar(gif, "gif")
  indice <- match(gif, names(.rsh_gifs))
  if (is.na(indice)) indice <- match(gif, .rsh_gifs)
  if (grepl("^(0?[1-9]|1[0-5])$", gif)) indice <- as.integer(gif)
  carpeta <- paste0(dirname(.rsh_loader_logo), "/preloaders/")
  if (is.na(indice)) {
    if (grepl("[[:cntrl:]]|^[[:space:]]", gif) || !grepl("[.](gif|webp)([?#].*)?$", gif, ignore.case = TRUE) ||
        (grepl("^([a-zA-Z][a-zA-Z0-9+.-]*:|//)", gif) && !startsWith(gif, "https://"))) {
      stop("gif debe ser una clave, un número del 1 al 15 o una ruta GIF o WebP válida.", call. = FALSE)
    }
    src <- gif
    if (is.null(text)) text <- "Cargando"
  } else {
    src <- paste0(carpeta, .rsh_gifs[[indice]], ".webp")
    if (is.null(text)) text <- .rsh_acciones[[indice]]
  }
  text <- sub("([.]{3}|…)+$", "", trimws(.rsh_loader_scalar(text, "text")))
  text <- .rsh_loader_scalar(trimws(text), "text")
  fijo <- paste0(carpeta, "sello.png")
  tags <- shiny::tags
  card <- tags$div(class = "rsh-loader-card rsh-animado",
                   tags$picture(tags$source(media = "(prefers-reduced-motion: reduce)", srcset = fijo),
                                tags$img(class = "rsh-loader-logo", src = src, alt = "", width = size, height = size,
                                         style = paste0("--rsh-image-size:", size, "px;"),
                                         `data-rsh-fallback` = fijo)),
                   tags$div(class = "rsh-accion", role = "status", `aria-live` = "polite", text,
                            tags$span(class = "rsh-puntos", `aria-hidden` = "true",
                                      tags$span("."), tags$span("."), tags$span("."))),
                   if (tiempo) tags$div(class = "rsh-tiempo", role = "timer", `aria-live` = "off",
                                        "Tiempo transcurrido ", tags$span("00:00")))
  .rsh_loader_preset(card, "rgba(255,255,255,0.65)")
}

.rsh_validar_preset <- function(x) {
  if (!is.list(x) || !inherits(x$html, "html") || !is.character(x$color) || length(x$color) != 1L) {
    stop("Use el resultado de racafePreloaderAnimado() o racafePreloader().", call. = FALSE)
  }
}

#' Instalar loaders de inicio y actividad en el navegador
#' @param startup Mostrar el loader hasta el primer evento idle de Shiny.
#' @param busy Mostrarlo durante los ciclos busy/idle de Shiny.
#' @param triggers Vector de IDs de botones que lo muestran inmediatamente al pulsar.
#'   Nombre cada elemento con una operación o clave de animaciones; admite nombres repetidos.
#' @param ns Función namespace opcional para IDs locales de triggers.
#' @inheritParams racafePreloader
#' @return Recursos y configuración UI; incluya una vez en el body de la aplicación.
#' @details La activación por clic ocurre sin esperar al servidor y conserva los bindings.
#'   El cierre automático ocurre en idle, error de conexión o desconexión. No convierte
#'   tareas síncronas en asíncronas ni permite progreso intermedio mientras R está bloqueado.
#'   No registre botones sin acción de servidor: no producirían un ciclo busy/idle.
#'   Para tareas asíncronas use el objeto racafeLoader y cierre al resolver o rechazar.
#'   Si bs4Dash ya muestra un preloader, el automático cede para no duplicarlo.
#'   Se recomienda startup FALSE cuando bs4Dash controla la carga inicial.
#' @examples
#' racafeLoaderUI(triggers = c(actualizar = "recargar", calculando = "procesar"))
#' @export
#' @param input_scope Selector CSS optativo de controles que activan el loader antes del envío.
#' @param confirm_input Input con observador R que confirma el ciclo del loader anticipado.
#' @param animaciones Lista nombrada de tarjetas. inicio controla el arranque y calculando el estado busy.
racafeLoaderUI <- function(startup = TRUE, busy = TRUE, triggers = NULL, ns = NULL, logo = NULL,
                            show_logo = TRUE, input_scope = NULL, confirm_input = NULL,
                            animaciones = NULL) {
  .rsh_loader_flag(startup, "startup")
  .rsh_loader_flag(busy, "busy")
  .rsh_loader_flag(show_logo, "show_logo")
  if (!is.null(ns) && !is.function(ns)) stop("ns debe ser una función.", call. = FALSE)
  if (!is.null(triggers) && (!is.character(triggers) || anyNA(triggers) || any(!nzchar(triggers)))) {
    stop("triggers debe contener IDs de botones.", call. = FALSE)
  }
  if (!is.null(input_scope)) input_scope <- .rsh_loader_scalar(input_scope, "input_scope")
  if (!is.null(confirm_input)) {
    confirm_input <- .rsh_loader_scalar(confirm_input, "confirm_input")
    if (!is.null(ns) && !startsWith(confirm_input, ns(""))) confirm_input <- ns(confirm_input)
  }
  if (!is.null(input_scope) && is.null(confirm_input)) {
    stop("input_scope requiere confirm_input con un observador de servidor.", call. = FALSE)
  }
  if (!is.null(animaciones)) {
    claves <- names(animaciones)
    if (!is.list(animaciones) || is.null(claves) || anyNA(claves) || anyDuplicated(claves) ||
        any(!grepl("^[a-zA-Z][a-zA-Z0-9_-]*$", claves))) {
      stop("animaciones debe ser una lista con claves válidas y únicas.", call. = FALSE)
    }
    lapply(animaciones, .rsh_validar_preset)
  }
  operaciones <- union(.rsh_loader_types(), names(animaciones))
  types <- names(triggers)
  if (is.null(types)) types <- rep("calculando", length(triggers))
  if (anyNA(types)) stop("Variante de trigger no válida.", call. = FALSE)
  types[!nzchar(types)] <- "calculando"
  if (any(!types %in% operaciones)) stop("Variante de trigger no válida.")
  if (!is.null(ns)) triggers <- vapply(triggers, function(id) {
    if (startsWith(id, ns(""))) id else ns(id)
  }, character(1))
  config <- shiny::tags$div(class = "rsh-loader-config", hidden = "hidden",
    `data-input-scope` = input_scope, `data-confirm-input` = confirm_input,
    `data-startup` = tolower(as.character(startup)), `data-busy` = tolower(as.character(busy)),
    lapply(operaciones, function(type) {
      tarjeta <- animaciones[[type]]
      if (is.null(tarjeta)) tarjeta <- racafePreloader(type, logo = logo, show_logo = show_logo)
      shiny::tags$template(`data-rsh-type` = type, tarjeta$html)
    }),
    lapply(seq_along(triggers), function(i) {
      shiny::tags$span(`data-rsh-trigger` = triggers[[i]], `data-rsh-type` = types[[i]])
    }))
  shiny::tagList(waiter::use_waiter(),
                 htmltools::attachDependencies(config, .rsh_loader_dependency()))
}

#' Crear un objeto waiter con presentación corporativa
#' @inheritParams racafePreloader
#' @param preloader Tarjeta de racafePreloaderAnimado o racafePreloader. Tiene prioridad sobre type, text y logo.
#' @param session Sesión Shiny, incluida la sesión de un módulo.
#' @param id ID local opcional del contenedor a cubrir; NULL cubre la pantalla.
#' @param ns Namespace opcional; por defecto utiliza session$ns para el contenedor.
#' @return Objeto racafe_loader que encapsula waiter::Waiter con métodos show(), hide() y update(html).
#' @details Incluya racafeLoaderUI en la UI. En trabajo síncrono, show seguido de un
#'   cálculo bloqueante puede no enviarse a tiempo: utilice triggers o busy en la UI.
#'   Proteja el cierre con on.exit(loader$hide(), add = TRUE) en una función o un
#'   tryCatch con finally. En trabajo asíncrono cierre en ambas ramas de la promesa.
#'   No comparta el objeto entre sesiones. Para actualizar el texto use
#'   loader$update(racafePreloader("calculando", text = "Nuevo mensaje")$html).
#' @export
racafeLoader <- function(session = shiny::getDefaultReactiveDomain(), type = "inicio", text = NULL,
                         logo = NULL, id = NULL, ns = NULL, show_logo = TRUE, preloader = NULL) {
  if (is.null(session)) stop("Se requiere una sesión Shiny activa.", call. = FALSE)
  preset <- if (is.null(preloader)) racafePreloader(type, text, logo, show_logo) else preloader
  .rsh_validar_preset(preset)
  if (!is.null(id)) {
    id <- .rsh_loader_scalar(id, "id")
    if (is.null(ns)) ns <- session$ns
    if (!is.function(ns)) stop("ns debe ser una función.", call. = FALSE)
    if (!startsWith(id, ns(""))) id <- ns(id)
  }
  loader <- waiter::Waiter$new(id = id, html = preset$html, color = preset$color,
    hide_on_render = FALSE, hide_on_error = FALSE, hide_on_silent_error = FALSE)
  # Waiter consulta el dominio al invocar cada método; fijamos la sesión del objeto.
  structure(list(
    show = function() shiny::withReactiveDomain(session, loader$show()),
    hide = function() shiny::withReactiveDomain(session, loader$hide()),
    update = function(html) shiny::withReactiveDomain(session, loader$update(html))
  ), class = "racafe_loader")
}
