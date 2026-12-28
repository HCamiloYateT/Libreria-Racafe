#' Boton corporativo
#' @param id ID local.
#' @param label Texto; puede ser NULL para boton solo con icono.
#' @param icon Icono Font Awesome de shiny::icon, o NULL.
#' @param variant primary, secondary, success, warning, danger, ghost.
#' @param size xxs, xs, sm, md, lg.
#' @param ns Namespace de modulo.
#' @param title Tooltip accesible.
#' @param disabled Estado inicial deshabilitado.
#' @param loading Estado inicial ocupado, sin cambiar el binding.
#' @param ... Argumentos adicionales para racafeButton.
#' @return Etiqueta HTML de botón Shiny; las variantes conservan el ID para `input$id`.
#' @export
racafeButton <- function(id, label, icon = NULL,
                         variant = c("primary", "secondary", "success", "warning", "danger", "ghost"),
                         size = c("sm", "xxs", "xs", "md", "lg"),
                         ns = NULL, title = NULL, disabled = FALSE, loading = FALSE) {
  variant <- match.arg(variant)
  size <- match.arg(size)
  if (is.null(label) && is.null(icon)) stop("label e icon no pueden ser ambos NULL")
  content <- shiny::tagList(if (!is.null(icon)) .rf_icon(icon),
                            if (!is.null(label)) shiny::tags$span(label))
  btn <- shiny::actionButton(.rf_id(id, ns), label = content,
                             class = .rf_button_class(variant, size))
  if (!is.null(title)) btn <- shiny::tagAppendAttributes(btn, title = title)
  .rf_flag(disabled, "disabled")
  .rf_flag(loading, "loading")
  if (isTRUE(disabled) || loading) btn <- shiny::tagAppendAttributes(btn, disabled = "disabled")
  if (loading) btn <- shiny::tagAppendAttributes(btn, class = "rf-btn--loading", `aria-busy` = "true")
  btn <- shiny::tagAppendAttributes(btn, `data-rf-inactive` = tolower(as.character(disabled)))
  .rf_attach(btn)
}

#' @rdname racafeButton
#' @export
racafeButtonSave <- function(id, label = "Guardar cambios", ns = NULL, ...) {
  racafeButton(id, label, icon = "floppy-disk", variant = "primary", ns = ns, ...)
}
#' @rdname racafeButton
#' @export
racafeButtonCancel <- function(id, label = "Cancelar", ns = NULL, ...) {
  racafeButton(id, label, icon = "xmark", variant = "secondary", ns = ns, ...)
}
#' @rdname racafeButton
#' @export
racafeButtonDelete <- function(id, label = "Eliminar", ns = NULL, ...) {
  racafeButton(id, label, icon = "trash", variant = "danger", ns = ns, ...)
}
#' Boton para downloadHandler (no actionButton)
#' @param id ID local asociado al downloadHandler.
#' @param label Texto.
#' @param icon Nombre o etiqueta de icono; NULL omite el icono sin añadir uno predeterminado.
#' @param variant Variante CSS.
#' @param size Tamano.
#' @param ns Namespace.
#' @return Etiqueta HTML de descarga asociada a un `shiny::downloadHandler`.
#' @param disabled,loading Estados visuales iniciales.
#' @param validate Validar mediante racafeDownloadHandler antes de iniciar la descarga.
#' @export
racafeButtonDownload <- function(id, label = "Descargar", icon = "download",
                                 variant = "secondary", size = "sm", ns = NULL, disabled = FALSE,
                                 loading = FALSE, validate = FALSE) {
  .rf_flag(disabled, "disabled"); .rf_flag(loading, "loading"); .rf_flag(validate, "validate")
  tag <- shiny::downloadButton(.rf_id(id, ns), label = label, icon = .rf_icon(icon),
                                  class = .rf_button_class(variant, size))
  .rf_attach(shiny::tagAppendAttributes(tag, `data-rf-validate-download` = tolower(as.character(validate)),
    `data-rf-inactive` = tolower(as.character(disabled)), `aria-disabled` = if (disabled || loading) "true",
    `aria-busy` = if (loading) "true", class = if (loading) "rf-btn--loading"))
}

#' Mostrar alerta SweetAlert corporativa
#' @param session Sesion Shiny.
#' @param title Titulo.
#' @param text Mensaje de texto plano.
#' @param type success, error, warning, info, question, loading o empty.
#' @param details Detalles técnicos opcionales y explícitos, escapados como texto.
#' @return El resultado de enviar la alerta a la sesión; se usa por su efecto secundario.
#' @export
racafeAlert <- function(session, title, text,
                        type = c("info", "success", "error", "warning", "question", "loading", "empty"),
                        details = NULL) {
  if (identical(type, "e")) type <- "error"
  type <- match.arg(type)
  styled <- !is.null(details) || type %in% c("loading", "empty")
  if (styled) text <- racafeFormMessage(text, if (type == "question") "info" else type, details)
  shinyWidgets::sendSweetAlert(session = session, title = title, text = text,
    type = if (type %in% c("loading", "empty")) NULL else type, width = "420px", html = styled)
}

#' Confirmar una acción y ejecutarla una sola vez
#' @param id ID local de la confirmación; no debe usarse en otro control.
#' @param action Función de un argumento que recibe los datos confirmados.
#' @param error_title Título del aviso si la acción falla; el mensaje del error se muestra debajo.
#' @param session Sesión Shiny del módulo.
#' @return Función `ask(data, title, text, ...)` que abre la confirmación; `...` admite type,
#'   confirm_label y cancel_label de racafeConfirm.
#' @details Regístrela una vez en el server, fuera de otros observers. Los datos se fijan al
#'   preguntar y se descartan al confirmar o cancelar, así que repetir la respuesta no repite la
#'   acción. Compruebe permisos y reglas de negocio dentro de action.
#' @examples
#' \dontrun{
#' eliminar <- racafeConfirmAction("confirmar", function(id) borrar(id), "No fue posible eliminar")
#' shiny::observeEvent(input$eliminar, eliminar(input$registro, "Eliminar", "¿Eliminar el registro?"))
#' }
#' @export
racafeConfirmAction <- function(id, action, error_title = "No fue posible completar la acci\u00f3n",
                                session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) stop("Se requiere una sesi\u00f3n Shiny activa.", call. = FALSE)
  if (!is.function(action)) stop("action debe ser una funci\u00f3n.", call. = FALSE)
  .rf_scalar(id, "id")
  .rf_scalar(error_title, "error_title")
  pending <- NULL
  shiny::observeEvent(session$input[[id]], {
    current <- pending
    pending <<- NULL
    if (!isTRUE(session$input[[id]]) || is.null(current)) return(invisible(NULL))
    tryCatch(action(current$data), shiny.silent.error = function(e) NULL, error = function(e) {
      racafeNotify(session, error_title, conditionMessage(e), type = "error")
    })
  }, ignoreInit = TRUE, domain = session)
  function(data = NULL, title, text, ...) {
    pending <<- list(data = data)
    racafeConfirm(session, id, title, text, ..., ns = session$ns)
    invisible(NULL)
  }
}

#' Confirmacion SweetAlert con resultado en input$id
#' @inheritParams racafeAlert
#' @param id ID local de resultado logico.
#' @param confirm_label Texto del boton confirmar.
#' @param cancel_label Texto del boton cancelar.
#' @param ns Namespace opcional; pasar session$ns dentro de modulos.
#' @return El resultado de enviar la confirmación; la respuesta llega como lógico a `input$id`.
#' @export
racafeConfirm <- function(session, id, title, text, type = "warning",
                          confirm_label = "Confirmar", cancel_label = "Cancelar", ns = NULL) {
  shinyWidgets::confirmSweetAlert(
    session = session, inputId = .rf_id(id, ns), title = title, text = text,
    type = type, btn_labels = c(cancel_label, confirm_label),
    btn_colors = c("#6C757D", "#DA291C"), width = "420px", html = FALSE
  )
}
