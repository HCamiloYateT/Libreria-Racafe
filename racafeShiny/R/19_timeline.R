# Validación y normalización ----
.rsh_timeline_choice <- function(value, name, choices) {
  value <- .rsh_ui_text(value, name)
  if (!value %in% choices) stop(name, " debe ser uno de: ", paste(choices, collapse = ", "), ".", call. = FALSE)
  value
}

.rsh_timeline_id <- function(value, name) {
  value <- .rsh_ui_text(value, name)
  if (grepl("[[:space:][:cntrl:]]", value)) stop(name, " no admite espacios ni caracteres de control.", call. = FALSE)
  value
}

.rsh_timeline_number <- function(value, name) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < 0) {
    stop(name, " debe ser un n\u00famero finito no negativo.", call. = FALSE)
  }
}

.rsh_timeline_length <- function(value, name, allow_auto = TRUE) {
  if (is.null(value)) return(NULL)
  if (is.numeric(value)) {
    .rsh_timeline_number(value, name)
    return(paste0(value, "px"))
  }
  value <- .rsh_ui_text(value, name)
  if (allow_auto && value == "auto") return(value)
  if (!grepl("^(0|[0-9]*\\.?[0-9]+(px|%|em|rem|vh|vw|dvh|dvw|ch|vmin|vmax))$", value)) {
    stop(name, " debe ser una dimensi\u00f3n CSS no negativa o un n\u00famero en p\u00edxeles.", call. = FALSE)
  }
  value
}

.rsh_timeline_color <- function(value, name) {
  if (is.null(value)) return(NULL)
  value <- .rsh_ui_text(value, name)
  theme <- c(primary = "#007bff", secondary = "#6c757d", success = "#28a745", danger = "#dc3545",
             warning = "#ffc107", info = "#17a2b8", light = "#f8f9fa", dark = "#343a40")
  if (value %in% names(theme)) return(sprintf("var(--bs-%s, var(--%s, %s))", value, value, theme[[value]]))
  if (grepl("^#([[:xdigit:]]{3,4}|[[:xdigit:]]{6}|[[:xdigit:]]{8})$", value)) return(value)
  if (tolower(value) %in% c("transparent", "currentcolor", "rebeccapurple")) return(value)
  if (grepl("^var\\(--[a-zA-Z0-9_-]+\\)$", value)) return(value)
  number <- "[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)"
  alpha <- paste0(number, "%?")
  rgb <- paste0("rgba?\\((?:", alpha, "\\s*,\\s*", alpha, "\\s*,\\s*", alpha, "(?:\\s*,\\s*", alpha,
                ")?|", alpha, " +", alpha, " +", alpha, "(?:\\s*/\\s*", alpha, ")?)\\)")
  hue <- paste0(number, "(?:deg|rad|turn|grad)?")
  hsl <- paste0("hsla?\\((?:", hue, "\\s*,\\s*", number, "%\\s*,\\s*", number, "%(?:\\s*,\\s*", alpha,
                ")?|", hue, " +", number, "% +", number, "%(?:\\s*/\\s*", alpha, ")?)\\)")
  if (grepl(paste0("^(?:", rgb, "|", hsl, ")$"), value, perl = TRUE, ignore.case = TRUE)) return(value)
  if (grepl("^[[:alnum:]]+$", value)) {
    css <- c("gray", "grey", "green", "maroon", "purple", "lime", "aqua", "fuchsia", "silver", "teal", "olive",
             "crimson", "indigo")
    if (tolower(value) %in% css) return(value)
    rgb <- tryCatch(grDevices::col2rgb(value), error = function(e) NULL)
    if (!is.null(rgb) && !grepl("^[0-9]+$", value)) {
      return(grDevices::rgb(rgb[1L], rgb[2L], rgb[3L], maxColorValue = 255))
    }
  }
  stop(name, " no contiene un color CSS admitido.", call. = FALSE)
}

.rsh_timeline_markers <- c("dot", "solid", "outline", "icon", "number", "custom")
.rsh_timeline_orders <- c("desc", "asc", "none")

.rsh_timeline_date <- function(value, tz, id) {
  invalid <- list(value = NA_real_, label = NULL)
  if (is.null(value)) return(invalid)
  fail <- function() {
    warning("date del evento \u00ab", id, "\u00bb no es v\u00e1lida. Use AAAA-MM-DD o AAAA-MM-DD HH:MM:SS.", call. = FALSE)
    list(value = NA_real_, label = "Fecha inv\u00e1lida")
  }
  if (length(value) != 1L) return(fail())
  if ((is.atomic(value) || inherits(value, "POSIXlt")) && is.na(value)) return(invalid)
  day <- inherits(value, "Date")
  if (is.character(value)) {
    value <- trimws(value)
    if (!nzchar(value)) return(invalid)
    pattern <- "^([0-9]{4}-[0-9]{2}-[0-9]{2})(?:[ T]([0-9]{2}:[0-9]{2}:[0-9]{2})(Z|[+-][0-9]{2}:?[0-9]{2})?)?$"
    parts <- regmatches(value, regexec(pattern, value, perl = TRUE))[[1L]]
    if (!length(parts)) {
      if (!grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}( [0-9]{2}:[0-9]{2}:[0-9]{2})?$", value)) return(fail())
      parts <- c(value, paste(substr(value, 7, 10), substr(value, 4, 5), substr(value, 1, 2), sep = "-"),
                 trimws(substring(value, 11L)), "")
    }
    day <- !nzchar(parts[3L])
    offset <- parts[4L]
    raw <- paste(parts[2L], if (day) "00:00:00" else parts[3L])
    fmt <- "%Y-%m-%d %H:%M:%S"
    value <- as.POSIXct(strptime(raw, fmt, tz = "UTC"))
    if (is.na(value) || !identical(format(value, fmt, tz = "UTC"), raw)) return(fail())
    if (!nzchar(offset)) value <- lubridate::force_tz(value, tz, roll_dst = c("NA", "NA"))
    if (nzchar(offset) && offset != "Z") {
      offset <- sub(":", "", offset, fixed = TRUE)
      hours <- as.integer(substr(offset, 2L, 3L))
      minutes <- as.integer(substr(offset, 4L, 5L))
      if (hours > 23L || minutes > 59L) return(fail())
      sign <- if (startsWith(offset, "-")) -1 else 1
      value <- value - sign * (hours * 3600 + minutes * 60)
    }
  } else if (day) {
    if (!is.finite(as.numeric(value))) return(fail())
    value <- as.POSIXct(format(value, "%Y-%m-%d"), tz = tz)
  } else if (inherits(value, "POSIXt")) {
    value <- as.POSIXct(value)
  } else {
    return(fail())
  }
  if (!is.finite(as.numeric(value))) return(fail())
  list(value = as.numeric(value), label = format(value, if (day) "%d/%m/%Y" else "%d/%m/%Y %H:%M:%S", tz = tz))
}

.rsh_timeline_has_content <- function(value) {
  if (inherits(value, c("shiny.tag", "shiny.tag.function"))) return(TRUE)
  if (is.list(value)) return(any(vapply(value, .rsh_timeline_has_content, logical(1))))
  length(value) > 0L && any(!is.na(value) & nzchar(trimws(as.character(value))))
}

.rsh_timeline_metadata <- function(metadata) {
  if (is.null(metadata) || inherits(metadata, c("shiny.tag", "shiny.tag.list", "html", "shiny.tag.function"))) {
    return(metadata)
  }
  if (!length(metadata)) return(NULL)
  if (!is.list(metadata) || is.null(names(metadata)) || anyNA(names(metadata)) || any(!nzchar(names(metadata)))) {
    stop("metadata debe ser una lista nombrada o contenido HTML expl\u00edcito.", call. = FALSE)
  }
  tags <- shiny::tags
  metadata <- Filter(.rsh_timeline_has_content, metadata)
  if (!length(metadata)) return(NULL)
  tags$dl(class = "racafe-timeline-metadata", lapply(seq_along(metadata), function(i) {
    tags$div(tags$dt(names(metadata)[i]), tags$dd(metadata[[i]]))
  }))
}

.rsh_timeline_items <- function(items) {
  if (is.null(items)) return(list())
  if (!is.list(items) || !all(vapply(items, inherits, logical(1), "racafeTimelineItem"))) {
    stop("items debe ser una lista de eventos creados con racafeTimelineItem().", call. = FALSE)
  }
  ids <- vapply(items, function(item) item$id, character(1))
  if (anyDuplicated(ids)) stop("items contiene un id duplicado: ", ids[anyDuplicated(ids)], ".", call. = FALSE)
  unname(items)
}

.rsh_timeline_expand <- function(expand, ids = NULL) {
  if (!is.character(expand) || anyNA(expand) || anyDuplicated(expand)) {
    stop("expand debe ser una opci\u00f3n o un vector de identificadores \u00fanicos.", call. = FALSE)
  }
  if (length(expand) == 1L && expand %in% c("none", "first", "last", "all")) return(list(mode = expand))
  ids_expand <- vapply(expand, .rsh_timeline_id, character(1), name = "expand")
  unknown <- if (!is.null(ids)) setdiff(ids_expand, ids) else character()
  if (length(unknown)) {
    stop("expand referencia eventos inexistentes: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  }
  list(mode = "ids", ids = as.list(unname(ids_expand)))
}

# Evento individual ----

#' Evento para una cronología Racafé
#' @param id Identificador estable y único dentro de la cronología.
#' @param title Título del evento en texto plano.
#' @param date Date, POSIXct, POSIXlt, ISO AAAA-MM-DD o AAAA-MM-DD HH:MM:SS (también con
#'   T, Z y desfase explícito) o DD/MM/AAAA con hora opcional. NULL omite la fecha.
#' @param ... Etiquetas o componentes adicionales del cuerpo.
#' @param subtitle,user Texto secundario y responsable opcionales. También admiten etiquetas explícitas.
#' @param icon Nombre Font Awesome o etiqueta Shiny decorativa.
#' @param color Color Bootstrap, hexadecimal, nombre, variable CSS simple, RGB o HSL.
#' @param marker Contenido explícito del marcador. Si se proporciona, prevalece sobre el estilo.
#' @param markerStyle "dot" (concéntrico), "solid", "outline", "icon", "number" o "custom". NULL hereda el estilo.
#' @param status Estado visible en texto o como etiqueta explícita.
#' @param statusColor Color del indicador. NULL utiliza el color del evento.
#' @param description,content Descripción y contenido HTML o Shiny del cuerpo.
#' @param metadata Lista nombrada de metadatos o una etiqueta HTML para reemplazar la representación.
#' @param actions,footer Acciones y pie personalizados.
#' @param expanded TRUE o FALSE prevalece sobre la expansión inicial. NULL la hereda.
#' @param collapsible Permite alternar el cuerpo. Con FALSE, el cuerpo permanece visible.
#' @param disabled Deshabilita la interacción con el encabezado y las operaciones globales.
#' @param tooltip Texto de ayuda opcional del evento.
#' @param separator Muestra una línea divisoria entre el encabezado y el cuerpo.
#' @return Descriptor de evento para usar en [racafeTimeline()] y [updateRacafeTimeline()].
#' @examples
#' racafeTimelineItem("aprobado", "Solicitud aprobada", as.Date("2026-12-01"),
#'                    status = "Aprobado", color = "success", metadata = list(Origen = "Portal"))
#' @export
racafeTimelineItem <- function(id, title, date = NULL, ..., subtitle = NULL, icon = NULL, color = "secondary",
                               marker = NULL, markerStyle = NULL, status = NULL, statusColor = NULL,
                               description = NULL, content = NULL, user = NULL, metadata = NULL, actions = NULL,
                               footer = NULL, expanded = NULL, collapsible = TRUE, disabled = FALSE, tooltip = NULL,
                               separator = TRUE) {
  id <- .rsh_timeline_id(id, "id")
  title <- .rsh_ui_text(title, "title")
  if (!nzchar(trimws(title))) stop("title no debe estar vac\u00edo.", call. = FALSE)
  if (!is.null(expanded)) .rsh_ui_flag(expanded, "expanded")
  .rsh_ui_flag(collapsible, "collapsible")
  .rsh_ui_flag(disabled, "disabled")
  .rsh_ui_flag(separator, "separator")
  if (!is.null(markerStyle)) .rsh_timeline_choice(markerStyle, "markerStyle", .rsh_timeline_markers)
  if (is.character(icon)) icon <- shiny::icon(.rsh_ui_text(icon, "icon"))
  if (!is.null(icon) && !inherits(icon, "shiny.tag")) stop("icon debe ser un nombre o etiqueta Shiny.", call. = FALSE)
  tags <- shiny::tags
  body <- shiny::tagList(description, content, ...)
  metadata <- .rsh_timeline_metadata(metadata)
  structure(list(id = id, title = title, date = date, subtitle = subtitle, user = user, status = status,
                 color = .rsh_timeline_color(color, "color"),
                 statusColor = .rsh_timeline_color(statusColor, "statusColor"),
                 icon = icon, marker = marker, markerStyle = markerStyle,
                 body = shiny::tagList(
                   if (.rsh_timeline_has_content(body)) tags$div(class = "racafe-timeline-content", body), metadata,
                   if (.rsh_timeline_has_content(actions)) tags$div(class = "racafe-timeline-actions", actions),
                   if (.rsh_timeline_has_content(footer)) tags$div(class = "racafe-timeline-item-footer", footer)),
                 expanded = expanded, collapsible = collapsible, disabled = disabled, separator = separator,
                 tooltip = if (!is.null(tooltip)) .rsh_ui_text(tooltip, "tooltip")), class = "racafeTimelineItem")
}

# Construcción HTML ----
.rsh_timeline_dependency <- function() {
  htmltools::htmlDependency("racafe-shiny-timeline", "1.0.0", src = "timeline", package = "racafeShiny",
                            stylesheet = "timeline.css", script = "timeline.js")
}

.rsh_timeline_css <- function(...) {
  values <- Filter(Negate(is.null), list(...))
  if (length(values)) paste0(names(values), ":", values, collapse = ";")
}

.rsh_timeline_token <- function(value) {
  paste(sprintf("%02x", as.integer(charToRaw(enc2utf8(value)))), collapse = "")
}

.rsh_timeline_item_tag <- function(item, inputId, date, open = FALSE, position = NULL, default_marker = NULL) {
  tags <- shiny::tags
  has_body <- .rsh_timeline_has_content(item$body)
  toggle <- has_body && item$collapsible
  open <- has_body && (open || !item$collapsible)
  body_id <- paste0("rsh-timeline-", .rsh_timeline_token(inputId), "-", .rsh_timeline_token(item$id))
  values <- Filter(.rsh_timeline_has_content, list(date$label, item$subtitle, item$user))
  marker_style <- if (is.null(item$markerStyle)) default_marker else item$markerStyle
  tags$li(class = "racafe-timeline-item", `data-event-id` = item$id, `data-event-date` = if (is.finite(date$value))
    format(date$value, scientific = FALSE, trim = TRUE, digits = 17, decimal.mark = "."),
    `data-initial` = if (!is.null(item$expanded)) tolower(as.character(item$expanded)),
    `data-open` = tolower(as.character(open)), `data-toggle` = tolower(as.character(toggle)),
    `data-disabled` = tolower(as.character(item$disabled)), `data-marker-style` = marker_style,
    `data-separator` = tolower(as.character(item$separator)),
    style = .rsh_timeline_css("--rsh-tl-event-color" = item$color, "--rsh-tl-status-color" = item$statusColor),
    tags$div(class = "racafe-timeline-rail", `aria-hidden` = if (is.null(item$marker)) "true",
      tags$span(class = "racafe-timeline-marker", `data-custom-marker` = if (!is.null(item$marker)) "true",
        item$marker, if (is.null(item$marker)) shiny::tagList(
          tags$span(class = "racafe-timeline-marker-dot"),
          tags$span(class = "racafe-timeline-marker-icon", if (is.null(item$icon)) "\u25cf" else item$icon),
          tags$span(class = "racafe-timeline-marker-number", position)))),
    tags$div(class = "racafe-timeline-card",
      tags$div(class = "racafe-timeline-item-header", title = item$tooltip,
        if (!is.null(item$icon)) tags$span(class = "racafe-timeline-icon", `aria-hidden` = "true", item$icon),
        tags$div(class = "racafe-timeline-item-heading",
          tags$div(class = "racafe-timeline-item-title", item$title),
          if (length(values)) tags$div(class = "racafe-timeline-summary", lapply(values, tags$span))),
        if (.rsh_timeline_has_content(item$status)) tags$span(class = "racafe-timeline-status", item$status),
        if (toggle && !item$disabled) tags$button(type = "button", class = "racafe-timeline-toggle",
          `aria-label` = paste("Detalles de", item$title), `aria-controls` = body_id,
          `aria-expanded` = tolower(as.character(open)),
          tags$span(class = "racafe-timeline-chevron", `aria-hidden` = "true"))),
      if (has_body) tags$div(id = body_id, class = "racafe-timeline-item-body",
        hidden = if (!open) "hidden", inert = if (!open) "", `aria-hidden` = tolower(as.character(!open)),
        tags$div(class = "racafe-timeline-body-clip", tags$div(class = "racafe-timeline-body-content", item$body)))))
}

.rsh_timeline_initial <- function(items, expand, accordion) {
  ids <- vapply(items, function(item) item$id, character(1))
  toggles <- vapply(items, function(item) item$collapsible && .rsh_timeline_has_content(item$body), logical(1))
  eligible <- ids[toggles & !vapply(items, function(item) identical(item$expanded, FALSE) ||
    (item$disabled && !isTRUE(item$expanded)), logical(1))]
  selected <- switch(expand$mode, first = utils::head(eligible, 1L), last = utils::tail(eligible, 1L),
                     all = eligible, ids = unlist(expand$ids), none = character())
  open <- toggles & vapply(items, function(item) {
    if (!is.null(item$expanded)) item$expanded else !item$disabled && item$id %in% selected
  }, logical(1))
  if (accordion && sum(open) > 1L) {
    warning("accordion admite un solo evento abierto. Se conserva el primero en el orden visible.", call. = FALSE)
    open[which(open)[-1L]] <- FALSE
  }
  open
}

.rsh_timeline_control <- function(action, label, icon, visible) {
  shiny::tags$button(type = "button", class = "btn btn-sm racafe-timeline-control", `data-timeline-action` = action,
                     title = label, `aria-label` = label, hidden = if (!visible) "hidden",
                     shiny::tags$span(`aria-hidden` = "true", icon))
}

# Componente principal ----

#' Cronología vertical para aplicaciones Shiny
#' @param inputId Identificador de la cronología. Use ns("historial") en la UI de un módulo.
#' @param ... Eventos creados con [racafeTimelineItem()].
#' @param items Lista de eventos generados dinámicamente. Se añade después de los eventos de ....
#' @param title,subtitle Título y subtítulo en texto plano. NULL los omite.
#' @param width,height,maxHeight Dimensiones CSS o números en píxeles. El listado se desplaza internamente
#'   cuando se limita la altura.
#' @param variant "default", "minimal", "compact" o "accent".
#' @param size "sm", "md" o "lg".
#' @param order "desc", "asc" o "none". Las fechas ausentes o inválidas van al final en ambos órdenes cronológicos.
#' @param expand "none", "all", "first", "last" o un vector de identificadores de eventos.
#' @param accordion TRUE limita la expansión a un evento desplegable y ofrece un control para cerrarlo.
#' @param showHeader,showCount,showExpandAll,showOrder,showLine Visibilidad del encabezado, contador,
#'   control de expansión, control de orden y eje, respectivamente.
#' @param lineColor,lineWidth,lineStyle Color CSS, grosor en píxeles y estilo "solid", "dashed" o "dotted" del eje.
#' @param markerStyle Estilo predeterminado del marcador. Consulte [racafeTimelineItem()].
#' @param gap Separación CSS o numérica. NULL usa la separación del tamaño y variante seleccionados.
#' @param bordered Muestra el borde de las tarjetas en las variantes que lo admiten.
#' @param animation,animationDuration Activa las transiciones y define su duración en milisegundos.
#' @param headerActions Etiquetas o controles adicionales del encabezado, incluidos botones de racafeForms.
#' @param emptyText Mensaje en texto plano cuando no hay eventos.
#' @param tooltip Texto de ayuda contextual de la cronología.
#' @param tz Zona horaria IANA usada para mostrar fechas e interpretar cadenas sin desfase.
#' @return Etiqueta HTML con dependencias de racafeShiny y un binding Shiny.
#' @details En el servidor, input$historial expone expanded (IDs de los eventos desplegables abiertos),
#'   order, lastEvent (NULL en acciones colectivas), lastAction y timestamp (milisegundos Unix).
#'   Las acciones son init, expand, collapse, expand_all, collapse_all, change_order y update.
#'   Los cuerpos permanentes quedan fuera de expanded. Un evento deshabilitado que esté abierto en modo
#'   acordeón conserva su posición abierta hasta una actualización explícita del servidor.
#'
#'   Abrir, cerrar y reordenar conserva los nodos de los inputs. Los outputs de Shiny vuelven a medirse
#'   tras mostrar el cuerpo. Para widgets pesados, use expanded para decidir cuándo generar sus datos
#'   u outputs. Las acciones y reglas de negocio pertenecen a la aplicación.
#' @examples
#' racafeTimeline("historial",
#'   racafeTimelineItem("inicio", "Solicitud creada", "2026-11-29"),
#'   racafeTimelineItem("envio", "Solicitud enviada", "2026-12-01",
#'                      content = shiny::tags$p("Enlace enviado por correo.")),
#'   showOrder = TRUE)
#'
#' registros <- data.frame(id = c("a", "b"), titulo = c("Recibido", "Aprobado"))
#' eventos <- lapply(seq_len(nrow(registros)), function(i) {
#'   racafeTimelineItem(registros$id[i], registros$titulo[i], description = "Detalle")
#' })
#' racafeTimeline("registros", items = eventos, accordion = TRUE)
#'
#' historialUI <- function(id) {
#'   ns <- shiny::NS(id)
#'   racafeTimeline(ns("historial"),
#'     racafeTimelineItem("nota", "Nota", content = shiny::textInput(ns("detalle"), "Detalle")))
#' }
#' historialServer <- function(id) {
#'   shiny::moduleServer(id, function(input, output, session) {
#'     shiny::observeEvent(input$historial, {
#'       if (identical(input$historial$lastAction, "init")) {
#'         updateRacafeTimeline(session, "historial", title = "Historial del módulo")
#'       }
#'     })
#'   })
#' }
#' shiny::modalDialog(historialUI("solicitud"), title = "Detalle de la solicitud")
#' @export
racafeTimeline <- function(inputId, ..., items = NULL, title = "Historial de actividad", subtitle = NULL,
                           width = "100%", height = NULL, maxHeight = NULL, variant = "default", size = "sm",
                           order = "desc", expand = "first", accordion = FALSE, showHeader = TRUE, showCount = TRUE,
                           showExpandAll = TRUE, showOrder = FALSE, showLine = TRUE, lineColor = NULL, lineWidth = 2,
                           lineStyle = "solid", markerStyle = "dot", gap = NULL, bordered = TRUE, animation = TRUE,
                           animationDuration = 180, headerActions = NULL, emptyText = "No se registran eventos.",
                           tooltip = NULL, tz = "America/Bogota") {
  inputId <- .rsh_timeline_id(inputId, "inputId")
  items <- .rsh_timeline_items(c(list(...), .rsh_timeline_items(items)))
  tz <- .rsh_timeline_choice(tz, "tz", c("UTC", "GMT", OlsonNames()))
  variant <- .rsh_timeline_choice(variant, "variant", c("default", "minimal", "compact", "accent"))
  size <- .rsh_timeline_choice(size, "size", c("sm", "md", "lg"))
  order <- .rsh_timeline_choice(order, "order", .rsh_timeline_orders)
  markerStyle <- .rsh_timeline_choice(markerStyle, "markerStyle", .rsh_timeline_markers)
  lineStyle <- .rsh_timeline_choice(lineStyle, "lineStyle", c("solid", "dashed", "dotted"))
  .rsh_timeline_number(lineWidth, "lineWidth")
  .rsh_timeline_number(animationDuration, "animationDuration")
  flags <- list(accordion = accordion, showHeader = showHeader, showCount = showCount, showExpandAll = showExpandAll,
                showOrder = showOrder, showLine = showLine, bordered = bordered, animation = animation)
  for (name in names(flags)) .rsh_ui_flag(flags[[name]], name)
  if (!is.null(title)) title <- .rsh_ui_text(title, "title")
  if (!is.null(subtitle)) subtitle <- .rsh_ui_text(subtitle, "subtitle")
  if (!is.null(tooltip)) tooltip <- .rsh_ui_text(tooltip, "tooltip")
  emptyText <- .rsh_ui_text(emptyText, "emptyText")

  ids <- vapply(items, function(item) item$id, character(1))
  expand <- .rsh_timeline_expand(expand, ids)
  dates <- lapply(items, function(item) .rsh_timeline_date(item$date, tz, item$id))
  times <- vapply(dates, function(date) date$value, numeric(1))
  indices <- switch(order, asc = base::order(times, method = "radix"), desc = base::order(-times, method = "radix"),
                    none = seq_along(items))
  open <- .rsh_timeline_initial(items[indices], expand, accordion)
  rows <- lapply(seq_along(indices), function(i) {
    j <- indices[i]
    shiny::tagAppendAttributes(.rsh_timeline_item_tag(items[[j]], inputId, dates[[j]], open[i], i, markerStyle),
                               `data-original-position` = j)
  })

  tags <- shiny::tags
  count <- length(items)
  config <- c(list(order = order, expand = expand), flags[c("accordion", "showCount", "showExpandAll", "showOrder")])
  duration <- if (animation) animationDuration else 0
  tag <- tags$div(id = inputId, class = "racafe-timeline", title = tooltip, `data-duration` = duration,
    `data-config` = as.character(jsonlite::toJSON(config, auto_unbox = TRUE)),
    `data-variant` = variant, `data-size` = size, `data-marker-style` = markerStyle,
    `data-line` = tolower(as.character(showLine)), `data-bordered` = tolower(as.character(bordered)),
    style = .rsh_timeline_css(width = .rsh_timeline_length(width, "width"),
      height = .rsh_timeline_length(height, "height"),
      "max-height" = .rsh_timeline_length(maxHeight, "maxHeight", allow_auto = FALSE),
      "--rsh-tl-gap" = .rsh_timeline_length(gap, "gap", allow_auto = FALSE),
      "--rsh-tl-line-color" = .rsh_timeline_color(lineColor, "lineColor"),
      "--rsh-tl-line-width" = paste0(lineWidth, "px"), "--rsh-tl-line-style" = lineStyle,
      "--rsh-tl-duration" = paste0(duration, "ms")),
    if (showHeader) tags$div(class = "racafe-timeline-header",
      tags$div(class = "racafe-timeline-heading",
        tags$div(class = "racafe-timeline-title", hidden = if (is.null(title)) "hidden", title),
        tags$div(class = "racafe-timeline-subtitle", hidden = if (is.null(subtitle)) "hidden", subtitle),
        tags$div(class = "racafe-timeline-count", hidden = if (!showCount) "hidden",
          if (count == 1L) "1 evento registrado" else paste(count, "eventos registrados"))),
      tags$div(class = "racafe-timeline-controls",
        .rsh_timeline_control("expand", "Expandir todo", "\u21ca", FALSE),
        .rsh_timeline_control("order", "Invertir orden cronol\u00f3gico", "\u2193", showOrder && count > 0L), headerActions)),
    tags$div(class = "racafe-timeline-scroll",
      tags$ol(class = "racafe-timeline-list", hidden = if (!count) "hidden", rows),
      tags$div(class = "racafe-timeline-empty", hidden = if (count) "hidden", emptyText)))
  htmltools::attachDependencies(tag, .rsh_timeline_dependency())
}

# Actualización desde el servidor ----

#' Actualizar una cronología Racafé desde el servidor
#' @param session Sesión Shiny activa. En módulos use la sesión del módulo.
#' @param inputId ID local o ya asociado al namespace de la sesión.
#' @param items Lista de descriptores nuevos para "replace", "add" o "update". list() vacía la cronología
#'   con "replace". NULL deja los eventos como están cuando se omite action.
#' @param title,subtitle Texto nuevo. Omitir conserva el valor y pasar NULL lo elimina.
#' @param order,expand,accordion,showCount,showExpandAll,showOrder Propiedades de [racafeTimeline()].
#'   NULL conserva la propiedad. expand explícito aplica un nuevo estado y actualiza el valor inicial
#'   de futuros eventos. Las excepciones expanded individuales se aplican al inicializar eventos.
#'   expand permite cerrar desde el servidor un evento deshabilitado y abrirlo indicando su ID.
#' @param preserveState Conserva el estado abierto de los IDs existentes al reemplazar o modificar eventos.
#'   Los nodos de eventos no modificados se conservan. Los contenidos de eventos reemplazados se enlazan
#'   nuevamente con Shiny y toman los valores definidos en el nuevo descriptor.
#' @param action "replace" sustituye el conjunto, "add" agrega IDs nuevos, "remove" elimina IDs
#'   y "update" sustituye los descriptores de los IDs indicados en items. Si se omite y se pasa
#'   items, se usa "replace".
#' @param ids Vector de identificadores para "remove".
#' @param tz Zona horaria de los descriptores enviados. Use la misma que en la UI.
#' @return Invisiblemente, el resultado de enviar el mensaje al binding Shiny.
#' @examples
#' \dontrun{
#' updateRacafeTimeline(session, "historial", action = "add",
#'                     items = list(racafeTimelineItem("revision", "En revisión")))
#' updateRacafeTimeline(session, "historial", action = "remove", ids = "revision", subtitle = NULL)
#' }
#' @export
updateRacafeTimeline <- function(session = shiny::getDefaultReactiveDomain(), inputId, items = NULL, title = NULL,
                                 subtitle = NULL, order = NULL, expand = NULL, accordion = NULL, showCount = NULL,
                                 showExpandAll = NULL, showOrder = NULL, preserveState = TRUE, action = NULL,
                                 ids = NULL, tz = "America/Bogota") {
  if (is.null(session)) stop("Se requiere una sesi\u00f3n Shiny activa.", call. = FALSE)
  inputId <- .rsh_timeline_id(inputId, "inputId")
  prefix <- session$ns("")
  local_id <- if (nzchar(prefix) && startsWith(inputId, prefix)) substring(inputId, nchar(prefix) + 1L) else inputId
  full_id <- session$ns(local_id)
  .rsh_ui_flag(preserveState, "preserveState")
  flags <- Filter(Negate(is.null), list(accordion = accordion, showCount = showCount, showExpandAll = showExpandAll,
                                       showOrder = showOrder))
  for (name in names(flags)) .rsh_ui_flag(flags[[name]], name)
  message <- c(list(preserveState = preserveState), flags)
  if (!missing(title)) message$title <- list(value = if (!is.null(title)) .rsh_ui_text(title, "title"))
  if (!missing(subtitle)) message$subtitle <- list(value = if (!is.null(subtitle)) .rsh_ui_text(subtitle, "subtitle"))
  if (!is.null(order)) message$order <- .rsh_timeline_choice(order, "order", .rsh_timeline_orders)
  if (is.null(action) && !is.null(items)) action <- "replace"
  if (!is.null(action)) {
    message$action <- .rsh_timeline_choice(action, "action", c("replace", "add", "remove", "update"))
    if (action == "remove") {
      if (!is.null(items) || !is.character(ids) || !length(ids) || anyDuplicated(ids)) {
        stop("action = 'remove' requiere ids \u00fanicos y omite items.", call. = FALSE)
      }
      message$ids <- as.list(unname(vapply(ids, .rsh_timeline_id, character(1), name = "ids")))
    } else {
      if (is.null(items)) stop("items es obligatorio para action = '", action, "'.", call. = FALSE)
      items <- .rsh_timeline_items(items)
      message$ids <- lapply(items, function(item) item$id)
      tz <- .rsh_timeline_choice(tz, "tz", c("UTC", "GMT", OlsonNames()))
      tags <- lapply(items, function(item) {
        .rsh_timeline_item_tag(item, full_id, .rsh_timeline_date(item$date, tz, item$id))
      })
      rendered <- htmltools::renderTags(shiny::tagList(tags))
      message$content <- list(html = paste0(rendered$head, rendered$html),
                              deps = lapply(rendered$dependencies, shiny::createWebDependency))
    }
  }
  if (!is.null(ids) && !identical(action, "remove")) stop("ids requiere action = 'remove'.", call. = FALSE)
  if (!is.null(expand)) {
    known <- if (identical(action, "replace")) unlist(message$ids, use.names = FALSE)
    message$expand <- .rsh_timeline_expand(expand, if (identical(action, "replace")) as.character(known) else NULL)
  }
  invisible(session$sendInputMessage(local_id, message))
}
