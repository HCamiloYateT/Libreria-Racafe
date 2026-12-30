# Secciones informativas y listas colapsables ----

#' Formato de un valor informativo
#' @param value Vector de valores. Los valores múltiples se muestran en líneas independientes.
#' @param type Formato de presentación. Los porcentajes se expresan como proporciones, por ejemplo 0.25 para 25%.
#' @param digits Número de decimales. NULL usa cero para enteros, dos para moneda y un decimal para porcentajes.
#' @param currency Código de moneda opcional.
#' @param symbol Símbolo monetario.
#' @return Contenido HTML de Shiny.
#' @export
racafeDetailValue <- function(value, type = c("text", "date", "number", "currency", "percent"),
                              digits = NULL, currency = NULL, symbol = "$") {
  type <- match.arg(type)
  if (!is.null(digits) && (!is.numeric(digits) || length(digits) != 1L || is.na(digits) ||
      !digits %in% 0:15)) stop("digits debe ser un entero entre 0 y 15.", call. = FALSE)
  if (!length(value) || (is.atomic(value) && all(is.na(value)))) return(.rsh_detail_value(value))
  if (!is.null(currency)) currency <- toupper(.rsh_ui_text(currency, "currency"))
  if (type == "currency") symbol <- .rsh_ui_text(symbol, "symbol")
  if (type == "date" && !inherits(value, c("Date", "POSIXt"))) {
    stop("Para type = 'date', use valores Date o POSIXt.", call. = FALSE)
  }
  if (type %in% c("number", "currency", "percent") && !is.numeric(value)) {
    stop("Este formato requiere valores num\u00e9ricos.", call. = FALSE)
  }
  .rsh_detail_value(value, type, digits, currency, symbol)
}

.rsh_detail_value <- function(value, type = NULL, digits = NULL, currency = NULL, symbol = "$", empty = "NO DISPONIBLE") {
  if (inherits(value, c("shiny.tag", "shiny.tag.list", "html", "shiny.tag.function"))) return(value)
  if (!length(value)) return(empty)
  if (is.null(type)) {
    type <- if (inherits(value, c("Date", "POSIXt"))) "date" else if (is.numeric(value)) "number" else "text"
  }
  valores <- switch(type,
    text = toupper(trimws(as.character(value))),
    date = format(value, "%d/%m/%Y", tz = "America/Bogota"),
    {
      if (type == "percent") value <- 100 * value
      precision <- if (!is.null(digits)) digits else switch(type, currency = 2L, percent = 1L,
        if (all(value[is.finite(value)] == trunc(value[is.finite(value)]))) 0L else 2L)
      texto <- rep(NA_character_, length(value))
      ok <- is.finite(value)
      texto[ok] <- formatC(value[ok], format = "f", digits = precision, big.mark = ".", decimal.mark = ",")
      if (type == "currency") texto[ok] <- paste0(symbol, texto[ok], if (!is.null(currency)) paste0(" ", currency))
      if (type == "percent") texto[ok] <- paste0(texto[ok], "%")
      texto
    })
  valores[is.na(valores) | valores %in% c("", "\u2014", "SIN INFORMACI\u00d3N", "NO DISPONIBLE")] <- empty
  if (length(valores) == 1L) return(valores)
  shiny::tags$span(class = "rsh-detail-values", lapply(valores, shiny::tags$span))
}

#' Secciones compactas de datos por dimensión
#' @param sections Lista nombrada de secciones. Cada sección es una lista nombrada de atributos.
#' @param icons Iconos Font Awesome por sección, en el mismo orden o con los nombres de las secciones.
#' @return Contenedor HTML adaptable. Requiere racafeForms.
#' @details Admite vectores, fechas, números y etiquetas Shiny como valores. Use racafeDetailValue()
#'   para indicar precisión, porcentaje o moneda.
#' @export
racafeDetailColumns <- function(sections, icons = NULL) {
  if (!requireNamespace("racafeForms", quietly = TRUE)) stop("Se requiere racafeForms.", call. = FALSE)
  if (!is.list(sections) || (length(sections) && is.null(names(sections)))) {
    stop("sections debe ser una lista nombrada.", call. = FALSE)
  }
  if (!is.null(names(icons))) icons <- icons[names(sections)]
  if (!is.null(icons) && length(icons) != length(sections)) stop("Indique un icono por secci\u00f3n.", call. = FALSE)
  columnas <- lapply(seq_along(sections), function(i) {
    atributos <- sections[[i]]
    if (!is.list(atributos) || (length(atributos) && is.null(names(atributos)))) {
      stop("Cada secci\u00f3n debe ser una lista nombrada.", call. = FALSE)
    }
    icono <- if (!is.null(icons) && !is.na(icons[[i]]) && nzchar(icons[[i]])) shiny::icon(icons[[i]])
    titulo <- shiny::tagList(icono, names(sections)[i])
    filas <- lapply(seq_along(atributos), function(j) {
      racafeForms::racafeInfoItem(names(atributos)[j], .rsh_detail_value(atributos[[j]]), empty = "NO DISPONIBLE")
    })
    racafeForms::racafeDetailSection(titulo, racafeForms::racafeInfoGrid(filas, columns = 1L))
  })
  tag <- shiny::tags$div(class = "rsh-detail-columns", columnas)
  htmltools::attachDependencies(tag, .rsh_ui_dependency())
}

#' Elemento de una lista colapsable corporativa
#' @param id Identificador estable y único dentro de la lista. Se combina con el ID del contenedor.
#' @param title Título principal.
#' @param ... Contenido expandido, incluidos componentes Shiny.
#' @param subtitle,description Textos secundarios.
#' @param marker Número o identificador del marcador. Por defecto usa la posición visual.
#' @param color Color CSS reconocido por R. Por defecto se deriva de color_key.
#' @param color_key Clave de entidad para compartir el color entre listas.
#' @param metrics Lista nombrada de indicadores. Acepta números, texto y componentes Shiny informativos.
#' @param steps Etapas para racafeStepper(), solo en listas de procesos.
#' @param connections Conexiones opcionales para racafeStepper().
#' @return Elemento listo para racafeItemList(), racafeCompositionList() o racafeProcessList().
#' @export
racafeCollapsibleListItem <- function(id, title, ..., subtitle = NULL, description = NULL, marker = NULL,
                                      color = NULL, color_key = id, metrics = NULL, steps = NULL,
                                      connections = NULL) {
  id <- .rsh_ui_text(id, "id")
  if (grepl("[[:space:][:cntrl:]]", id)) stop("id no admite espacios ni controles.", call. = FALSE)
  title <- .rsh_ui_text(title, "title")
  if (length(metrics) && (is.null(names(metrics)) || any(!nzchar(names(metrics))) || anyDuplicated(names(metrics)))) {
    stop("Los indicadores requieren nombres \u00fanicos.", call. = FALSE)
  }
  color_key <- .rsh_ui_text(as.character(color_key), "color_key")
  structure(list(id = id, title = title, subtitle = subtitle, description = description, marker = marker,
                 color = color, color_key = color_key, metrics = metrics, steps = steps, connections = connections,
                 content = shiny::tagList(...)), class = "rsh_collapsible_list_item")
}

.rsh_item_list_metrics <- function(metrics, labels) {
  lapply(labels, function(label) {
    shiny::tags$span(class = "rsh-item-metric",
      shiny::tags$strong(.rsh_detail_value(as.list(metrics)[[label]], empty = "\u2014")),
      shiny::tags$small(label))
  })
}

#' Lista horizontal de elementos colapsables
#' @param id ID único de la lista, con namespace en módulos Shiny.
#' @param items Lista de objetos racafeCollapsibleListItem().
#' @param title,subtitle Encabezado de lista.
#' @param download Botón Shiny de descarga opcional, asociado a un downloadHandler provisto por la aplicación.
#' @param totals Indicadores nombrados para la fila final. NULL omite los totales en la lista base.
#' @param total_title,total_subtitle Textos de la fila final.
#' @return Contenedor HTML para Shiny.
#' @export
racafeItemList <- function(id, items, title, subtitle = NULL, download = NULL, totals = NULL,
                           total_title = "Total", total_subtitle = NULL) {
  .rsh_item_list(id, items, title, subtitle, download, totals, total_title, total_subtitle)
}

#' Lista de composición con barras de participación
#' @inheritParams racafeItemList
#' @param weights Cantidades que componen el total, en el mismo orden que items.
#' @param percent_digits Número de decimales de la participación.
#' @param overview_title Título opcional para la barra segmentada, que permite abrir las tarjetas.
#' @details Calcula la participación cuando todas las cantidades son finitas, no negativas y el total es positivo.
#'   Por defecto suma los indicadores numéricos completos. Puede proporcionar totales explícitos.
#' @return Contenedor HTML para Shiny.
#' @export
racafeCompositionList <- function(id, items, weights, title, subtitle = NULL, download = NULL, totals = NULL,
                                  total_title = "Total", total_subtitle = NULL, percent_digits = 1L,
                                  overview_title = NULL) {
  if (!is.numeric(weights) || length(weights) != length(items) || any(weights < 0, na.rm = TRUE)) {
    stop("weights requiere una cantidad no negativa por elemento.", call. = FALSE)
  }
  if (is.null(totals) && length(items)) {
    medidas <- unique(unlist(lapply(items, function(item) names(item$metrics))))
    totals <- stats::setNames(lapply(medidas, function(label) {
      valores <- lapply(items, function(item) as.list(item$metrics)[[label]])
      completo <- vapply(valores, function(x) is.numeric(x) && length(x) == 1L && is.finite(x), logical(1))
      if (all(completo)) sum(unlist(valores)) else NA_real_
    }), medidas)
  }
  total <- sum(weights)
  participacion <- if (is.finite(total) && total > 0) weights / total else rep(NA_real_, length(items))
  .rsh_item_list(id, items, title, subtitle, download, totals, total_title, total_subtitle,
                 variant = "composition", shares = participacion, percent_digits = percent_digits,
                 overview_title = overview_title)
}

#' Lista de procesos con un stepper por elemento
#' @inheritParams racafeItemList
#' @return Contenedor HTML para Shiny.
#' @export
racafeProcessList <- function(id, items, title, subtitle = NULL, download = NULL, totals = NULL,
                              total_title = "Total", total_subtitle = NULL) {
  .rsh_item_list(id, items, title, subtitle, download, totals, total_title, total_subtitle, variant = "process")
}

.rsh_item_list <- function(id, items, title, subtitle, download, totals, total_title, total_subtitle,
                           variant = "base", shares = NULL, percent_digits = 1L, overview_title = NULL) {
  id <- .rsh_ui_text(id, "id")
  if (grepl("[[:space:][:cntrl:]]", id)) stop("id no admite espacios ni controles.", call. = FALSE)
  if (!is.list(items) || !all(vapply(items, inherits, logical(1), "rsh_collapsible_list_item"))) {
    stop("items debe contener elementos de racafeCollapsibleListItem().", call. = FALSE)
  }
  ids <- vapply(items, function(item) item$id, character(1))
  if (anyDuplicated(ids)) stop("Los IDs de los elementos deben ser \u00fanicos.", call. = FALSE)
  labels <- unique(c(unlist(lapply(items, function(item) names(item$metrics))), names(totals)))
  tags <- shiny::tags
  resumen <- function(main, subtitle, description = NULL) {
    tags$span(class = "rsh-item-copy", tags$strong(main),
              if (!is.null(subtitle)) tags$span(class = "rsh-item-subtitle", subtitle),
              if (!is.null(description)) tags$small(class = "rsh-item-description", description))
  }
  barra <- function(share, title, total = FALSE) {
    tags$span(class = "rsh-item-share",
      tags$strong(if (is.finite(share)) racafeDetailValue(share, "percent", if (total) 0L else percent_digits) else "\u2014"),
      if (!total && is.finite(share)) tags$progress(value = share, max = 1, `aria-label` = paste("Participaci\u00f3n", title)))
  }
  medidas <- function(metrics, participation = NULL) {
    if (!length(labels) && is.null(participation)) return(NULL)
    tags$span(class = "rsh-item-metrics", style = paste0("--rsh-item-columns:", length(labels) + as.integer(!is.null(participation))),
              .rsh_item_list_metrics(metrics, labels), participation)
  }
  palette <- c("#DA291C", "#64748B", "#9B2226", "#315A70", "#7A4555", "#40574D")
  colors <- vapply(items, function(item) {
    clave <- utf8ToInt(enc2utf8(item$color_key))
    numero <- suppressWarnings(as.integer(item$color_key))
    indice <- if (!is.na(numero) && grepl("^[0-9]+$", item$color_key)) numero - 1 else {
      sum(as.double(clave) * seq_along(clave))
    }
    color <- if (!is.null(item$color)) item$color else palette[indice %% length(palette) + 1L]
    rgba <- grDevices::col2rgb(color)
    grDevices::rgb(rgba[1L], rgba[2L], rgba[3L], maxColorValue = 255)
  }, character(1))
  row_ids <- paste0(id, "_item_", ids)
  elementos <- lapply(seq_along(items), function(i) {
    item <- items[[i]]
    row_id <- row_ids[i]
    marker <- if (is.null(item$marker)) as.character(i) else .rsh_ui_text(as.character(item$marker), "marker")
    if (grepl("^[0-9]$", marker)) marker <- paste0("0", marker)
    proceso <- if (variant == "process" && !is.null(item$steps)) {
      racafeStepper(paste0(row_id, "_steps"), item$steps, selectable = FALSE, connections = item$connections)
    }
    cabecera <- tags$span(class = "rsh-item-row",
      tags$span(class = "rsh-item-number", marker), resumen(item$title, item$subtitle, item$description),
      if (variant == "process") tags$span(class = "rsh-item-process", proceso),
      medidas(item$metrics, if (!is.null(shares)) barra(shares[[i]], item$title)))
    racafeCollapsible(row_id, item$title, open = FALSE, item$content, color = colors[i],
                      class = "rsh-item-card", header = cabecera)
  })
  total <- if (!is.null(totals) || (length(items) && !is.null(shares))) tags$div(class = "rsh-item-row rsh-item-total",
    tags$span(), resumen(total_title, total_subtitle),
    if (variant == "process") tags$span(class = "rsh-item-process"),
    medidas(totals, if (!is.null(shares)) barra(if (all(is.finite(shares))) 1 else NA_real_, total_title, total = TRUE)))
  summary <- if (!is.null(overview_title) && length(items)) {
    segmentos <- which(is.finite(shares) & shares > 0)
    tags$div(class = "rsh-item-overview",
      tags$h3(overview_title),
      if (length(segmentos)) tags$div(class = "rsh-item-segments", lapply(segmentos, function(i) {
        porcentaje <- racafeDetailValue(shares[[i]], "percent", percent_digits)
        ayuda <- paste(items[[i]]$title, porcentaje)
        tags$button(type = "button", title = ayuda, `aria-label` = ayuda, `data-rsh-item-segment` = "",
          `aria-controls` = row_ids[i], `aria-expanded` = "false",
          style = paste0("--rsh-segment-color:", colors[i], ";--rsh-segment-weight:", shares[i]),
          if (shares[i] >= .08) porcentaje)
      })) else tags$small("Participaci\u00f3n no disponible"),
      tags$ul(class = "rsh-item-legend", lapply(seq_along(items), function(i) {
        tags$li(style = paste0("--rsh-segment-color:", colors[i]), toupper(items[[i]]$title))
      })))
  }
  tag <- tags$section(id = id, class = paste("rsh-item-list", paste0("rsh-item-list--", variant)), summary,
    tags$div(class = "rsh-item-toolbar",
      tags$div(tags$h3(title), if (!is.null(subtitle)) tags$small(subtitle)),
      tags$div(class = "rsh-item-actions", download,
        if (length(elementos)) tags$button(type = "button", class = "rsh-item-toggle",
          `data-rsh-item-toggle` = "", `aria-controls` = paste0(id, "_items"), "Expandir todo"))),
    tags$div(id = paste0(id, "_items"), class = "rsh-item-cards", elementos), total)
  htmltools::attachDependencies(tag, .rsh_ui_dependency())
}
