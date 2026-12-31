# Resumen horizontal por etapas ----
.rsh_stepper_steps <- function(steps) {
  if (!is.data.frame(steps) || !all(c("id", "title") %in% names(steps))) {
    stop("steps debe ser un data.frame con columnas id y title.", call. = FALSE)
  }
  statuses <- c("completed", "current", "pending", "rejected", "cancelled")
  palette <- c(primary = "#007bff", secondary = "#6c757d", success = "#28a745", danger = "#dc3545",
               warning = "#ffc107", info = "#17a2b8", light = "#f8f9fa", dark = "#343a40")
  required <- c("id", "title")
  optional <- c("status", "description", "icon", "color", "tooltip")
  for (name in intersect(c(required, optional), names(steps))) {
    if (!is.character(steps[[name]]) || !is.null(dim(steps[[name]]))) {
      stop("steps$", name, " debe ser un vector de texto.", call. = FALSE)
    }
    if (name %in% required && any(is.na(steps[[name]]) | !nzchar(trimws(steps[[name]])))) {
      stop("steps$", name, " no admite valores vac\u00edos.", call. = FALSE)
    }
  }
  if (anyDuplicated(steps$id)) stop("steps$id debe contener identificadores \u00fanicos.", call. = FALSE)
  if (!"status" %in% names(steps)) steps$status <- rep("pending", nrow(steps))
  steps$status[is.na(steps$status)] <- "pending"
  if (any(!steps$status %in% statuses) || sum(steps$status == "current") > 1L) {
    stop("steps$status admite completed, current, pending, rejected y cancelled, con una sola etapa actual.",
         call. = FALSE)
  }
  # Los colores semánticos siguen el tema. Los demás se normalizan a CSS.
  if ("color" %in% names(steps)) {
    steps$color <- vapply(steps$color, function(color) {
      if (is.na(color) || !nzchar(color)) return(NA_character_)
      if (color %in% names(palette)) return(sprintf("var(--bs-%s, var(--%s, %s))", color, color, palette[[color]]))
      if (grepl("^#([[:xdigit:]]{3,4}|[[:xdigit:]]{6}|[[:xdigit:]]{8})$", color)) return(color)
      if (grepl("^[[:alpha:]][[:alnum:]]*$", color)) {
        rgb <- tryCatch(grDevices::col2rgb(color), error = function(e) NULL)
        if (!is.null(rgb)) return(grDevices::rgb(rgb[1L], rgb[2L], rgb[3L], maxColorValue = 255))
      }
      stop("steps$color contiene un color inv\u00e1lido: ", color, ".", call. = FALSE)
    }, character(1))
  }
  columns <- intersect(c(required, optional), names(steps))
  lapply(seq_len(nrow(steps)), function(i) {
    row <- lapply(steps[columns], function(column) unname(column[[i]]))
    Filter(function(value) !is.na(value), row)
  })
}

.rsh_stepper_connections <- function(connections) {
  campos <- c("from", "to", "title", "value", "description", "target", "unit", "status", "color", "style", "tooltip")
  if (!is.data.frame(connections) || !all(c("from", "to") %in% names(connections))) {
    stop("connections debe tener columnas from y to.", call. = FALSE)
  }
  conexiones <- connections[intersect(campos, names(connections))]
  if (anyNA(conexiones[c("from", "to")]) || anyDuplicated(conexiones[c("from", "to")])) {
    stop("Cada conexi\u00f3n requiere un par de etapas \u00fanico.", call. = FALSE)
  }
  if (any(!vapply(conexiones, is.character, logical(1))) ||
      any(!is.na(conexiones$style) & !conexiones$style %in% c("solid", "dashed"))) {
    stop("Las propiedades de conexi\u00f3n deben ser texto y style admite solid o dashed.", call. = FALSE)
  }
  if ("color" %in% names(conexiones)) {
    colores <- .rsh_stepper_steps(data.frame(id = as.character(seq_len(nrow(conexiones))),
                                           title = rep("Conexi\u00f3n", nrow(conexiones)), color = conexiones$color))
    conexiones$color <- vapply(colores, function(x) if (is.null(x$color)) NA_character_ else x$color, character(1))
  }
  lapply(seq_len(nrow(conexiones)), function(i) Filter(function(x) !is.na(x), as.list(conexiones[i, ])))
}

.rsh_stepper_options <- function(steps, selected, select_set, selectable, showProgress, showPercent) {
  options <- Filter(Negate(is.null), list(selectable = selectable, showProgress = showProgress,
                                         showPercent = showPercent))
  for (name in names(options)) .rsh_ui_flag(options[[name]], name)
  if (!is.null(steps)) options$steps <- .rsh_stepper_steps(steps)
  if (select_set) {
    if (!is.null(selected)) {
      selected <- .rsh_ui_text(selected, "selected")
      if (!is.null(steps) && !selected %in% steps$id) stop("selected debe identificar una etapa.", call. = FALSE)
    }
    options["selected"] <- list(selected)
  }
  options
}

racafeStepper <- function(inputId, steps, selected = NULL, selectable = TRUE, showProgress = FALSE,
                          showPercent = FALSE, connections = NULL) {
  inputId <- .rsh_ui_text(inputId, "inputId")
  if (grepl("[[:space:][:cntrl:]]", inputId)) {
    stop("inputId no admite espacios ni caracteres de control.", call. = FALSE)
  }
  if (is.null(steps)) stop("steps debe ser un data.frame con columnas id y title.", call. = FALSE)
  flags <- list(selectable = selectable, showProgress = showProgress, showPercent = showPercent)
  for (name in names(flags)) .rsh_ui_flag(flags[[name]], name)
  options <- .rsh_stepper_options(steps, selected, TRUE, selectable, showProgress, showPercent)
  if (!is.null(connections)) options$connections <- .rsh_stepper_connections(connections)
  tags <- shiny::tags
  tag <- tags$div(id = inputId, class = "rsh-stepper",
    `data-stepper` = as.character(jsonlite::toJSON(options, auto_unbox = TRUE, null = "null")),
    tags$div(class = "rsh-stepper-scroll", tags$ol(class = "rsh-stepper-list", `aria-label` = "Etapas del proceso")),
    tags$div(class = "rsh-stepper-progress", hidden = "hidden",
      tags$progress(max = 100, value = 0, `aria-label` = "Avance del proceso"),
      tags$span(class = "rsh-stepper-percent")))
  htmltools::attachDependencies(tag, .rsh_ui_dependency())
}

updateRacafeStepper <- function(session = shiny::getDefaultReactiveDomain(), inputId, steps = NULL, selected = NULL,
                                 selectable = NULL, showProgress = NULL, showPercent = NULL, connections = NULL) {
  if (is.null(session)) stop("Se requiere una sesi\u00f3n Shiny activa.", call. = FALSE)
  inputId <- .rsh_ui_text(inputId, "inputId")
  options <- .rsh_stepper_options(steps, selected, !missing(selected), selectable, showProgress, showPercent)
  if (!missing(connections)) options["connections"] <- list(if (!is.null(connections)) .rsh_stepper_connections(connections))
  if (!length(options)) return(invisible(NULL))
  prefix <- session$ns("")
  if (nzchar(prefix) && startsWith(inputId, prefix)) inputId <- substring(inputId, nchar(prefix) + 1L)
  invisible(session$sendInputMessage(inputId, options))
}
