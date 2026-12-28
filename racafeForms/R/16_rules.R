# Reglas reutilizables de validación ----

#' Reglas para documento, correo y celular
#'
#' Se usan en `rules` de racafeFormValidation o se llaman directamente al validar un archivo.
#' @param type_field Campo que contiene el tipo de documento: NIT, CC, CE o PASAPORTE.
#' @param international Aceptar números de otros países que incluyan su indicativo, como +1.
#' @return Función `function(value, values)` que devuelve TRUE o el mensaje para el usuario.
#' @details racafeRuleDocument acepta puntos y espacios; si el NIT trae dígito de verificación
#'   después de un guion, lo comprueba. racafeRulePhone acepta un valor vacío: la obligatoriedad
#'   se declara en el campo. Las reglas validan el formato, no la existencia del dato.
#' @examples
#' rules <- list(numero = racafeRuleDocument("tipo"), correo = racafeRuleEmail(),
#'               celular = racafeRulePhone())
#' rules$numero("900123456-8", list(tipo = "NIT"))
#' rules$correo("a@b..com")
#' @name racafeRules
NULL

#' @rdname racafeRules
#' @export
racafeRuleDocument <- function(type_field = "tipo_documento") {
  .rf_scalar(type_field, "type_field")
  function(value, values) {
    type <- as.character(values[[type_field]] %||% "")[1L]
    number <- toupper(gsub("[[:space:].,]", "", as.character(value)))
    digit <- if (identical(type, "NIT") && grepl("^[0-9]+-[0-9]$", number)) sub("^.*-", "", number)
    if (!is.null(digit)) number <- sub("-.$", "", number)
    # Las cédulas de diez cifras empiezan por 1; el NIT de una persona natural es su cédula.
    types <- list(
      NIT = c("^([1-9][0-9]{5,8}|1[0-9]{9})$", "NIT no v\u00e1lido"),
      CC = c("^([1-9][0-9]{4,7}|1[0-9]{9})$", "C\u00e9dula no v\u00e1lida"),
      CE = c("^[1-9][0-9]{4,9}$", "C\u00e9dula de extranjer\u00eda no v\u00e1lida"),
      PASAPORTE = c("^(?=.*[0-9])[A-Z0-9]{5,15}$", "Pasaporte no v\u00e1lido"))
    if (!type %in% names(types)) return("Tipo de documento no v\u00e1lido")
    if (!grepl(types[[type]][1L], number, perl = TRUE)) return(types[[type]][2L])
    if (!is.null(digit) && digit != racafeCore::DigitoVerificacion(number)) {
      return("D\u00edgito de verificaci\u00f3n incorrecto")
    }
    TRUE
  }
}

#' @rdname racafeRules
#' @export
racafeRuleEmail <- function() {
  function(value, values = NULL) if (racafeCore::EsEmail(value)) TRUE else "Correo no v\u00e1lido"
}

#' @rdname racafeRules
#' @export
racafeRulePhone <- function(international = TRUE) {
  .rf_flag(international, "international")
  function(value, values = NULL) {
    if (.rf_empty_value(value) || racafeCore::EsNumTelefono(value)) return(TRUE)
    number <- gsub("[[:space:]().-]", "", value)
    if (international && grepl("^\\+(?!57)[1-9][0-9]{7,14}$", number, perl = TRUE)) return(TRUE)
    "Celular no v\u00e1lido"
  }
}
