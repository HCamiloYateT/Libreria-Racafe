# ============================================================
# Seccion 04 — Texto y validacion
# Limpieza, normalizacion, validadores y helpers de cadenas
# ============================================================


# ---- Limpieza de texto ----

#' Normalizar nombres: espacios multiples y mayusculas
#'
#' Elimina espacios al inicio, fin y repetidos internos,
#' luego convierte a mayusculas.
#'
#' @param s Vector de caracteres.
#' @return Vector de caracteres normalizado.
#' @export
#' @examples
#' LimpiarNombres("  Camilo    Yate  ")
LimpiarNombres <- function(s) {
  s <- trimws(s)
  s <- gsub("\\s+", " ", s)
  toupper(s)
}


#' Limpiar caracteres no deseados de un texto
#'
#' Aplica en un unico pass las transformaciones seleccionadas
#' usando stringi para soporte Unicode completo.
#'
#' @param x Vector de caracteres.
#' @param rem_espacios Logico. Eliminar todos los espacios.
#' @param rem_numeros Logico. Eliminar digitos.
#' @param rem_caresp Logico. Eliminar caracteres especiales (no alfanumericos).
#' @param rem_acentos Logico. Remover acentos y diacriticos.
#' @return Vector de caracteres limpio.
#' @export
#' @examples
#' LimpiarCadena("!Hola, mundo 123!")
#' LimpiarCadena("  texto  con  espacios  ", rem_espacios = TRUE)
LimpiarCadena <- function(
    x,
    rem_espacios = FALSE,
    rem_numeros  = TRUE,
    rem_caresp   = TRUE,
    rem_acentos  = TRUE) {

  if (rem_acentos) {
    x <- stringi::stri_trans_general(x, "Latin-ASCII")
  }

  patron <- character(0)
  if (rem_numeros)  patron <- c(patron, "\\d")
  if (rem_caresp)   patron <- c(patron, "[^a-zA-Z0-9\\s]")
  if (rem_espacios) patron <- c(patron, "\\s")

  if (length(patron) > 0) {
    patron_unido <- paste(patron, collapse = "|")
    x <- gsub(patron_unido, "", x, perl = TRUE)
  }

  trimws(gsub("\\s+", " ", x))
}


#' Unir cadenas omitiendo NAs
#'
#' @param ... Vectores de caracteres a unir.
#' @param sep Separador entre elementos.
#' @param collapse Separador para colapsar el resultado final. `NULL` no colapsa.
#' @param na.rm Logico. Si `TRUE`, ignora valores `NA`.
#' @return Cadena unida.
#' @export
#' @examples
#' UnirCadenas("Hola", NA, "Mundo", sep = "-", na.rm = TRUE)
#' UnirCadenas("A", "B", "C", sep = "_")
UnirCadenas <- function(..., sep = " ", collapse = NULL, na.rm = FALSE) {
  partes <- list(...)

  if (na.rm) {
    partes <- lapply(partes, function(x) {
      x[is.na(x)] <- ""
      x
    })
  }

  resultado <- do.call(paste, c(partes, sep = sep))

  if (!is.null(collapse)) {
    resultado <- paste(resultado, collapse = collapse)
  }

  resultado
}


#' Valores unicos ordenados de un vector
#'
#' @param x Vector de cualquier tipo.
#' @return Vector con valores unicos en orden ascendente.
#' @export
#' @examples
#' Unicos(c("b", "a", "a", "c"))
Unicos <- function(x) {
  sort(unique(x))
}


# ---- Validadores ----

#' Verificar si un valor es vacio (NULL, NA o cadena vacia)
#'
#' Vectorizado: aplica la verificacion a cada elemento.
#'
#' @param x Valor o vector a verificar.
#' @return Vector logico.
#' @export
#' @examples
#' EsVacio("")
#' EsVacio(NA)
#' EsVacio(NULL)
#' EsVacio(c("texto", "", NA, "otro"))
EsVacio <- function(x) {
  if (is.null(x)) return(TRUE)
  is.na(x) | (is.character(x) & nchar(trimws(x)) == 0)
}


#' Verificar si una cadena representa un entero positivo
#'
#' @param s Cadena de caracteres.
#' @return Logico. `TRUE` si la cadena es un entero positivo (>0).
#' @export
#' @examples
#' EsEnteroPositivo("123")
#' EsEnteroPositivo("0")
#' EsEnteroPositivo("-5")
#' EsEnteroPositivo("abc")
EsEnteroPositivo <- function(s) {
  if (length(s) != 1L || isTRUE(EsVacio(s))) return(FALSE)
  grepl("^[1-9][0-9]*$", trimws(s))
}


#' Verificar si una cadena representa un numero positivo
#'
#' Los valores `NA` y cadenas vacias retornan `FALSE`.
#'
#' @param cadena Cadena de caracteres.
#' @return Logico.
#' @export
#' @examples
#' EsNumero("12.3")
#' EsNumero("")
#' EsNumero(NA)
#' EsNumero("-5.2")
EsNumero <- function(cadena) {
  if (is.na(cadena) || nchar(trimws(cadena)) == 0) return(FALSE)
  grepl("^\\d+(\\.\\d+)?$", trimws(cadena))
}


#' Validar formato de numero telefonico colombiano
#'
#' Acepta celulares de 10 digitos que inicien con 3, con o sin el indicativo 57 y con separadores.
#'
#' @param tel Cadena con el numero telefonico.
#' @return Logico.
#' @export
#' @examples
#' EsNumTelefono("3123456789")
#' EsNumTelefono("1234567890")
EsNumTelefono <- function(tel) {
  if (EsVacio(tel)) return(FALSE)
  # Solo se retiran separadores: una letra dentro del numero lo invalida
  grepl("^(\\+?57)?3[0-9]{9}$", gsub("[[:space:]().-]", "", tel))
}


#' Validar formato de correo electronico
#'
#' @param email Cadena con la direccion de correo.
#' @return Logico.
#' @export
#' @examples
#' EsEmail("usuario@racafe.com")
#' EsEmail("invalido@")
#' EsEmail("sin_arroba.com")
EsEmail <- function(email) {
  if (EsVacio(email)) return(FALSE)
  # Sin puntos seguidos ni al borde, y sin guiones al borde de cada parte del dominio
  usuario <- "[A-Za-z0-9_%+'-]+(\\.[A-Za-z0-9_%+'-]+)*"
  dominio <- "([A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?\\.)+[A-Za-z]{2,}"
  grepl(paste0("^", usuario, "@", dominio, "$"), trimws(email), perl = TRUE)
}


#' Digito de verificacion de un NIT
#'
#' Calcula el digito segun el modulo 11 de la DIAN.
#'
#' @param nit Vector con NIT de hasta 15 cifras, sin puntos ni digito de verificacion.
#' @return Vector de texto con el digito; NA si el NIT no es valido.
#' @export
#' @examples
#' DigitoVerificacion("800197268")
DigitoVerificacion <- function(nit) {
  pesos <- c(3, 7, 13, 17, 19, 23, 29, 37, 41, 43, 47, 53, 59, 67, 71)
  if (is.numeric(nit)) nit <- format(nit, scientific = FALSE, digits = 15, trim = TRUE)
  vapply(as.character(nit), function(x) {
    if (!grepl("^[0-9]{1,15}$", x)) return(NA_character_)
    cifras <- rev(as.numeric(strsplit(x, "")[[1]]))
    residuo <- sum(cifras * pesos[seq_along(cifras)]) %% 11
    as.character(if (residuo > 1) 11 - residuo else residuo)
  }, character(1), USE.NAMES = FALSE)
}


#' Buscar una cadena dentro de archivos en una ruta
#'
#' Ejecuta `grep` de forma recursiva y devuelve coincidencias con numero de linea.
#'
#' @param cadena Cadena a buscar.
#' @param ruta Ruta base donde se realizara la busqueda.
#' @param patron_archivo Patron de archivos a incluir (por defecto `"*.R"`).
#' @return Vector de caracteres con resultados de `grep`.
#' @export
#' @examples
#' \dontrun{
#' buscar_cadena("TopAbsoluto", ".", "*.R")
#' }
buscar_cadena <- function(cadena, ruta, patron_archivo = "*.R") {
  resultado <- system2(
    command = "grep",
    args = c(
      "-RIn",
      paste0('--include="', patron_archivo, '"'),
      shQuote(cadena),
      shQuote(ruta)
    ),
    stdout = TRUE,
    stderr = TRUE
  )

  return(resultado)
}
