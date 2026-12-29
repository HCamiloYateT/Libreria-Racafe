# Extracted from test-shiny.R:394

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
modal <- NULL
session <- list(
    sendModal = function(type, message) {
      modal <<- list(type = type, message = message)
    }
  )
expect_no_warning(mostrarModal("Contenido", tamano = "aviso", session = session))
expect_equal(modal$type, "show")
expect_match(modal$message$html, "class=\"modal aviso")
expect_warning(
    mostrarModal("Contenido", tamano = "tamano_invalido", session = session),
    "Clase 'tamano_invalido' no reconocida"
  )
expect_match(modal$message$html, "class=\"modal subventana3")
