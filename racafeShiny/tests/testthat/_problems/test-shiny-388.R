# Extracted from test-shiny.R:388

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
