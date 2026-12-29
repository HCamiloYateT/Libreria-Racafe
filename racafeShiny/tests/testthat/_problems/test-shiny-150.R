# Extracted from test-shiny.R:150

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
lista <- ListaDesplegable("lista", choices = letters[1:3], size = 10)
expect_match(as.character(lista), '&quot;size&quot;:10')
