# Extracted from test-shiny.R:155

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
lista <- ListaDesplegable("lista", choices = letters[1:3])
expect_match(as.character(lista), '&quot;liveSearch&quot;:true')
