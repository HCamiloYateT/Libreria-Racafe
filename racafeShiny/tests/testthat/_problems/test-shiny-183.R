# Extracted from test-shiny.R:183

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
multiple <- as.character(ListaDesplegable("lista", choices = letters[1:3]))
simple <- as.character(ListaDesplegable(
    "lista",
    choices = letters[1:3],
    multiple = FALSE
  ))
expect_match(multiple, 'style="width: 100%;"')
expect_match(multiple, '&quot;actionsBox&quot;:true')
expect_match(simple, '&quot;actionsBox&quot;:false')
