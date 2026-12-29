# Extracted from test-shiny.R:170

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
masculino <- as.character(ListaDesplegable("lista", choices = letters[1:3]))
femenino <- as.character(ListaDesplegable(
    "lista",
    choices = letters[1:3],
    fem = TRUE
  ))
expect_match(masculino, '&quot;selectedTextFormat&quot;:&quot;count &gt; 2&quot;')
expect_match(masculino, '&quot;countSelectedText&quot;:&quot;Todos&quot;')
expect_match(masculino, '&quot;noneSelectedText&quot;:&quot;Ninguno&quot;')
expect_match(femenino, '&quot;countSelectedText&quot;:&quot;Todas&quot;')
expect_match(femenino, '&quot;noneSelectedText&quot;:&quot;Ninguna&quot;')
