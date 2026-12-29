# Extracted from test-shiny.R:196

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
femenino <- pick_opt(letters[1:12])
masculino <- pick_opt(letters[1:3], fem = FALSE)
expect_equal(femenino$selectedTextFormat, "count > 11")
expect_equal(femenino$countSelectedText, "Todas")
expect_equal(femenino$noneSelectedText, "Ninguna")
expect_equal(femenino$size, 10)
expect_equal(masculino$countSelectedText, "Todos")
expect_equal(masculino$noneSelectedText, "Ninguno")
expect_true(masculino$liveSearch)
