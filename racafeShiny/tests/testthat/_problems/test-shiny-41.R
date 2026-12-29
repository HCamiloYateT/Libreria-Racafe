# Extracted from test-shiny.R:41

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
expect_equal(FormatoHOT("numero"),     "0,0")
expect_equal(FormatoHOT("porcentaje"), "0.0%")
