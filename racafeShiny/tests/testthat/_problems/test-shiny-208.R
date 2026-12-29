# Extracted from test-shiny.R:208

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
boton <- as.character(BotonEstado(
    "estado",
    "Activo",
    status = "danger",
    right = FALSE
  ))
expect_match(boton, "danger")
expect_match(boton, "right.*false")
