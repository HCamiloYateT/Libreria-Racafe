# Extracted from test-shiny.R:236

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
btn <- BotonDescarga(
    "descarga_1",
    icono = "file-excel",
    size = "md",
    color_fondo = "#112233",
    color_fuente = "#f5f5f5",
    color_hover = "#102030",
    title = "Descargar archivo"
  )
html <- as.character(btn)
expect_match(html, "racafe-btn-descarga--md")
expect_match(html, "racafe-btn")
expect_match(html, "--racafe-color-fondo:rgb\\(17,34,51\\)")
expect_match(html, "--racafe-color-fuente:rgb\\(245,245,245\\)")
expect_match(html, "--racafe-color-hover:rgb\\(16,32,48\\)")
expect_match(html, "title=\\\"Descargar archivo\\\"")
expect_no_match(html, "btn-default")
