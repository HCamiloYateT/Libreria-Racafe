# Extracted from test-shiny.R:352

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "racafeShiny", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
library(testthat)
library(racafeShiny)

# test -------------------------------------------------------------------------
dia <- InputFecha("f_dia", tipo = "dia", value = as.Date("2026-04-23"))
mes <- InputFecha("f_mes", tipo = "mes", value = as.Date("2026-04-23"))
anio <- InputFecha("f_anio", tipo = "anio", value = as.Date("2026-04-23"))
dia_html <- as.character(dia)
mes_html <- as.character(mes)
anio_html <- as.character(anio)
expect_match(dia_html, "yyyy-MM-dd")
expect_match(mes_html, "yyyy-MM")
expect_match(anio_html, "yyyy")
expect_match(mes_html, "monthsShort")
expect_match(anio_html, "language=\\\"es\\\"|language:\\\"es\\\"|\\\"language\\\":\\\"es\\\"")
