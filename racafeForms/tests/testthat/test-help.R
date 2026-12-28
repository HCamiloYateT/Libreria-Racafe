# Ayudas contextuales ----
test_that("la ayuda es accesible, conserva etiquetas y escapa texto", {
  html <- as.character(racafeHint(shiny::tags$b("Activado"), "<script>", label = "Ver detalle", align = "left"))
  expect_match(html, 'aria-label="Ver detalle"', fixed = TRUE)
  expect_match(html, "<b>Activado</b>", fixed = TRUE)
  expect_match(html, "&lt;script&gt;", fixed = TRUE)
  expect_match(html, "rf-help-panel--left", fixed = TRUE)
  expect_error(racafeHint("x", label = ""))
  expect_error(racafeHint("x", align = "arriba"))
})
test_that("la metodología usa details nativo y respeta su estado inicial", {
  cerrada <- as.character(racafeMethodology("Contenido"))
  expect_match(cerrada, "<details", fixed = TRUE)
  expect_match(cerrada, 'aria-label="Metodolog\u00eda"', fixed = TRUE)
  expect_false(grepl(" open", cerrada, fixed = TRUE))
  expect_match(as.character(racafeMethodology("Contenido", open = TRUE)), " open", fixed = TRUE)
  expect_error(racafeMethodology("x", open = NA))
})
