test_that("la demo se puede iniciar desde la consola o mediante shiny::runApp", {
  expect_s3_class(racafeDemoPreloaders(), "shiny.appobj")
  ui <- as.character(.rsh_demo_preloaders_ui())
  for (clave in names(.rsh_gifs)) {
    expect_match(ui, paste0('value="', clave, '"'), fixed = TRUE)
  }
})

test_that("la demo usa el mismo catálogo y código que el preloader seleccionado", {
  shiny::testServer(.rsh_demo_preloaders_server, {
    for (clave in names(.rsh_gifs)) {
      session$setInputs(gif = clave, texto = "", tiempo = FALSE)
      expect_equal(tarjeta(), racafePreloaderAnimado(clave))
      expect_match(output$codigo, paste0('gif = "', clave, '"'), fixed = TRUE)
    }

    session$setInputs(texto = 'Revisión de "pedidos"...', tiempo = TRUE)
    expect_equal(tarjeta(), racafePreloaderAnimado("sincronizar", 'Revisión de "pedidos"', TRUE))
    expect_match(output$codigo, 'tiempo = TRUE', fixed = TRUE)
    expect_equal(parse(text = output$codigo)[[1]][["text"]], 'Revisión de "pedidos"')
    session$setInputs(texto = "...", tiempo = FALSE)
    expect_equal(tarjeta(), racafePreloaderAnimado("sincronizar"))
  })
})
