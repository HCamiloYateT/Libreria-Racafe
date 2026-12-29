test_that("APP_SINGLE muestra la demo con identidad corporativa y sin controles laterales", {
  skip_if_not_installed("bs4Dash", "2.3.0")
  skip_if_not_installed("racafeForms", "0.8.0")
  ui <- as.character(.rsh_single_ui(list(marca = "logo2.png", logo = "logo.png", recursos = NULL)))
  for (elemento in c("template-brand", "template-main", "template-user", "app-badge--demo", "main-footer",
                     "BTN_Actualizar", "BTN_Descargar", "BTN_Ayuda", "demo-vista", "demo-codigo", "demo-probar")) {
    expect_match(ui, elemento, fixed = TRUE)
  }
  expect_false(grepl('data-widget="(pushmenu|control-sidebar)"', ui))
  expect_match(ui, "loading_initial.webp", fixed = TRUE)
  for (clave in names(.rsh_gifs)) {
    expect_match(ui, paste0('value="', clave, '"'), fixed = TRUE)
  }
})

test_that("la demo puede arrancar con una copia local de Compartido", {
  skip_if_not_installed("bs4Dash", "2.3.0")
  skip_if_not_installed("racafeForms", "0.8.0")
  ruta <- getOption("racafeForms.shared_path", Sys.getenv("RACAFE_SHARED_PATH"))
  skip_if(!nzchar(ruta), "No se configuró una copia local de Compartido.")
  expect_s3_class(racafeDemoPreloaders(), "shiny.appobj")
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
