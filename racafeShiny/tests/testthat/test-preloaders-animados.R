test_that("cada número, clave y nombre base apunta a su animación local", {
  expect_length(.rsh_gifs, 15L)
  expect_length(.rsh_acciones, 15L)
  for (i in seq_along(.rsh_gifs)) {
    preset <- racafePreloaderAnimado(i)
    expect_named(preset, c("html", "color"))
    html <- as.character(preset$html)
    expect_match(html, paste0("/preloaders/", .rsh_gifs[[i]], ".webp"), fixed = TRUE)
    expect_match(html, .rsh_acciones[[i]], fixed = TRUE)
    expect_false(grepl("rsh-loader-spinner", html, fixed = TRUE))
    expect_match(html, 'class="rsh-puntos" aria-hidden="true">...</span>', fixed = TRUE)
    expect_false(grepl('role="timer"', html, fixed = TRUE))
    expect_equal(racafePreloaderAnimado(names(.rsh_gifs)[i]), preset)
    expect_equal(racafePreloaderAnimado(.rsh_gifs[[i]]), preset)
    expect_equal(racafePreloaderAnimado(sprintf("%02d", i)), preset)
  }
})

test_that("los textos y rutas se tratan como datos y el reloj es opcional", {
  preset <- racafePreloaderAnimado("img/test.gif", htmltools::HTML("L'acción <b>…"), TRUE)
  html <- as.character(preset$html)
  expect_match(html, "L&#39;acción &lt;b&gt;", fixed = TRUE)
  expect_false(grepl("…", html, fixed = TRUE))
  expect_match(html, 'src="img/test.gif"', fixed = TRUE)
  expect_match(html, 'width="60"', fixed = TRUE)
  expect_match(html, 'role="timer"', fixed = TRUE)
  expect_match(html, "prefers-reduced-motion: reduce", fixed = TRUE)
  expect_equal(racafePreloaderAnimado(1, "Cargando..."), racafePreloaderAnimado(1, "Cargando"))
  for (gif in list("javascript:alert(1).gif", 16, 1.5, NA_character_, "", "otro", c(1, 2))) {
    expect_error(racafePreloaderAnimado(gif))
  }
  expect_error(racafePreloaderAnimado(text = "  "))
  expect_error(racafePreloaderAnimado(tiempo = 1))
  expect_named(formals(racafePreloaderAnimado), c("gif", "text", "tiempo"))
  expect_false(grepl("rsh-loader-spinner", html, fixed = TRUE))
  inicio <- racafePreloaderAnimado("inicio", "Cargando aplicación")
  expect_equal(inicio$color, "#e5e7e9")
  expect_match(as.character(inicio$html), 'Cargando aplicación<span class="rsh-puntos"', fixed = TRUE)
  expect_match(as.character(racafePreloader()$html), 'class="rsh-loader-spinner"', fixed = TRUE)
  expect_equal(inicio, racafePreloaderAnimado("inicio", "Cargando aplicación", FALSE))
})

test_that("la tarjeta se puede usar en un botón de módulo, en inicio y en un waiter manual", {
  tarjeta <- racafePreloaderAnimado("ia", "Revisando", TRUE)
  ui <- racafeLoaderUI(triggers = c(ia = "run"), ns = shiny::NS("m"), animaciones = list(ia = tarjeta, inicio = tarjeta))
  expect_match(as.character(ui), 'data-rsh-trigger="m-run"', fixed = TRUE)
  expect_match(as.character(ui), "executing_ai.webp", fixed = TRUE)
  expect_error(racafeLoaderUI(animaciones = list(tarjeta)))
  expect_error(racafeLoaderUI(animaciones = list(ia = "texto")))
  expect_error(racafeLoaderUI(animaciones = list(ia = tarjeta, ia = tarjeta)))
  session <- shiny::MockShinySession$new()
  on.exit(session$close(), add = TRUE)
  last <- NULL
  session$sendCustomMessage <- function(type, message) last <<- message
  racafeLoader(session, preloader = tarjeta)$show()
  expect_match(last$html, "Revisando", fixed = TRUE)
  expect_match(last$html, "executing_ai.webp", fixed = TRUE)
})
