# Reglas, tabla con componentes, confirmación y ajustes de 0.9.0 ----
test_that("las reglas validan documento, correo y celular", {
  document <- racafeRuleDocument("tipo")
  ok <- function(type, ...) all(vapply(c(...), function(x) isTRUE(document(x, list(tipo = type))), logical(1)))
  bad <- function(type, ...) all(vapply(c(...), function(x) is.character(document(x, list(tipo = type))), logical(1)))
  expect_true(ok("NIT", "800197268", "800.197.268-4", " 900123456 ", "1020304050"))
  expect_true(bad("NIT", "", "800197268-5", "8001972684", "12345", "90012345A", "000000000"))
  expect_true(ok("CC", "10203040", "1.020.304.050"))
  expect_true(bad("CC", "9020304050", "1234", "ABC"))
  expect_true(ok("CE", "123456") && bad("CE", "12A456"))
  expect_true(ok("PASAPORTE", "ab123456") && bad("PASAPORTE", "ABCDEF", "AB 12$3456"))
  expect_identical(document("123456", list()), "Tipo de documento no v\u00e1lido")
  expect_identical(document("800197268-5", list(tipo = "NIT")), "D\u00edgito de verificaci\u00f3n incorrecto")
  expect_true(racafeRuleEmail()("a.b+c@empresa.com.co"))
  for (x in c("", "a@b", "a..b@c.co", "a@b.co;c@d.co")) expect_type(racafeRuleEmail()(x), "character")
  for (x in c("", "3001234567", "+57 300 123-4567", "+1 (305) 555 0123")) expect_true(racafeRulePhone()(x))
  for (x in c("300123456", "6011234567", "+57 6011234567", "3001234567a")) {
    expect_type(racafeRulePhone()(x), "character")
  }
  expect_type(racafeRulePhone(FALSE)("+13055550123"), "character")
})

test_that("racafeTable numera, escapa texto y conserva componentes", {
  html <- as.character(racafeTable(c("Documento", "Incluir"), align = c("left", "center"), wrap = 1L, rows = list(
    list("<b>RUT</b>", racafeInputCheckbox("rut", "Incluir RUT", label_hidden = TRUE)), list(NA, "No aplica"))))
  expect_match(html, "&lt;b&gt;RUT&lt;/b&gt;", fixed = TRUE)
  expect_match(html, 'id="rut"', fixed = TRUE)
  expect_match(html, 'class="rf-label-hidden">Incluir RUT', fixed = TRUE)
  expect_match(html, "rf-cell--left rf-cell--wrap", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<td", html, fixed = TRUE))), 6L)
  expect_false(grepl(">NA<", html, fixed = TRUE))
  expect_match(as.character(racafeTable("A", list())), "Sin registros", fixed = TRUE)
  expect_error(racafeTable(c("A", "B"), list(list("x"))), "celda")
  expect_error(racafeTable("A", list(list("x")), align = "otro"), "align")
})

test_that("racafeConfirmAction ejecuta una vez y solo al confirmar", {
  local_mocked_bindings(racafeConfirm = function(...) NULL,
                        racafeNotify = function(session, title, text, ...) shown <<- c(shown, text))
  done <- character(); shown <- character()
  shiny::testServer(function(input, output, session) {
    ask <- racafeConfirmAction("ok", function(x) if (x == "falla") stop("detalle") else done <<- c(done, x))
  }, {
    session$setInputs(ok = FALSE)
    ask("uno", "T", "t"); session$setInputs(ok = TRUE)
    expect_identical(done, "uno")
    session$setInputs(ok = NULL); session$setInputs(ok = TRUE)
    expect_identical(done, "uno")
    ask("dos", "T", "t"); session$setInputs(ok = FALSE); session$setInputs(ok = TRUE)
    expect_identical(done, "uno")
    session$setInputs(ok = NULL); ask("falla", "T", "t"); session$setInputs(ok = TRUE)
    expect_identical(shown, "detalle")
  })
})

test_that("live muestra errores de campos con contenido antes del primer intento", {
  sent <- list()
  shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1L]] <<- message
    validation <- racafeFormValidation(input, list(nombre = list(required = TRUE), correo = list(required = TRUE)),
                                       session, rules = list(correo = racafeRuleEmail()), live = TRUE)
  }, {
    session$setInputs(nombre = "", correo = "")
    expect_length(sent[[length(sent)]]$errors, 0L)
    session$setInputs(correo = "a@b")
    last <- sent[[length(sent)]]
    expect_true(last$inline)
    expect_identical(vapply(last$errors, `[[`, character(1), "text"), "Correo no v\u00e1lido")
    expect_false(validation$attempted())
    expect_false(validation$validate())
    expect_length(sent[[length(sent)]]$errors, 2L)
  })
})

test_that("los ajustes optativos conservan el diseño predeterminado", {
  expect_false(grepl("rf-label-hidden|data-rf-copied", as.character(racafeInputReadOnly("x", "X", copyable = TRUE))))
  html <- as.character(racafeInputReadOnly("x", "X", "v", copyable = TRUE, notify = "Enlace copiado", label_hidden = TRUE))
  expect_match(html, 'data-rf-copied="Enlace copiado"', fixed = TRUE)
  expect_match(html, 'data-rf-notify="false"', fixed = TRUE)
  expect_match(html, "rf-readonly--label-hidden", fixed = TRUE)
  expect_match(as.character(racafeInputNumeric("n", "N", label_hidden = TRUE)), "rf-label-hidden", fixed = TRUE)
  expect_match(as.character(racafeInputText("t", "T", label_hidden = TRUE)), "rf-label-hidden", fixed = TRUE)
  expect_match(as.character(racafeFormMessage("x", flush = TRUE)), "rf-message--flush", fixed = TRUE)
  expect_match(as.character(racafeFormGroup(spaced = TRUE)), "rf-form-group--spaced", fixed = TRUE)
  expect_error(racafeCopyButton("x", text = "a", notify = NA))
})
