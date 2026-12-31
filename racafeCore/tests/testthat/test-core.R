library(testthat)
library(racafeCore)

# ============================================================
# Tests — Seccion Core: texto, fechas, numericas, transformacion
# ============================================================


# ---- Texto y validacion ----

test_that("LimpiarNombres normaliza espacios y convierte a mayusculas", {
  expect_equal(LimpiarNombres("  camilo   yate  "), "CAMILO YATE")
  expect_equal(LimpiarNombres("TEXTO"), "TEXTO")
  expect_equal(LimpiarNombres("a  b  c"), "A B C")
})

test_that("LimpiarCadena elimina caracteres especiales", {
  expect_equal(LimpiarCadena("Hola!"), "Hola")
  expect_equal(LimpiarCadena("cafe123", rem_numeros = TRUE), "cafe")
  expect_match(LimpiarCadena("Niño", rem_acentos = TRUE), "Nino")
})

test_that("EsVacio detecta NULL, NA y cadena vacia", {
  expect_true(EsVacio(""))
  expect_true(EsVacio(NA))
  expect_true(EsVacio(NULL))
  expect_false(EsVacio("texto"))
  expect_false(EsVacio(0))
})

test_that("EsEnteroPositivo valida una unica cadena no vacia", {
  expect_true(EsEnteroPositivo("123"))
  expect_true(EsEnteroPositivo(" 7 "))
  expect_false(EsEnteroPositivo("0"))
  expect_false(EsEnteroPositivo("-5"))
  expect_false(EsEnteroPositivo("1.5"))
  expect_false(EsEnteroPositivo(""))
  expect_false(EsEnteroPositivo(NA))
  expect_false(EsEnteroPositivo(NULL))
  expect_false(EsEnteroPositivo(character(0)))
  expect_false(EsEnteroPositivo(c("1", "2")))
})

test_that("EsEmail valida formatos correctos e incorrectos", {
  expect_true(EsEmail("usuario@racafe.com"))
  expect_true(EsEmail("user.name+tag@example.co"))
  expect_false(EsEmail("sin_arroba"))
  expect_false(EsEmail("@dominio.com"))
  expect_true(EsEmail("o'neil@sub-dominio.example.co"))
  for (x in c("a@b..com", "a..b@c.com", "a@-b.com", ".a@b.com", "a b@c.com")) expect_false(EsEmail(x))
  expect_false(EsEmail(""))
  expect_false(EsEmail(NA))
})

test_that("EsNumTelefono valida celulares colombianos", {
  expect_true(EsNumTelefono("3123456789"))
  expect_true(EsNumTelefono("3001234567"))
  expect_true(EsNumTelefono("+57 300 123-4567"))
  expect_false(EsNumTelefono("+576011234567"))
  expect_false(EsNumTelefono("3001234567a"))
  expect_false(EsNumTelefono("1234567890"))
  expect_false(EsNumTelefono("312345678"))
  expect_false(EsNumTelefono(""))
})

test_that("DigitoVerificacion aplica el modulo 11 de la DIAN", {
  expect_identical(DigitoVerificacion(c("800197268", "900123456", "1020304050")), c("4", "8", "8"))
  expect_identical(DigitoVerificacion(900000000), "5")
  expect_identical(DigitoVerificacion(c("ABC", "", NA)), rep(NA_character_, 3))
})

test_that("EsNumero valida numeros positivos", {
  expect_true(EsNumero("12.3"))
  expect_true(EsNumero("100"))
  expect_false(EsNumero("-5"))
  expect_false(EsNumero(""))
  expect_false(EsNumero(NA))
  expect_false(EsNumero("abc"))
})

test_that("UnirCadenas omite NA cuando na.rm = TRUE", {
  resultado <- UnirCadenas("Hola", NA, "Mundo", sep = "-", na.rm = TRUE)
  expect_false(grepl("NA", resultado))
  expect_true(grepl("Hola", resultado))
})

test_that("Unicos retorna valores unicos ordenados", {
  expect_equal(Unicos(c("b", "a", "a", "c")), c("a", "b", "c"))
  expect_equal(Unicos(c(3, 1, 2, 1)), c(1, 2, 3))
})


# ---- Funciones numericas ----

test_that("Variacion calcula correctamente", {
  expect_equal(Variacion(100, 120), 0.2)
  expect_equal(Variacion(100, 80), -0.2)
  expect_true(is.na(Variacion(0, 50)))
  expect_true(is.na(Variacion(NA, 50)))
})

test_that("Moda retorna el valor mas frecuente", {
  expect_equal(Moda(c(1, 2, 2, 3)), 2)
  expect_equal(Moda(c("a", "b", "b", "c")), "b")
  expect_equal(Moda(c(NA, 1, 1, NA), na.rm = TRUE), 1)
})

test_that("RedondearMultiplo redondea al multiplo mas cercano", {
  expect_equal(RedondearMultiplo(17, 5), 15)
  expect_equal(RedondearMultiplo(18, 5), 20)
  expect_equal(RedondearMultiplo(c(13, 17, 22), 5), c(15, 15, 20))
})

test_that("SiError_0 retorna 0 en errores", {
  expect_equal(SiError_0(tryCatch(stop("error"), error = function(e) e)), 0)
  expect_equal(SiError_0(5), 5)
})


# ---- Fechas ----

test_that("PrimerDia retorna el primer dia del mes", {
  resultado <- PrimerDia("2023-10-15")
  expect_equal(resultado, as.Date("2023-10-01"))
})

test_that("PrimerDia funciona para otros periodos", {
  expect_equal(PrimerDia("2023-10-15", "year"),    as.Date("2023-01-01"))
  expect_equal(PrimerDia("2023-10-15", "quarter"), as.Date("2023-10-01"))
})

test_that("EdadCumplida calcula anios correctamente", {
  edad <- EdadCumplida(as.Date("1990-01-01"), as.Date("2023-12-31"))
  expect_equal(edad, 33L)

  # No cumplido aun en el anio
  edad2 <- EdadCumplida(as.Date("1990-12-31"), as.Date("2023-06-01"))
  expect_equal(edad2, 32L)
})


# ---- Transformacion de datos ----

test_that("bind_rows_na omite data.frames vacios", {
  df1 <- data.frame(x = 1:2)
  df2 <- data.frame(x = integer(0))
  df3 <- data.frame(x = 3:4)
  resultado <- bind_rows_na(df1, df2, df3)
  expect_equal(nrow(resultado), 4)
})

test_that("bind_rows_na maneja solo vacios", {
  resultado <- bind_rows_na(
    data.frame(x = integer(0)),
    NULL
  )
  expect_equal(nrow(resultado), 0)
})

test_that("left_join_all encadena joins correctamente", {
  base   <- data.frame(id = 1:3)
  extra1 <- data.frame(id = 1:2, a = c("x", "y"))
  extra2 <- data.frame(id = 2:3, b = c("p", "q"))
  resultado <- left_join_all(base, list(extra1, extra2), by = "id")
  expect_equal(nrow(resultado), 3)
  expect_true("a" %in% names(resultado))
  expect_true("b" %in% names(resultado))
})

test_that("left_join_all valida columnas de cruce", {
  base <- data.frame(id = 1:2)
  extra <- data.frame(codigo = 1:2)
  expect_error(
    left_join_all(base, list(extra), by = "id"),
    "Columnas no encontradas en `y_list\\[\\[1\\]\\]` para `by`: id."
  )
})

test_that("RevisarDuplicados detecta llaves repetidas", {
  a <- data.frame(id = c(1, 1, 2))
  b <- data.frame(id = c(1, 2, 2))
  resultado <- suppressMessages(RevisarDuplicados(a, b, by = "id"))
  expect_equal(nrow(resultado$duplicados_x), 2)
  expect_equal(nrow(resultado$duplicados_y), 2)
})

test_that("RevisarDuplicados valida existencia de columnas", {
  a <- data.frame(id = c(1, 1, 2))
  b <- data.frame(codigo = c(1, 2, 2))
  expect_error(
    RevisarDuplicados(a, b, by = "id"),
    "Columnas no encontradas en `y` para `by`: id."
  )
})

test_that("operador %||% funciona correctamente", {
  expect_equal(NULL %||% "default", "default")
  expect_equal("valor" %||% "default", "valor")
  expect_equal(character(0) %||% "default", "default")
})

test_that("RecodificarTop estrategia absoluta conserva top N", {
  df <- data.frame(
    cat = c("A","A","B","B","C","D","E"),
    val = c(10, 10, 8, 8, 5, 3, 1)
  )
  resultado <- RecodificarTop(df, cat, val, "sum", "absoluto",
    n = 2, nom_var = "cat_top")
  cats_top <- unique(resultado$cat_top[resultado$cat_top != "OTROS"])
  expect_lte(length(cats_top), 2)
})

test_that("RecodificarTop valida rango y tipos de entrada", {
  df <- data.frame(cat = c("A", "B"), val = c(1, 2))
  expect_error(
    RecodificarTop(df, cat, val, "sum", "absoluto", n = 0, nom_var = "cat_top"),
    "`n` debe ser un entero mayor o igual a 1."
  )
  expect_error(
    RecodificarTop(df, cat, val, "sum", "relativo", pct_min = 2, nom_var = "cat_top"),
    "`pct_min` debe ser numerico en el rango \\[0, 1\\]."
  )
})


# ---- Carga modular ----

test_that("load_modules carga scripts ordenados y omite global.R", {
  dir_modulos <- withr::local_tempdir()
  dir.create(file.path(dir_modulos, "sub"))
  writeLines("valor_global <- 99", file.path(dir_modulos, "global.R"))
  writeLines("valor_base <- 2", file.path(dir_modulos, "01_base.R"))
  writeLines("valor_doble <- valor_base * 2", file.path(dir_modulos, "sub", "02_calc.R"))

  local({
    resultado <- load_modules(dir_modulos, progress = FALSE)
    expect_equal(resultado$ok, 2L)
    expect_length(resultado$fallidos, 0L)
    expect_equal(valor_doble, 4)
    expect_false(exists("valor_global", envir = globalenv(), inherits = FALSE))
  })

  rm(list = c("valor_base", "valor_doble"), envir = globalenv())
})

test_that("load_modules reporta fallidos irresolubles", {
  dir_modulos <- withr::local_tempdir()
  writeLines("objeto_inexistente + 1", file.path(dir_modulos, "01_falla.R"))

  resultado <- suppressMessages(load_modules(dir_modulos, progress = FALSE))
  expect_equal(resultado$ok, 0L)
  expect_length(resultado$fallidos, 1L)
  expect_match(resultado$errores[[resultado$fallidos]], "objeto_inexistente")
})

test_that("load_modules valida entradas", {
  expect_error(load_modules(character(0)), "`path` debe ser")
  expect_error(load_modules(tempfile()), "no existe")
  expect_error(load_modules(tempdir(), verbose = NA), "`verbose` debe ser")
  expect_error(load_modules(tempdir(), progress = NA), "`progress` debe ser")
})

test_that("ActualizarPaquetes compara solo los archivos que se instalan", {
  archivos <- c("racafeCore/R/a.R" = "1", "racafeCore/README.md" = "2", "racafeCore/tests/t.R" = "3",
                "racafeForms/R/a.R" = "4", "R/m.R" = "5", "docs/guia.md" = "6")
  expect_identical(racafeCore:::.pq_archivos(archivos, "racafeCore"), c("R/a.R" = "1"))
  expect_false("docs/guia.md" %in% names(racafeCore:::.pq_archivos(archivos, "racafeModulos")))
  expect_true("R/m.R" %in% names(racafeCore:::.pq_archivos(archivos, "racafeModulos")))
  expect_error(ActualizarPaquetes(NA), "`instalar` debe ser")
})

# ---- HTML utils ----

test_that("Saltos genera n etiquetas br", {
  expect_equal(stringr::str_count(as.character(Saltos(3)), "<br>"), 3)
})

test_that("Espacios genera n entidades nbsp", {
  expect_equal(stringr::str_count(as.character(Espacios(4)), "&nbsp;"), 4)
})

test_that("Obligatorio incluye asterisco con color rojo", {
  html <- as.character(Obligatorio("Campo"))
  expect_match(html, "\\*")
  expect_match(html, "C0392B")
})

test_that("simular actualizaciones no instala y una segunda ejecución es idempotente", {
  actual <- FALSE
  llamadas <- 0L
  consulta <- function(repo, ruta) {
    if (ruta == "commits/main") return(list(sha = "nuevo"))
    if (endsWith(repo, "/racafeModulos")) return(list(tree = data.frame(
      type = "blob", sha = "estable", path = "R/modulos.R")))
    list(tree = data.frame(type = "blob", sha = if (grepl("anterior", ruta)) "a" else "b",
                           path = c("racafeGraph/R/g.R", "racafeCore/README.md")))
  }
  local_mocked_bindings(
    .gh_consultar = consulta,
    .pq_commit = function(paquete, lib) if (actual) "nuevo" else "anterior",
    .pq_version = function(paquete, lib) if (actual) "2" else "1"
  )
  local_mocked_bindings(install_github = function(repo, subdir, ref, ...) {
    llamadas <<- llamadas + 1L
    expect_identical(subdir, "racafeGraph")
    expect_identical(ref, "nuevo")
    actual <<- TRUE
  }, .package = "remotes")
  invisible(capture.output(plan <- ActualizarPaquetes(FALSE, lib = .libPaths()[1])))
  expect_identical(llamadas, 0L)
  expect_equal(plan$Paquete[plan$Estado == "Pendiente"], "racafeGraph")
  invisible(capture.output(informe <- ActualizarPaquetes(lib = .libPaths()[1])))
  expect_identical(informe$Estado[informe$Paquete == "racafeGraph"], "Instalado")
  invisible(capture.output(repetido <- ActualizarPaquetes(lib = .libPaths()[1])))
  expect_false(any(repetido$Estado %in% c("Pendiente", "Instalado", "Error")))
  expect_identical(llamadas, 1L)
})

test_that("valores faltantes e identificadores conservan su significado", {
  expect_equal(SumaEstricta(c(1, 2)), 3)
  expect_true(is.na(SumaEstricta(c(1, NA))))
  expect_equal(ValorOCero(NULL), 0)
  expect_equal(ValorOCero(NA), 0)
  expect_equal(ValorOCero(-4), -4)
  expect_identical(IdentificadorTexto(c(1e9, NA)), c("1000000000", NA_character_))
  expect_identical(IdentificadorTexto("0012"), "0012")
  expect_equal(FechaTexto("2024-02-29", "%d/%m/%Y"), "29/02/2024")
})

test_that("clasificación y acciones conservan las filas de origen", {
  ventas <- data.frame(grupo = c("A", "A", "B", "C"), monto = c(10, 20, 4, 1))
  top <- TopRelativo(ventas, grupo, monto, "sum", pct_min = 0.2, nom_var = "segmento")
  expect_equal(top$segmento, c("A", "A", "OTROS", "OTROS"))
  expect_equal(TopAbsoluto(ventas, grupo, monto, "mean", n = 1, nom_var = "seg")$seg, top$segmento)
  expect_error(TopAbsoluto(ventas, grupo, monto, "max", nom_var = "x"), "fun_Top")
  tabla <- AdicionarBotones(ventas, c("Ver detalle", "Editar"))
  expect_equal(tabla$grupo, ventas$grupo)
  expect_true(all(grepl('data-accion="Ver detalle"', tabla$ver_detalle, fixed = TRUE)))
  expect_error(AdicionarBotones(ventas, ""), "botones")
  expect_error(bind_rows_na(ventas, "invalido"), "posiciones")
  expect_message(RevisarDuplicados(ventas, ventas, "monto"), "Sin duplicados")
  expect_error(RevisarDuplicados(ventas, ventas, character()), "by")
})

test_that("un módulo sin historial remoto y una instalación fallida se distinguen", {
  local_mocked_bindings(
    .gh_consultar = function(repo, ruta) list(sha = "actual"),
    .gh_archivos = function(repo, commit) character(),
    .pq_commit = function(paquete, lib) if (paquete != "racafeModulos") "actual",
    .pq_version = function(paquete, lib) if (paquete == "racafeModulos") NA_character_ else "1"
  )
  local_mocked_bindings(install_github = function(...) stop("fallo simulado"), .package = "remotes")
  expect_warning(invisible(capture.output(resultado <- ActualizarPaquetes(lib = .libPaths()[1]))), "fallo simulado")
  expect_equal(resultado$Paquete[resultado$Estado == "Error"], "racafeModulos")
})

test_that("instala y comprueba en la librería indicada aunque R use otra copia", {
  lib <- withr::local_tempdir()
  personal <- withr::local_tempdir()
  escribir <- function(ruta, sha) {
    dir.create(file.path(ruta, "racafeGraph"), showWarnings = FALSE)
    write.dcf(data.frame(Package = "racafeGraph", Version = "9.9.9", RemoteSha = sha,
                         Built = paste0("R ", getRversion(), "; ; 2026-01-01; unix")),
              file.path(ruta, "racafeGraph", "DESCRIPTION"))
  }
  escribir(personal, "viejo")
  withr::local_libpaths(personal, action = "prefix")
  antes <- .libPaths()
  local_mocked_bindings(.REPOS = c(racafeGraph = "HCamiloYateT/Libreria-Racafe"),
                        .gh_consultar = function(repo, ruta) list(sha = "actual"),
                        .gh_archivos = function(repo, commit) character())
  local_mocked_bindings(install_github = function(...) escribir(.libPaths()[1], "actual"), .package = "remotes")
  expect_warning(invisible(capture.output(resultado <- ActualizarPaquetes(lib = lib))), "R carga estas copias")
  expect_identical(resultado$Estado, "Instalado")
  expect_true(file.exists(file.path(lib, "racafeGraph", "DESCRIPTION")))
  expect_identical(.libPaths(), antes)
  expect_error(ActualizarPaquetes(lib = file.path(lib, "no-existe")), "No existe la librer")
})

test_that("los cruces validan claves y conservan las filas del lado solicitado", {
  a <- data.frame(id = 1:2)
  b <- list(data.frame(id = 2:3))
  expect_equal(left_join_all(a, b, "id", "inner")$id, 2L)
  expect_setequal(left_join_all(a, b, "id", "right")$id, 2:3)
  expect_setequal(left_join_all(a, b, "id", "full")$id, 1:3)
  expect_error(left_join_all(a, b, "id", "otro"), "type")
  expect_error(left_join_all(a, list(), "id"), "y_list")
  expect_error(left_join_all(a, list(NULL), "id"), "y_list")
  expect_error(left_join_all(a, b, ""), "by")
  expect_error(left_join_all(NULL, b, "id"), "data.frame")
  expect_error(TopAbsoluto(a, id, id, "sum", n = 0, nom_var = "grupo"), "n")
  expect_error(TopAbsoluto(a, id, id, "sum", nom_var = ""), "nom_var")
})

test_that("el cargador reintenta dependencias y cierra el progreso al fallar", {
  dir <- withr::local_tempdir()
  expect_message(vacio <- load_modules(dir), "No se encontraron")
  expect_equal(vacio$ok, 0)
  writeLines("stopifnot(.rf_prueba_base == 2)", file.path(dir, "a.R"))
  writeLines(".rf_prueba_base <- 2", file.path(dir, "b.R"))
  withr::defer(rm(list = ".rf_prueba_base", envir = globalenv()))
  expect_message(ok <- load_modules(dir, verbose = TRUE), "RETRY")
  expect_equal(ok$ok, 2L)
  writeLines("stop('error de prueba')", file.path(dir, "c.R"))
  invisible(capture.output(parcial <- suppressMessages(load_modules(dir, progress = TRUE))))
  expect_equal(parcial$ok, 2L)
  expect_equal(basename(parcial$fallidos), "c.R")
})

test_that("la búsqueda respeta la extensión y no se instalan paquetes en pruebas", {
  expect_error(Loadpkg(NA_character_), "pkg")
  expect_true(unname(Loadpkg("stats")))
  expect_identical(UnirCadenas(c("a", "b"), collapse = "/"), "a/b")
  expect_identical(SiError_0(log(-1)), 0)
  expect_true(is.na(Moda(NA_real_)))
  skip_if(!nzchar(Sys.which("grep")))
  dir <- withr::local_tempdir()
  writeLines("resultado", file.path(dir, "demo.R"))
  writeLines("resultado", file.path(dir, "demo.txt"))
  encontrados <- buscar_cadena("resultado", dir)
  expect_length(encontrados, 1L)
  expect_match(encontrados, "demo.R", fixed = TRUE)
})
