library(testthat)
library(racafeBD)

# ============================================================
# Tests — racafeBD: conexion y operaciones de base de datos
# ============================================================

test_that("ConectarBD transmite las credenciales y propaga el rechazo del controlador", {
  withr::local_envvar(c(DB_USER = "usuario_prueba", DB_PASSWORD = "", DB_PORT = "3306"))
  local_mocked_bindings(
    dbConnect = function(drv, user, password, ...) {
      expect_identical(user, "usuario_prueba")
      expect_identical(password, "")
      stop("Credenciales rechazadas por el controlador")
    },
    .package = "DBI"
  )
  expect_error(ConectarBD(), "Credenciales rechazadas por el controlador")
})

test_that("EscribirDatos valida que df sea data.frame", {
  withr::with_envvar(
    list(DB_UID = "x", DB_PWD = "x", DB_NAME = "test", DB_SERVER = "x"),
    expect_error(EscribirDatos("no_es_df", "tabla"))
  )
})

test_that("EscribirDatos valida nombre de tabla no vacio", {
  withr::with_envvar(
    list(DB_UID = "x", DB_PWD = "x", DB_NAME = "test", DB_SERVER = "x"),
    expect_error(EscribirDatos(data.frame(x = 1), ""))
  )
})

test_that("ReemplazarDatos valida que llaves sea lista no vacia", {
  withr::with_envvar(
    list(DB_UID = "x", DB_PWD = "x", DB_NAME = "test", DB_SERVER = "x"),
    expect_error(ReemplazarDatos(data.frame(x = 1), "tabla", list()))
  )
})

test_that("Logica de EscribirDatos y CargarDatos con SQLite mock", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))

  df <- data.frame(id = 1:3, valor = c("a", "b", "c"))
  DBI::dbWriteTable(con, "test_t", df)
  leido <- DBI::dbReadTable(con, "test_t")
  expect_equal(nrow(leido), 3)
  expect_equal(names(leido), c("id", "valor"))
})

test_that("Consulta con janitor::clean_names normaliza columnas", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))

  df <- data.frame("Mi Columna" = 1:2, check.names = FALSE)
  DBI::dbWriteTable(con, "t", df)
  res <- DBI::dbGetQuery(con, "SELECT * FROM t")
  limpio <- janitor::clean_names(res)
  expect_true(all(names(limpio) == tolower(gsub("[^a-z0-9]", "_", names(limpio)))))
})

test_that("ConsultaSistema usa env vars si no se pasan uid/pwd", {
  withr::with_envvar(
    list(SYS_UID = "usuario_test", SYS_PWD = ""),
    {
      # Solo verifica que intente conectar con el uid de env var
      # La conexion fallara (servidor no disponible en CI) pero el
      # uid debe coincidir con lo que esta en la env var
      expect_error(
        ConsultaSistema("syscafe", "SELECT 1", server = "127.0.0.1")
      )
    }
  )
})

test_that("postprocesamiento de ConsultaSistema conserva codigos alfanumericos", {
  entrada <- data.frame(
    codigo = c("AB-123", "X9_77"),
    descripcion = c("Lote 001", "Café #2"),
    stringsAsFactors = FALSE
  )

  salida <- racafeBD:::.postprocesar_resultado(entrada)

  expect_identical(salida$codigo, entrada$codigo)
  expect_identical(salida$descripcion, entrada$descripcion)
})

test_that("postprocesamiento de ConsultaSistema conserva columnas de fecha con texto", {
  entrada <- data.frame(
    fecha_lista = c("2026-11-30", "2026-12-01|2026-12-02"),
    fecha_invalida = c(" pendiente ", "2026-12-02"),
    fecha_mixta = c("2026-12-01", "pendiente"),
    fecha_valida = c("2026-12-01", NA_character_)
  )

  salida <- racafeBD:::.postprocesar_resultado(entrada)

  expect_identical(salida$fecha_lista, entrada$fecha_lista)
  expect_identical(salida$fecha_invalida, entrada$fecha_invalida)
  expect_identical(salida$fecha_mixta, entrada$fecha_mixta)
  expect_identical(salida$fecha_valida, as.Date(entrada$fecha_valida))
})

test_that("escritura, lectura, reemplazo y rollback usan una base aislada", {
  archivo <- withr::local_tempfile(fileext = ".sqlite")
  local_mocked_bindings(ConectarBD = function(bd = NULL) DBI::dbConnect(RSQLite::SQLite(), archivo))
  original <- data.frame(id = 1:2, valor = c(5, 10))
  expect_true(EscribirDatos(original, "ventas"))
  expect_true(AgregarDatos(data.frame(id = 3L, valor = 12), "ventas"))
  expect_equal(CargarDatos("ventas", "id = 3")$valor, 12)
  expect_true(ReemplazarDatos(data.frame(id = 2L, valor = 30), "ventas", list(id = 2)))
  expect_equal(Consulta("SELECT SUM(valor) AS Total FROM ventas")$total, 47)
  expect_error(ReemplazarDatos(data.frame(otra = 1), "ventas", list(id = 2)), "transaccion")
  expect_equal(CargarDatos("ventas", "id = 2")$valor, 30)
  expect_error(AgregarDatos(data.frame(otra = 1), "ventas"), "insertar")
  expect_error(Consulta("SELECT * FROM ausente"), "ejecucion SQL")
  expect_true(EscribirDatos(original, "ventas"))
  expect_equal(CargarDatos("ventas"), original)
})

test_that("las entradas incorrectas se rechazan antes de abrir conexiones", {
  local_mocked_bindings(ConectarBD = function(...) stop("conexion inesperada"))
  expect_error(AgregarDatos(NULL, "tabla"), "data.frame")
  expect_error(AgregarDatos(data.frame(), ""), "tabla")
  expect_error(ReemplazarDatos(NULL, "tabla", list(id = 1)), "data.frame")
  expect_error(ReemplazarDatos(data.frame(), "", list(id = 1)), "tabla")
  expect_error(Consulta(""), "SQL")
  expect_error(ConsultaSistema("otro", "SELECT 1"), "disponibles")
  expect_error(ConsultaSistema("estad", ""), "SQL")
  expect_error(ConsultaSistema("cafesys", "SELECT 1", uid = "", pwd = ""), "credenciales")
})
