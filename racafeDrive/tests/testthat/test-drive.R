library(testthat)
library(racafeDrive)

# ============================================================
# Tests — racafeDrive: Microsoft Graph / OneDrive
# ============================================================

test_that("ObtenerTokenAcceso falla sin variables de entorno", {
  withr::with_envvar(
    list(
      MS_TENANT_ID     = "",
      MS_CLIENT_ID     = "",
      MS_CLIENT_SECRET = ""
    ),
    expect_error(ObtenerTokenAcceso(), "MS_TENANT_ID")
  )
})

test_that("Cache de token: segunda llamada no hace request HTTP", {
  skip_if(
    nchar(Sys.getenv("MS_TENANT_ID")) == 0,
    "Variables de entorno Microsoft Graph no configuradas"
  )
  t1 <- ObtenerTokenAcceso()
  t2 <- ObtenerTokenAcceso()
  expect_equal(t1, t2)
})

test_that("ObtenerTokenAcceso con force=TRUE renueva el cache", {
  skip_if(
    nchar(Sys.getenv("MS_TENANT_ID")) == 0,
    "Variables de entorno Microsoft Graph no configuradas"
  )
  t1 <- ObtenerTokenAcceso()
  t2 <- ObtenerTokenAcceso(force = TRUE)
  # Mismo token si no expiro, pero el request se ejecuto de nuevo
  expect_true(nchar(t2) > 0)
})

test_that("CabecerasGraph retorna lista con Authorization", {
  skip_if(
    nchar(Sys.getenv("MS_TENANT_ID")) == 0,
    "Variables de entorno Microsoft Graph no configuradas"
  )
  headers <- CabecerasGraph()
  expect_true("Authorization" %in% names(headers))
  expect_match(headers$Authorization, "^Bearer ")
})

test_that(".graph_items_a_df retorna data.frame vacio para lista vacia", {
  resultado <- racafeDrive:::.graph_items_a_df(list())
  expect_true(is.data.frame(resultado))
  expect_equal(nrow(resultado), 0)
  expect_true("nombre" %in% names(resultado))
  expect_true("id" %in% names(resultado))
})

test_that(".graph_items_a_df convierte lista de items correctamente", {
  items <- list(
    list(name = "archivo1.xlsx", id = "abc123", size = 1024L),
    list(name = "carpeta1",      id = "def456", folder = list())
  )
  resultado <- racafeDrive:::.graph_items_a_df(items)
  expect_equal(nrow(resultado), 2)
  expect_false(resultado$es_carpeta[1])
  expect_true(resultado$es_carpeta[2])
  expect_equal(resultado$nombre[1], "archivo1.xlsx")
})

test_that("Graph simulado conserva el token y recorre carpetas sin acceso a red", {
  withr::local_envvar(c(MS_CLIENT_ID = "test", MS_CLIENT_SECRET = "test",
                        MS_TENANT_ID = "test", GRAPH_DOMAIN = "example.org"))
  local_mocked_bindings(.token_cache = new.env(parent = emptyenv()))
  solicitudes <- 0L
  respuesta <- function(json, status = 200L) {
    httr2::response(status_code = status, headers = list("content-type" = "application/json"),
                    body = charToRaw(json))
  }
  local_mocked_bindings(req_perform = function(req, path = NULL, ...) {
    url <- req$url
    if (endsWith(url, "/token")) {
      solicitudes <<- solicitudes + 1L
      return(respuesta('{"access_token":"prueba","expires_in":3600}'))
    }
    if (endsWith(url, "/sites/example.org:/ventas")) return(respuesta('{"id":"sitio"}'))
    if (endsWith(url, "/sitio/drives")) return(respuesta('{"value":[{"id":"d","name":"Ventas"}]}'))
    if (endsWith(url, "/users/ana@example.org/drive")) return(respuesta('{"id":"d"}'))
    if (endsWith(url, "/root/children")) return(respuesta(
      '{"value":[{"id":"f","name":"Datos","folder":{}},{"id":"a","name":"a","lastModifiedDateTime":"2024-01-01T00:00:00Z"}]}'))
    if (endsWith(url, "/items/f/children")) return(respuesta(
      '{"value":[{"id":"b","name":"b.xlsx","size":5,"lastModifiedDateTime":"2026-01-01T00:00:00Z"}]}'))
    if (endsWith(url, "/content") && !is.null(path)) {
      file.copy(readxl::readxl_example("datasets.xlsx"), path, overwrite = TRUE)
      return(respuesta('{}'))
    }
    respuesta('{"error":"denegado"}', 403L)
  }, .package = "httr2")
  expect_identical(CabecerasGraph()$Authorization, "Bearer prueba")
  expect_identical(ObtenerTokenAcceso(), "prueba")
  expect_equal(solicitudes, 1)
  ObtenerTokenAcceso(force = TRUE)
  expect_equal(solicitudes, 2)
  expect_equal(ObtenerIdSite("example.org", "ventas"), "sitio")
  expect_equal(ObtenerIdDriveSite("sitio"), "d")
  expect_equal(ObtenerIdDriveSite("sitio", "Ventas"), "d")
  expect_error(ObtenerIdDriveSite("sitio", "otro"), "no se encontro")
  expect_error(ObtenerIdDrive("otro"), "HTTP 403")
  expect_equal(ObtenerIdDrive("ana@example.org"), "d")
  expect_error(ObtenerIdCarpeta("ana", "ausente"), "carpeta")
  expect_equal(ListarContenidoCarpetaNombre("ana", "Datos")$id, "b")
  expect_equal(ListarContenidoCarpetaRecursivo("ana", "root")$Datos$archivos$id, "b")
  expect_equal(ListarTodoContenidoCarpeta("ana", "root")$ruta, c("", "Datos"))
  recientes <- ListarDriveRecursivo("d", fecha_desde = as.Date("2025-01-01"))
  expect_equal(recientes$ruta, "Datos/b.xlsx")
  expect_true("mtcars" %in% ListarHojasExcelOneDrive("b", "ana"))
  expect_equal(nrow(CargarExcelSite("d", "b", "mtcars")), 32)
  expect_equal(nrow(LeerExcelDesdeOneDrive("b", "ana", sheet = "mtcars")), 32)
  expect_s3_class(CargarExcelDesdeOneDrive("ana", "Datos", "b.xlsx"), "wbWorkbook")
  destino <- withr::local_tempfile()
  withr::defer(unlink(paste0(destino, ".xlsx")))
  expect_true(file.exists(DescargarExcelDesdeOneDrive("ana", "Datos", "b.xlsx", destino)))
})
