# racafeDrive

Explorar OneDrive y SharePoint y transferir archivos Excel.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
# Con las credenciales configuradas, indique un usuario autorizado.
listar <- function(usuario) racafeDrive::ListarCarpetas(usuario)
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Autenticar con Microsoft Graph | `ObtenerTokenAcceso()`, `CabecerasGraph()` |
| Localizar unidades | `ObtenerIdSite()`, `ObtenerIdDriveSite()`, `ObtenerIdDrive()` |
| Explorar carpetas | `ListarCarpetas()`, `ObtenerIdCarpeta()`, `ListarContenidoCarpetaRecursivo()`, `ListarDriveRecursivo()` |
| Consultar Excel | `ListarHojasExcelOneDrive()`, `LeerExcelDesdeOneDrive()` |
| Descargar | `DescargarArchivoId()`, `DescargarExcelDesdeOneDrive()` |
| Subir Excel | `CargarExcelDesdeOneDrive()`, `CargarExcelSite()` |

## Uso y configuración

Configure `MS_CLIENT_ID`, `MS_TENANT_ID` y `MS_CLIENT_SECRET` con permisos de aplicación de Microsoft Graph aprobados por el administrador. Para alias, `GRAPH_DOMAIN` usa `racafe.com` por defecto.

Revise los filtros de extensión si faltan archivos. Los recorridos recursivos no siguen automáticamente todas las páginas de Graph. Compruebe los resultados antes de usarlos como inventario.

Consulte la referencia completa con `help(package = "racafeDrive")`.
