# racafeBD

Consultar MySQL y SQL Server y escribir en MySQL.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
consultar <- function() {
  con <- racafeBD::ConectarBD()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, "SELECT 1 AS resultado")
}
# consultar() requiere acceso a MySQL.
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Conectar y leer | `ConectarBD()`, `CargarDatos()`, `Consulta()` |
| Consultar SQL Server | `ConsultaSistema()` |
| Agregar filas | `AgregarDatos()` |
| Sobrescribir una tabla | `EscribirDatos()` |
| Eliminar por clave e insertar en una transacción | `ReemplazarDatos()` |

## Uso y configuración

Para MySQL configure `DB_NAME`, `DB_HOST`, `DB_PORT`, `DB_USER`, `DB_PASSWORD` y `DB_ENCODING`. En Linux instale las bibliotecas cliente que requiere RMySQL.

Para SQL Server instale ODBC Driver 18 for SQL Server, configure `SYS_UID` y `SYS_PWD` e indique el servidor. `ConsultaSistema()` reconoce `syscafe`, `cafesys` y `estad`.

Compruebe la base, la tabla y las claves antes de escribir. Evite concatenar entradas de usuarios en SQL.

Consulte la referencia completa con `help(package = "racafeBD")`.
