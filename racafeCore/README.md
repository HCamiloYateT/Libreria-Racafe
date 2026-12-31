# racafeCore

Limpiar datos, validar campos y mantener paquetes.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
racafeCore::LimpiarNombres(c("Zona comercial", "Fecha de compra"))
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Normalizar y combinar datos | `LimpiarNombres()`, `LimpiarCadena()`, `bind_rows_na()`, `left_join_all()` |
| Validar | `EsEmail()`, `EsNumTelefono()`, `DigitoVerificacion()`, `RevisarDuplicados()` |
| Resumir por grupos | `TopAbsoluto()`, `TopRelativo()`, `RecodificarTop()` |
| Cargar dependencias y scripts | `Loadpkg()`, `load_modules()` |
| Mantener instalaciones y proyectos | `ActualizarPaquetes()`, `PushInicial()` |

## Uso y configuración

`Loadpkg()` puede instalar dependencias. `load_modules()` ejecuta scripts en el entorno global. Revise su origen antes de cargarlos.

### Actualizar en desarrollo

Con `remotes` y `jsonlite` instalados, `racafeCore::ActualizarPaquetes(instalar = FALSE)` consulta GitHub y muestra el plan. Sin argumentos instala los paquetes pendientes de `main` en la librería compartida (`/opt/R/library/4.5` en R 4.5; se cambia con `lib`), incluido el repositorio externo `racafeModulos`. Revise los resultados por paquete. Una instalación local sin `RemoteSha` puede marcarse para reinstalación. Para producción use la revisión aprobada de la guía de instalación.

### Primer envío a GitHub

**Compruebe la versión antes de llamar a `PushInicial()`.** Las versiones anteriores a 2.0.0 pueden borrar historial y forzar el envío. Para un proyecto nuevo, entre en su carpeta y prepare un repositorio de GitHub vacío. Use Git 2.28 o posterior con identidad y acceso configurados.

```r
stopifnot(packageVersion("racafeCore") >= "2.0.0")
destino <- "https://github.com/organizacion/proyecto.git"
archivos <- c("README.md", "app.R")
racafeCore::PushInicial(destino, archivos)
# Tras revisar el contenido y el destino, publique explícitamente.
# racafeCore::PushInicial(destino, archivos, confirmar = TRUE)
```

La vista previa es local. Seleccione archivos individuales sin secretos. El filtro de nombres no inspecciona el contenido. Si ya hay un repositorio aquí o en una carpeta superior, use Git directamente. Si falla la publicación, revise `git status` y `git remote -v` antes de continuar. Se conserva el estado local.

Consulte la referencia completa con `help(package = "racafeCore")`.
