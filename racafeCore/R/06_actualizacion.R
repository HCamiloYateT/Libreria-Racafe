# Actualización de los paquetes Racafé desde GitHub ----

# Repositorio de cada paquete, en orden de dependencia
.LIBRERIA <- "HCamiloYateT/Libreria-Racafe"
.REPOS <- c(racafeCore = .LIBRERIA, racafeGraph = .LIBRERIA, racafeBD = .LIBRERIA,
            racafeDrive = .LIBRERIA, racafeForecast = .LIBRERIA, racafeShiny = .LIBRERIA,
            racafeForms = .LIBRERIA, racafeMail = .LIBRERIA,
            racafeModulos = "HCamiloYateT/racafeModulos")

# Consulta la API de GitHub
.gh_consultar <- function(repo, ruta) {
  token <- Sys.getenv("GITHUB_PAT")
  conexion <- url(paste0("https://api.github.com/repos/", repo, "/", ruta),
                  headers = c(`User-Agent` = "R",
                              if (nzchar(token)) c(Authorization = paste("Bearer", token))))
  on.exit(close(conexion))
  jsonlite::fromJSON(paste(readLines(conexion, warn = FALSE), collapse = "\n"))
}

# Archivos de un repositorio en un commit, con la huella de su contenido
.gh_archivos <- function(repo, commit) {
  arbol <- .gh_consultar(repo, paste0("git/trees/", commit, "?recursive=1"))$tree
  arbol <- arbol[arbol$type == "blob", ]
  stats::setNames(arbol$sha, arbol$path)
}

# Carpeta del paquete; NULL si ocupa todo el repositorio
.pq_carpeta <- function(paquete) if (.REPOS[[paquete]] == .LIBRERIA) paquete

# Archivos que afectan la instalación: excluye pruebas, documentos y README
.pq_archivos <- function(archivos, paquete) {
  if (!is.null(.pq_carpeta(paquete))) {
    archivos <- archivos[startsWith(names(archivos), paste0(paquete, "/"))]
    names(archivos) <- substring(names(archivos), nchar(paquete) + 2)
  }
  archivos[!grepl("^(tests|docs)/|^README[.]md$", names(archivos))]
}

# Librería compartida de la versión de R en uso, por ejemplo /opt/R/library/4.5
.lib_compartida <- function() {
  file.path("/opt/R/library", paste(R.version$major, sub("[.].*", "", R.version$minor), sep = "."))
}

# Versión instalada en `lib`; NA si el paquete no está. Sin `lib`, R leería la copia cargada, que puede ser otra
.pq_version <- function(paquete, lib) {
  if (!nzchar(system.file(package = paquete, lib.loc = lib))) return(NA_character_)
  as.character(utils::packageVersion(paquete, lib.loc = lib))
}

# Commit de GitHub del paquete instalado en `lib`; NULL si falta o tiene otro origen
.pq_commit <- function(paquete, lib) {
  if (!is.na(.pq_version(paquete, lib))) utils::packageDescription(paquete, lib.loc = lib)$RemoteSha
}

# Indica si el paquete instalado difiere del commit actual de su repositorio
.pq_cambio <- function(paquete, commit_actual, archivos_actuales, lib) {
  commit <- .pq_commit(paquete, lib)
  if (is.null(commit)) return(TRUE)
  if (commit == commit_actual) return(FALSE)
  # Un commit que ya no existe impide comparar: se instala de nuevo
  instalados <- tryCatch(suppressWarnings(.gh_archivos(.REPOS[[paquete]], commit)),
                         error = function(e) NULL)
  is.null(instalados) ||
    !identical(.pq_archivos(instalados, paquete), .pq_archivos(archivos_actuales, paquete))
}

#' Actualizar los paquetes Racafé que cambiaron en GitHub
#'
#' Compara cada paquete instalado con la rama `main` de su repositorio e instala
#' solo los que faltan o tienen cambios. Cubre los paquetes de Libreria-Racafe y
#' `racafeModulos`. Los cambios en pruebas, `docs/` o `README.md` no provocan una
#' reinstalación.
#'
#' Instala siempre en `lib`, sin importar el orden de `.libPaths()`, y comprueba el
#' resultado en esa misma carpeta.
#'
#' @param instalar Lógico. Si es `FALSE`, muestra qué se instalaría sin instalar nada.
#' @param lib Carpeta donde se instala. Por defecto, la librería compartida de la versión
#'   de R en uso: `/opt/R/library/4.5` en R 4.5.
#' @return Invisiblemente, un `data.frame` con una fila por paquete y las columnas
#'   `Paquete`, `Antes`, `Ahora` y `Estado` (`"Al día"`, `"Pendiente"`,
#'   `"Instalado"` o `"Error"`). La misma tabla se muestra en la consola.
#' @details Requiere los paquetes `remotes` y `jsonlite`, y la variable de entorno
#'   `GITHUB_PAT` si algún repositorio es privado. Un fallo no detiene los demás
#'   paquetes: se informa con una advertencia y se reintenta en la siguiente
#'   ejecución. Conviene usarla en una sesión nueva y reiniciar R al terminar,
#'   porque los paquetes ya cargados conservan la versión anterior. Se detiene antes de
#'   instalar si el usuario no puede escribir en `lib`, y advierte si R carga primero otra
#'   copia de un paquete, por ejemplo la de la librería personal; no la borra.
#' @export
#' @examples
#' \dontrun{
#' ActualizarPaquetes(instalar = FALSE)
#' ActualizarPaquetes()
#' }
ActualizarPaquetes <- function(instalar = TRUE, lib = .lib_compartida()) {
  if (!is.logical(instalar) || length(instalar) != 1L || is.na(instalar)) {
    stop("[ActualizarPaquetes] `instalar` debe ser TRUE o FALSE.", call. = FALSE)
  }
  if (!is.character(lib) || length(lib) != 1L || !dir.exists(lib)) {
    stop("[ActualizarPaquetes] No existe la librer\u00eda ", lib, ".", call. = FALSE)
  }
  lib <- normalizePath(lib)
  .check_pkg("jsonlite", "Actualizaci\u00f3n de paquetes")
  .check_pkg("remotes", "Actualizaci\u00f3n de paquetes")

  # El commit se fija al inicio para que cada repositorio se instale en una sola versión
  commits <- sapply(unique(.REPOS), function(repo) .gh_consultar(repo, "commits/main")$sha)
  archivos <- Map(.gh_archivos, names(commits), commits)
  paquetes <- names(.REPOS)
  cambios <- vapply(paquetes, function(paquete) {
    .pq_cambio(paquete, commits[[.REPOS[[paquete]]]], archivos[[.REPOS[[paquete]]]], lib)
  }, logical(1))
  resultado <- data.frame(Paquete = paquetes, Antes = vapply(paquetes, .pq_version, "", lib = lib),
                          Ahora = "", Estado = ifelse(cambios, "Pendiente", "Al d\u00eda"),
                          row.names = NULL)

  # Copias que R encuentra antes que las de `lib`
  rutas <- normalizePath(.libPaths())
  previas <- rutas[seq_len(match(lib, rutas, nomatch = length(rutas) + 1L) - 1L)]
  copias <- file.path(rep(previas, each = length(paquetes)), paquetes)
  copias <- copias[file.exists(file.path(copias, "DESCRIPTION"))]

  # Al reemplazar un paquete también se necesita permiso sobre su carpeta
  if (instalar && any(cambios)) {
    destinos <- c(lib, file.path(lib, paquetes[cambios]))
    destinos <- destinos[file.exists(destinos)]
    destinos <- destinos[file.access(destinos, 2) != 0]
    if (length(destinos)) {
      stop("[ActualizarPaquetes] El usuario ", Sys.info()[["user"]], " no puede escribir en:\n",
           paste(destinos, collapse = "\n"), call. = FALSE)
    }
    # Con `lib` en primer lugar, también las dependencias que falten se instalan allí
    anteriores <- .libPaths()
    on.exit(.libPaths(anteriores))
    .libPaths(c(lib, anteriores))
  }

  # racafeCore puede reinstalarse a sí mismo: desde aquí solo se usan funciones ya cargadas
  errores <- character()
  for (paquete in paquetes[cambios & instalar]) {
    repo <- .REPOS[[paquete]]
    detalle <- character()
    tryCatch(withCallingHandlers(
      remotes::install_github(repo, subdir = .pq_carpeta(paquete), ref = commits[[repo]],
                              dependencies = NA, upgrade = "never", force = TRUE, quiet = TRUE),
      warning = function(w) {
        detalle <<- c(detalle, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ), error = function(e) detalle <<- c(detalle, conditionMessage(e)))
    # remotes informa algunos fallos solo como advertencia: se comprueba el commit instalado
    instalado <- identical(.pq_commit(paquete, lib), commits[[repo]])
    if (!instalado) {
      errores[paquete] <- if (length(detalle)) paste(unique(detalle), collapse = "\n  ") else "no qued\u00f3 instalado"
    }
    resultado$Estado[resultado$Paquete == paquete] <- if (instalado) "Instalado" else "Error"
  }

  # Resultado y errores
  resultado$Ahora <- vapply(paquetes, .pq_version, "", lib = lib, USE.NAMES = FALSE)
  tabla <- resultado
  tabla[is.na(tabla)] <- "-"
  print(tabla, row.names = FALSE, right = FALSE)
  if (length(errores)) {
    warning("No se instalaron:", paste0("\n", names(errores), ": ", errores, collapse = ""),
            call. = FALSE)
  }
  if (length(copias)) {
    warning("R carga estas copias en lugar de las de ", lib, ". Para usar las compartidas, b\u00f3rrelas:\n",
            paste(copias, collapse = "\n"), call. = FALSE)
  }
  invisible(resultado)
}
