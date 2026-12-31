#' Publicar por primera vez un proyecto sin historial Git
#'
#' Trabaja en el directorio actual. La vista previa no modifica archivos ni
#' conecta con GitHub. No admite proyectos dentro de repositorios existentes.
#' Para publicar se necesita Git 2.28 o posterior, identidad configurada y un
#' repositorio de GitHub sin referencias. Si falla un paso se conserva el
#' estado local para inspeccionarlo con Git.
#'
#' @param repo_github URL HTTPS o SSH de GitHub, sin credenciales.
#' @param archivos Rutas relativas de archivos individuales revisados.
#' @param confirmar Solo TRUE inicia la publicacion.
#' @return Invisiblemente, el plan local o el entero cero si se publico.
#' @export
PushInicial <- function(repo_github, archivos = character(), confirmar = FALSE) {
  patron <- "^(https://github[.]com/|git@github[.]com:|ssh://git@github[.]com/)[A-Za-z0-9-]+/[A-Za-z0-9_][A-Za-z0-9._-]*$"
  if (!is.character(repo_github) || length(repo_github) != 1L || is.na(repo_github) ||
      !grepl(patron, repo_github)) {
    stop("Use una URL de GitHub sin credenciales en repo_github.", call. = FALSE)
  }
  if (!is.logical(confirmar) || length(confirmar) != 1L || is.na(confirmar))
    stop("confirmar debe ser TRUE o FALSE.", call. = FALSE)

  raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  ruta <- raiz
  repeat {
    marca <- file.path(ruta, ".git")
    if (file.exists(marca) || isTRUE(nzchar(Sys.readlink(marca), keepNA = TRUE)) ||
        (file.exists(file.path(ruta, "HEAD")) && dir.exists(file.path(ruta, "objects"))))
      stop("Ya existe un repositorio Git en esta carpeta o en una superior.", call. = FALSE)
    padre <- dirname(ruta)
    if (identical(padre, ruta)) break
    ruta <- padre
  }

  if (!is.character(archivos) || anyNA(archivos) ||
      any(grepl("(^/|[[:cntrl:]:\\\\]|//|/$|(^|/)([.][.]?|[.]git)(/|$))", archivos, ignore.case = TRUE)))
    stop("Use rutas relativas de archivos individuales.", call. = FALSE)
  if (any(grepl("(^|/)([.]ssh/|[.]Renviron$|[.]env([.]|$)|id_(rsa|ed25519)$)|[.](pem|key)$",
                archivos, ignore.case = TRUE)))
    stop("No incluya archivos de credenciales.", call. = FALSE)
  archivos <- unique(unname(archivos))
  for (archivo in archivos) {
    if (!utils::file_test("-f", archivo) || !identical(normalizePath(archivo, winslash = "/"),
                                                file.path(raiz, archivo)))
      stop("Archivo inexistente, directorio o enlace: ", archivo, call. = FALSE)
  }
  plan <- list(directorio = raiz, destino = repo_github, rama = "main", archivos = archivos)
  if (!confirmar) {
    print(plan)
    return(invisible(plan))
  }
  if (!length(archivos)) stop("Seleccione archivos antes de confirmar.", call. = FALSE)
  if (any(nzchar(Sys.getenv(c("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE",
                              "GIT_COMMON_DIR", "GIT_OBJECT_DIRECTORY")))))
    stop("Quite las variables Git que redirigen el proyecto.", call. = FALSE)
  git <- Sys.which("git")
  if (!nzchar(git)) stop("Instale Git 2.28 o posterior.", call. = FALSE)
  ejecutar <- function(paso, ...) {
    args <- c("--literal-pathspecs", paso, ...)
    salida <- suppressWarnings(system2(git, shQuote(args), stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(salida, "status")))
      stop("Fallo en git ", paso, ". Revise el estado local y el acceso al remoto.", call. = FALSE)
    salida
  }

  if (length(ejecutar("ls-remote", "--quiet", repo_github)))
    stop("El remoto debe estar vacio.", call. = FALSE)
  # Reservar .git sin reutilizar un directorio creado por otro proceso.
  if (!dir.create(file.path(raiz, ".git"), showWarnings = FALSE))
    stop("No se pudo crear un directorio Git nuevo.", call. = FALSE)
  ejecutar("init", "--initial-branch=main")
  ejecutar("add", "--", archivos)
  ejecutar("commit", "-m", "Primer commit")
  ejecutar("remote", "add", "origin", repo_github)
  ejecutar("push", "--set-upstream", "origin", "HEAD:refs/heads/main")
  message("Proyecto publicado en main.")
  invisible(0L)
}
