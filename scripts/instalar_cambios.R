# Instala solo los paquetes Racafé con cambios en GitHub ----
# Uso, en una sesión de R nueva: Rscript scripts/instalar_cambios.R [--ver]
# --ver muestra qué se instalaría, sin instalar nada
# Si un repositorio es privado, requiere la variable de entorno GITHUB_PAT

# Configuración ----
# Repositorio de cada paquete, en orden de dependencia
libreria <- "HCamiloYateT/Libreria-Racafe"
repos <- c(racafeCore = libreria, racafeGraph = libreria, racafeBD = libreria,
           racafeDrive = libreria, racafeForecast = libreria, racafeShiny = libreria,
           racafeForms = libreria, racafeMail = libreria,
           racafeModulos = "HCamiloYateT/racafeModulos")
solo_ver <- "--ver" %in% commandArgs(trailingOnly = TRUE)

# Herramientas de instalación y lectura de la API
for (paquete in c("remotes", "jsonlite")) {
  if (!requireNamespace(paquete, quietly = TRUE)) install.packages(paquete, quiet = TRUE)
}

# Funciones ----
# Consulta la API de GitHub
consultar <- function(repo, ruta) {
  token <- Sys.getenv("GITHUB_PAT")
  conexion <- url(paste0("https://api.github.com/repos/", repo, "/", ruta),
                  headers = c(`User-Agent` = "R",
                              if (nzchar(token)) c(Authorization = paste("Bearer", token))))
  on.exit(close(conexion))
  jsonlite::fromJSON(paste(readLines(conexion, warn = FALSE), collapse = "\n"))
}

# Archivos de un repositorio en un commit, con la huella de su contenido
leer_archivos <- function(repo, commit) {
  arbol <- consultar(repo, paste0("git/trees/", commit, "?recursive=1"))$tree
  arbol <- arbol[arbol$type == "blob", ]
  stats::setNames(arbol$sha, arbol$path)
}

# Carpeta del paquete; NULL si ocupa todo el repositorio
carpeta <- function(paquete) if (repos[[paquete]] == libreria) paquete

# Archivos que afectan la instalación: excluye pruebas, documentos y README
filtrar <- function(archivos, paquete) {
  if (!is.null(carpeta(paquete))) {
    archivos <- archivos[startsWith(names(archivos), paste0(paquete, "/"))]
    names(archivos) <- substring(names(archivos), nchar(paquete) + 2)
  }
  archivos[!grepl("^(tests|docs)/|^README[.]md$", names(archivos))]
}

# Versión instalada; NA si el paquete no está
version <- function(paquete) {
  if (!nzchar(system.file(package = paquete))) return(NA_character_)
  as.character(utils::packageVersion(paquete))
}

# Commit de GitHub del paquete instalado; NULL si falta o tiene otro origen
commit_instalado <- function(paquete) {
  if (!is.na(version(paquete))) utils::packageDescription(paquete)$RemoteSha
}

# Indica si el paquete instalado difiere de la versión actual en GitHub
tiene_cambios <- function(paquete) {
  commit <- commit_instalado(paquete)
  if (is.null(commit)) return(TRUE)
  if (commit == commits[[repos[[paquete]]]]) return(FALSE)
  # Un commit que ya no existe impide comparar: se instala de nuevo
  instalados <- tryCatch(suppressWarnings(leer_archivos(repos[[paquete]], commit)),
                         error = function(e) NULL)
  is.null(instalados) ||
    !identical(filtrar(instalados, paquete), filtrar(actuales[[repos[[paquete]]]], paquete))
}

# Comparación ----
# El commit se fija al inicio para que cada repositorio se instale en una sola versión
commits <- sapply(unique(repos), function(repo) consultar(repo, "commits/main")$sha)
actuales <- Map(leer_archivos, names(commits), commits)
cambios <- vapply(names(repos), tiene_cambios, logical(1))
resultado <- data.frame(Paquete = names(repos), Antes = vapply(names(repos), version, ""),
                        Ahora = "", Estado = ifelse(cambios, "Pendiente", "Al día"))

# Instalación ----
# Un fallo no detiene los demás; al repetir el script se reintentan los pendientes
errores <- character()
for (paquete in names(repos)[cambios & !solo_ver]) {
  repo <- repos[[paquete]]
  detalle <- "no quedó instalado"
  tryCatch(withCallingHandlers(
    remotes::install_github(repo, subdir = carpeta(paquete), ref = commits[[repo]],
                            dependencies = NA, upgrade = "never", force = TRUE, quiet = TRUE),
    warning = function(w) {
      detalle <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  ), error = function(e) detalle <<- conditionMessage(e))
  # remotes informa algunos fallos solo como advertencia: se comprueba el commit instalado
  instalado <- identical(commit_instalado(paquete), commits[[repo]])
  if (!instalado) errores[paquete] <- detalle
  resultado$Estado[resultado$Paquete == paquete] <- if (instalado) "Instalado" else "Error"
}

# Resultado ----
resultado$Ahora <- vapply(resultado$Paquete, version, "")
resultado[is.na(resultado)] <- "-"
print(resultado, row.names = FALSE, right = FALSE)
if (length(errores)) {
  message(paste0("\n", names(errores), ": ", errores, collapse = ""))
  if (!interactive()) quit(status = 1)
}
