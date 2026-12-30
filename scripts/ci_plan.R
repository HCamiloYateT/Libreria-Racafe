# El primer padre del merge de GitHub es la base exacta de la PR.
git <- function(args) {
  out <- system2("git", args, stdout = TRUE)
  if (!is.null(attr(out, "status"))) stop("Error al leer el árbol Git")
  out
}
packages <- c("racafeCore", "racafeGraph", "racafeBD", "racafeDrive",
              "racafeForecast", "racafeForms", "racafeShiny", "racafeMail")
fields <- function(pkg, keys) {
  desc <- read.dcf(file.path(pkg, "DESCRIPTION"))
  entries <- desc[1, intersect(keys, colnames(desc))]
  sub("[[:space:]]*[(].*$", "", trimws(unlist(strsplit(entries, ","))))
}
hard <- c("Imports", "Depends", "LinkingTo")
internal <- lapply(packages, function(p) intersect(fields(p, hard), packages))
for (i in seq_along(packages)) {
  stopifnot(all(internal[[i]] %in% packages[seq_len(i - 1L)]))
}
check <- packages
if (Sys.getenv("GITHUB_EVENT_NAME") == "pull_request") {
  files <- git(c("diff", "--name-only", "--no-renames", "HEAD^1", "HEAD"))
  code <- files[!grepl("(^|/)(README|NEWS)[.]md$|^docs/.*[.]md$", files)]
  touched <- unique(sub("/.*", "", code))
  if (all(touched %in% packages)) {
    check <- character()
    for (i in seq_along(packages)) {
      if (packages[i] %in% touched || any(internal[[i]] %in% check))
        check <- c(check, packages[i])
    }
  }
}
# Los ejemplos se analizan sin ejecutar escrituras ni llamadas de red.
for (path in git(c("ls-files", "'*.md'"))) {
  lines <- readLines(path, warn = FALSE)
  for (i in grep("^```[rR] *$", lines)) {
    end <- which(seq_along(lines) > i & grepl("^``` *$", lines))[1]
    if (is.na(end)) stop("Bloque R sin cerrar en ", path)
    tryCatch(parse(text = lines[seq.int(i + 1L, end - 1L)]),
             error = function(e) stop(path, " línea ", i, " ", conditionMessage(e)))
  }
}
deps <- unique(unlist(lapply(packages, fields, keys = c(hard, "Suggests"))))
external <- union(setdiff(deps, c("R", packages, "racafeModulos")),
                  c("sessioninfo", "rcmdcheck", "covr", "mockery", "RMySQL"))
stopifnot(all(grepl("^[A-Za-z][A-Za-z0-9.]*$", external)))
output <- c(paste0("check=", paste(check, collapse = " ")),
            paste0("install=", paste(packages, collapse = " ")),
            paste0("external=", paste(paste0("any::", external), collapse = ", ")))
cat(output, sep = "\n", file = Sys.getenv("GITHUB_OUTPUT"), append = TRUE)
