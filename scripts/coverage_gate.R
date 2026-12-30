#!/usr/bin/env Rscript
# Sin --progressive el umbral solicitado es obligatorio para cada paquete.
args <- commandArgs(trailingOnly = TRUE)
progressive <- identical(args[1], "--progressive")
if (progressive) args <- args[-1]
if (length(args) < 2L) stop("Uso: coverage_gate.R [--progressive] <meta> <paquetes...>")
target <- as.numeric(args[1])
pkgs <- args[-1]
stopifnot(is.finite(target), target > 0, target <= 100, !anyDuplicated(pkgs))

measure <- function(root) {
  scores <- vapply(pkgs, function(pkg) {
    tryCatch({
      cov <- covr::package_coverage(path = file.path(root, pkg), quiet = FALSE)
      as.numeric(covr::percent_coverage(cov))
    }, error = function(e) {
      message(pkg, ": ", conditionMessage(e))
      NA_real_
    })
  }, numeric(1))
  print(round(scores, 2))
  invalid <- !is.finite(scores) | scores < 0 | scores > 100
  if (any(invalid)) stop("Cobertura inválida en ", root, ": ", paste(pkgs[invalid], collapse = ", "))
  round(scores, 2)
}

scores <- measure(".")
minimum <- setNames(rep(target, length(pkgs)), pkgs)
if (progressive) {
  floors <- read.csv("scripts/coverage_floor.csv", row.names = 1)
  stopifnot(setequal(rownames(floors), pkgs))
  minimum[] <- floors[pkgs, "minimum"]
  stopifnot(all(is.finite(minimum)), all(minimum > 0), all(minimum <= 100))
  base <- Sys.getenv("COVERAGE_BASE")
  if (nzchar(base)) {
    if (!dir.exists(base)) stop("No se encontró la base de la PR")
    if (file.exists(file.path(base, "scripts/coverage_floor.csv"))) {
      minimum <- pmax(minimum, measure(base))
    } else {
      message("Primera ejecución de la política progresiva. Se usan las referencias iniciales.")
    }
  }
}
report <- data.frame(paquete = pkgs, cobertura = scores, minimo = minimum,
                     falta_para_meta = pmax(0, target - scores))
print(report, row.names = FALSE)
summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary_file)) {
  cat(sprintf("### Cobertura de R (meta %.2f%%)", target),
      "|Paquete|Cobertura|Mínimo exigido|Puntos faltantes|", "|---|---:|---:|---:|",
      sprintf("|%s|%.2f%%|%.2f%%|%.2f|", pkgs, scores, minimum, report$falta_para_meta),
      file = summary_file, sep = "\n", append = TRUE)
}
below <- scores < minimum
if (any(below)) stop("Cobertura insuficiente: ", paste(pkgs[below], collapse = ", "))
