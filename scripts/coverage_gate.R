#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L) stop("Uso: coverage_gate.R <minimo> <paquetes...>")
target <- as.numeric(args[1])
pkgs <- args[-1]
stopifnot(is.finite(target), target > 0, target <= 100, !anyDuplicated(pkgs))

measure <- function(root, packages) {
  scores <- vapply(packages, function(pkg) {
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
  if (any(invalid)) stop("Cobertura inválida en ", root, ": ", paste(packages[invalid], collapse = ", "))
  scores
}

scores <- measure(".", pkgs)
minimum <- setNames(rep(target, length(pkgs)), pkgs)
base <- Sys.getenv("COVERAGE_BASE")
if (nzchar(base)) {
  if (!dir.exists(base)) stop("No se encontró la base de la PR")
  compare <- pkgs
  # En la base de la PR 144, las 25 pruebas fallidas impiden medir Shiny.
  # La rama propuesta siempre debe pasar todas las pruebas y el mínimo del 75 %.
  if (identical(Sys.getenv("COVERAGE_BASE_SHA"), "c08a9bd0354271270a8c9c9746b056dca3251236")) {
    message("Base c08a9bd: sin medición previa para racafeShiny.")
    compare <- setdiff(compare, "racafeShiny")
  }
  if (length(compare)) minimum[compare] <- pmax(target, measure(base, compare))
}
report <- data.frame(paquete = pkgs, cobertura = scores, minimo = minimum,
                     margen = scores - minimum)
print(report, row.names = FALSE)
summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary_file)) {
  cat(sprintf("### Cobertura de R (meta %.2f%%)", target),
      "|Paquete|Cobertura|Mínimo exigido|Margen (pp)|", "|---|---:|---:|---:|",
      sprintf("|%s|%.2f%%|%.2f%%|%.2f|", pkgs, scores, minimum, report$margen),
      file = summary_file, sep = "\n", append = TRUE)
}
below <- scores + 1e-8 < minimum
if (any(below)) stop("Cobertura insuficiente: ", paste(pkgs[below], collapse = ", "))
