# ============================================================
# racafeCore — Inicializacion del paquete
# Helpers internos
# ============================================================

# ---- Helper interno compartido por todo el ecosistema ----
# No exportado: cada paquete hijo lo copia en su propio 00_init.R
.check_pkg <- function(pkg, modulo = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf(
      "El paquete '%s' es requerido%s.\nInstalar con: install.packages('%s')",
      pkg,
      if (!is.null(modulo)) sprintf(" para '%s'", modulo) else "",
      pkg
    ), call. = FALSE)
  }
}
