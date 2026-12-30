#' Gráfica de cascada corporativa
#' @param conceptos Vector de etiquetas únicas.
#' @param valores Importes de cada paso. Los subtotales se calculan a partir de los pasos previos.
#' @param medidas Secuencia de pasos absolute, relative o total.
#' @param unidad Etiqueta de la unidad en el eje y.
#' @return Gráfica Plotly.
#' @export
racafeWaterfallChart <- function(conceptos, valores, medidas, unidad = "") {
  tipos <- c("absolute", "relative", "total")
  if (!length(conceptos) || !is.character(conceptos) || anyNA(conceptos) || anyDuplicated(conceptos) ||
      !is.numeric(valores) || length(valores) != length(conceptos) || any(!is.finite(valores)) ||
      length(medidas) != length(conceptos) || any(!medidas %in% tipos)) {
    stop("La cascada requiere conceptos \u00fanicos, importes finitos y medidas v\u00e1lidas.", call. = FALSE)
  }
  etiquetas <- vapply(conceptos, function(x) paste(strwrap(x, width = 17L), collapse = "<br>"), character(1))
  grafica <- plotly::plot_ly(x = conceptos, y = valores, measure = medidas, type = "waterfall",
    increasing = list(marker = list(color = "#198754")),
    decreasing = list(marker = list(color = "#DA291C")),
    totals = list(marker = list(color = "#25658A")),
    connector = list(line = list(color = "#94A3B8", dash = "dot")),
    hovertemplate = "%{x}<br><b>%{y:,.2f}</b><extra></extra>")
  plotly::config(plotly::layout(grafica, showlegend = FALSE,
    xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = conceptos,
                 tickmode = "array", tickvals = conceptos, ticktext = etiquetas, tickangle = 0, automargin = TRUE),
    yaxis = list(title = unidad, automargin = TRUE)),
    displayModeBar = FALSE)
}
