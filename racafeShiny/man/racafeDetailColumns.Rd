\name{racafeDetailColumns}
\alias{racafeDetailColumns}
\alias{racafeDetailValue}
\title{Columnas compactas de datos por dimensión}
\usage{
racafeDetailColumns(sections, icons = NULL)
racafeDetailValue(value, type = c("text", "date", "number", "currency", "percent"),
                  digits = NULL, currency = NULL, symbol = "$")
}
\arguments{
\item{sections}{Lista nombrada de secciones, cada una con una lista nombrada de atributos.}
\item{icons}{Iconos Font Awesome por sección, en orden o identificados por nombre de sección.}
\item{value}{Vector de valores. Los valores múltiples se presentan en líneas independientes.}
\item{type}{Formato del valor. Use proporciones para porcentajes.}
\item{digits}{Número de decimales. Con NULL se elige según el formato.}
\item{currency}{Código de moneda opcional.}
\item{symbol}{Símbolo monetario.}
}
\description{
Presenta datos agrupados con los componentes de racafeForms. Los valores Date, numéricos
y de texto se formatean automáticamente. Las etiquetas Shiny se conservan como contenido.
}
\value{Contenido HTML para Shiny.}
\examples{
if (requireNamespace("racafeForms", quietly = TRUE)) {
  racafeDetailColumns(
    list(Producto = list(Unidad = c("GrainPro 70", "Sacos de 70 kilos"),
                        Peso = 19250, Creación = as.Date("2026-12-02")),
         Negociación = list(Valor = racafeDetailValue(12000, "currency", currency = "USD"))),
    icons = c("box", "coins")
  )
}
}
