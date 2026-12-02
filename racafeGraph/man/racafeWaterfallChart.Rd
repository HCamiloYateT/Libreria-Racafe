\name{racafeWaterfallChart}
\alias{racafeWaterfallChart}
\title{Gráfica de cascada corporativa}
\usage{
racafeWaterfallChart(conceptos, valores, medidas, unidad = "")
}
\arguments{
\item{conceptos}{Vector de etiquetas únicas.}
\item{valores}{Importes finitos por paso.}
\item{medidas}{Vector de pasos absolute, relative o total.}
\item{unidad}{Etiqueta de unidad para el eje y.}
}
\description{Representa un valor inicial, contribuciones positivas y negativas y subtotales.}
\value{Gráfica Plotly.}
