\name{racafeHint}
\alias{racafeHint}
\title{Ayuda corporativa al pasar el cursor}
\usage{racafeHint(..., icon = "info", label = "Ver explicaci\u00f3n",
  align = c("right", "left"))}
\arguments{
\item{...}{Texto o etiquetas HTML con la explicación.}
\item{icon}{Nombre de Font Awesome o un icono de Shiny.}
\item{label}{Descripción del botón para lectores de pantalla.}
\item{align}{Lado hacia el que se abre el panel; use \code{"left"} cerca del borde derecho de la página.}
}
\description{Botón circular rojo que muestra una explicación al pasar el cursor o al recibir el foco.}
\details{Funciona solo con CSS: no registra listeners ni requiere inicialización en contenido dinámico.}
\value{Componente HTML con dependencia corporativa.}
\examples{
racafeHint("Cuenta cada pedido en el mes de su factura.", align = "left")
}
