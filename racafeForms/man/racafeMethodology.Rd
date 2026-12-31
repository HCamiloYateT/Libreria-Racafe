\name{racafeMethodology}
\alias{racafeMethodology}
\title{Metodología corporativa en un icono desplegable}
\usage{racafeMethodology(..., title = "Metodolog\u00eda", icon = "lightbulb",
  open = FALSE, align = c("right", "left"))}
\arguments{
\item{...}{Texto o etiquetas HTML con la metodología.}
\item{title}{Título del panel y descripción del icono.}
\item{icon}{Nombre de Font Awesome o un icono de Shiny.}
\item{open}{TRUE muestra inicialmente el contenido.}
\item{align}{Lado hacia el que se abre el panel; use \code{"left"} cerca del borde derecho de la página.}
}
\description{Icono que abre y cierra un panel con la metodología de una sección.}
\details{Usa details nativo y un solo listener por página para el clic por fuera. En pantallas angostas el panel ocupa todo el ancho.}
\value{Componente HTML con dependencia corporativa.}
\examples{
racafeMethodology(racafeNoticeList(c("Cumplimiento = real / presupuesto.", "Brecha = real - presupuesto.")))
}
