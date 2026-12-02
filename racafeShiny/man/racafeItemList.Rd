\name{racafeItemList}
\alias{racafeItemList}
\alias{racafeCollapsibleListItem}
\alias{racafeCompositionList}
\alias{racafeProcessList}
\title{Listas horizontales colapsables}
\usage{
racafeCollapsibleListItem(id, title, ..., subtitle = NULL, description = NULL,
                          marker = NULL, color = NULL, color_key = id,
                          metrics = NULL, steps = NULL, connections = NULL)
racafeItemList(id, items, title, subtitle = NULL, download = NULL, totals = NULL,
               total_title = "Total", total_subtitle = NULL)
racafeCompositionList(id, items, weights, title, subtitle = NULL, download = NULL,
                      totals = NULL, total_title = "Total", total_subtitle = NULL,
                      percent_digits = 1L, overview_title = NULL)
racafeProcessList(id, items, title, subtitle = NULL, download = NULL, totals = NULL,
                  total_title = "Total", total_subtitle = NULL)
}
\arguments{
\item{id}{Identificador estable. Aplique el namespace al ID del contenedor de lista.}
\item{title,subtitle,description}{Textos del encabezado.}
\item{...}{Contenido Shiny que se muestra al abrir una tarjeta.}
\item{marker}{Número o identificador opcional del marcador. Por defecto se usa la posición visual.}
\item{color}{Color reconocido por R. Por defecto se obtiene a partir de color_key.}
\item{color_key}{Clave de entidad. Utilice la misma en ambas listas para conservar el color.}
\item{metrics}{Indicadores nombrados.}
\item{steps,connections}{Etapas y conexiones opcionales de racafeStepper.}
\item{items}{Lista de elementos creados con racafeCollapsibleListItem.}
\item{download}{Botón Shiny opcional, asociado a un downloadHandler de la aplicación.}
\item{totals}{Indicadores nombrados de la fila final. La lista de composición puede sumar métricas numéricas completas.}
\item{total_title,total_subtitle}{Textos de la fila final.}
\item{weights}{Cantidades no negativas que componen el total, alineadas con items.}
\item{percent_digits}{Número de decimales para la participación.}
\item{overview_title}{Título opcional de una barra segmentada para abrir las tarjetas.}
}
\description{
Representa elementos expandibles con estilo compartido, indicadores y controles de expansión.
La variante de composición calcula la participación y la variante de procesos muestra un stepper por tarjeta.
}
\value{Descriptor para un elemento o contenedor HTML para una lista.}
\examples{
lineas <- list(
  racafeCollapsibleListItem("1", "Orgánico Excelso Rafael", marker = 1, metrics = c(Sacos = 80)),
  racafeCollapsibleListItem("3", "Rainforest Palermo", marker = 3, metrics = c(Sacos = 145))
)
racafeCompositionList("embarque", lineas, c(80, 145), "Líneas de embarque")
}
