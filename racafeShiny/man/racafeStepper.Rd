\name{racafeStepper}
\alias{racafeStepper}
\alias{updateRacafeStepper}
\title{Mostrar y actualizar las etapas de un proceso}
\description{Crea un selector de etapas en Shiny y permite actualizarlo desde el servidor.}
\usage{
racafeStepper(inputId, steps, selected = NULL, selectable = TRUE,
  showProgress = FALSE, showPercent = FALSE, connections = NULL)

updateRacafeStepper(session = shiny::getDefaultReactiveDomain(), inputId,
  steps = NULL, selected = NULL, selectable = NULL, showProgress = NULL,
  showPercent = NULL, connections = NULL)
}
\arguments{
\item{inputId}{Identificador del control.}
\item{steps}{Data frame de etapas con columnas id y title.}
\item{selected}{Identificador de la etapa seleccionada.}
\item{selectable}{Permite seleccionar etapas.}
\item{showProgress}{Muestra la barra de progreso.}
\item{showPercent}{Muestra el porcentaje de avance.}
\item{connections}{Data frame con columnas from y to para etapas consecutivas.
Al actualizar, omita el argumento para conservar las conexiones o use NULL para retirarlas.}
\item{session}{Sesión activa de Shiny.}
}
\value{El constructor devuelve una etiqueta HTML. La actualización envía un mensaje
al control y devuelve el resultado de forma invisible.}
