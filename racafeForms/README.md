# racafeForms

Crear formularios Shiny y seleccionar meses en un calendario.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
library(shiny)
ui <- fluidPage(
  racafeForms::racafeInputMonth("mes", "Mes de consulta"),
  textOutput("seleccion")
)
server <- function(input, output, session) {
  output$seleccion <- renderText(as.character(req(input$mes)))
}
shinyApp(ui, server)
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Elegir año y mes | `racafeInputMonth()`, `racafeUpdateMonth()` |
| Elegir fechas y rangos | `racafeInputDate()`, `racafeInputDateTime()`, `racafeInputDateRange()` |
| Capturar y actualizar opciones | `racafeInputSelect()`, `racafeUpdateSelect()`, `racafeInputSwitch()`, `racafeUpdateSwitch()` |
| Validar campos y archivos | `racafeValidateForm()`, `racafeShowValidation()`, `racafeInputFile()`, `racafeValidateInputFile()` |
| Componer el formulario | `racafeForm()`, `racafeFormGroup()`, `racafeFormFooter()`, `racafeResetForm()` |
| Confirmar y notificar | `racafeModal()`, `racafeConfirmAction()`, `racafeNotify()`, `racafeRemoveNotify()` |

## Uso y configuración

El selector mensual normaliza la fecha al primer día del mes. Para cambiarla desde el servidor use `racafeForms::racafeUpdateMonth(session, "mes", value = as.Date("2026-05-01"))`. En módulos pase `ns = ns` al control y el ID local a la actualización.

Con `bs4Dash` instalado, ejecute `racafeForms::racafeFormsGallery()` para explorar los controles. Para cargar recursos externos de Compartido, compruebe que `version` en `racafeSharedAssets()` coincida con `ASSETS_VERSION`.

Consulte la [galería](docs/gallery.md), la [matriz de componentes](docs/component-matrix.md), la [validación de selectores](docs/select-validation.md), los [modales](docs/modal-controlbar.md) y el [ejemplo de migración](docs/migration/README.md).

Consulte la referencia completa con `help(package = "racafeForms")`.
