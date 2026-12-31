# racafeShiny

Construir paneles, tablas, indicadores y secuencias de pasos.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
racafeShiny::ListarFormatos()
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Formatear números | `ListarFormatos()`, `FormatearNumero()`, `FormatoD3()`, `FormatoJS()` |
| Crear tablas | `gt_minimal_style()`, `racafeCompactTable()`, `racafeTableVancouver()`, `racafeTableNote()` |
| Mostrar el progreso | `racafeStepper()`, `updateRacafeStepper()`, `racafeTimeline()`, `updateRacafeTimeline()` |
| Indicar carga inicial o durante un cálculo | `racafePreloader()`, `racafeLoaderUI()`, `racafeLoader()`, `racafeOverlayLoader()`, `racafeUpdateOverlayLoader()` |
| Mostrar detalles | `racafeCollapsible()`, `racafeListGroup()`, `racafeListItem()`, `racafeDetailColumns()` |
| Renderizar resultados | `racafeRenderUI()`, `racafeRenderPlot()`, `racafeRenderPlotly()` |

## Uso y configuración

La [convención numérica](../docs/numeric-separators.md) usa coma para miles y punto decimal. Si también carga racafeForms, indique el paquete al llamar a `racafeModalFooter()`. Para un calendario mensual use [racafeForms](../racafeForms/README.md).

La demostración `racafeShiny::racafeDemoPreloaders()` requiere bs4Dash ≥ 2.3, racafeForms ≥ 0.8.0 y acceso HTTPS a Compartido. Para integrar los KPI de racafeModulos use la versión 0.3.0 o posterior.

Consulte los [componentes](docs/ui-components.md), las [tablas Vancouver](../docs/tables/vancouver.md), el [menú](../docs/navbar/README.md) y las [pruebas de navegador](tests/browser/README.md).

Consulte la referencia completa con `help(package = "racafeShiny")`.
