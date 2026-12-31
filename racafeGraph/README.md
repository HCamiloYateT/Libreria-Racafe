# racafeGraph

Crear gráficos y aplicar la identidad visual.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
paleta <- racafeGraph::ColoresRacafe(4)
barplot(c(12, 18, 10, 15), col = paleta)
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Obtener paletas | `ColoresRacafe()`, `ColoresGreenBlue()` |
| Aplicar estilos | `tema_racafe_ggplot()`, `tema_racafe_plotly()`, `aplicar_tipografia_plotly()` |
| Añadir referencias | `vline()`, `hline()` |
| Mostrar distribuciones, flujos y cambios | `ImprimirDensidad()`, `ImprimirAnillo()`, `ImprimeSankey()`, `racafeWaterfallChart()` |

## Uso y configuración

`ColoresRacafe()` admite hasta diez colores. Use el tema que corresponda al motor del gráfico. Consulte `?racafeGraph::racafeWaterfallChart` para preparar los datos de una cascada.

Consulte la referencia completa con `help(package = "racafeGraph")`.
