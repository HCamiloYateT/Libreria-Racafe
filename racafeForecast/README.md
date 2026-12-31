# racafeForecast

Pronosticar series, estimar compras y analizar cestas.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
set.seed(123)
serie <- data.frame(
  fecha = seq(as.Date("2022-01-01"), by = "month", length.out = 48),
  ventas = 100 + 1:48 + rnorm(48, 0, 3)
)
pron <- racafeForecast::Pronosticar(serie, valor_cols = "ventas", h_periods = 12)
racafeForecast::PronMetricas(pron)
mejor <- racafeForecast::PronSeleccionar(pron)
racafeForecast::PronMensual(mejor)
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Imputar y pronosticar | `aplicar_imputacion()`, `Pronosticar()` |
| Comparar y elegir por menor RMSE por columna | `PronMetricas()`, `PronSeleccionar()` |
| Extraer resultados | `PronSerie()`, `PronMensual()`, `PronPatronMes()` |
| Estimar compras futuras | `AjustarBGNBD()`, `PredecirBGNBD()` |
| Analizar asociaciones | `ConjuntosFrecuentes()`, `MetricasAsociacion()`, `ReglasAsociacion()`, `ValidarReglasAsociacion()` |

## Uso y configuración

Ordene las fechas y mantenga una frecuencia regular. Para BG/NBD prepare `Frecuencia`, `tx` y `T` en las unidades indicadas en `?racafeForecast::AjustarBGNBD`. Para asociaciones identifique cada compra con `Cesta` y cada producto con `Item`.

Consulte la referencia completa con `help(package = "racafeForecast")`.
