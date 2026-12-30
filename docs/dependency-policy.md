# Política de dependencias y reproducibilidad

## Objetivo
Asegurar que el monorepo tenga builds reproducibles y minimizar riesgo por cambios de terceros.

## Lockfile de desarrollo (`renv`)
- El repositorio mantiene `renv.lock` en la raíz para fijar versiones de paquetes del entorno de desarrollo/CI.
- Cada cambio en dependencias (alta, baja o actualización) debe ir acompañado por actualización explícita del lockfile.
- Comandos base:

```r
renv::restore()
renv::snapshot(prompt = FALSE)
```

## Política de actualización mensual
- Frecuencia: una ventana mensual de actualización (primera semana de cada mes).
- Flujo recomendado:
  1. `renv::update()` en rama dedicada.
  2. Ejecutar `R CMD check` + pruebas unitarias + pruebas de integración.
  3. Revisar changelogs de dependencias críticas.
  4. Publicar PR con resumen de impacto.

## Revisión de dependencias no usadas
- En cada PR, revisar que `Imports` y `Suggests` de cada `DESCRIPTION` correspondan a uso real.
- Dependencias que no se usan se deben remover para reducir superficie de mantenimiento y seguridad.
- Comando recomendado para auditoría manual por paquete:

```r
desc::desc_get_deps(file = "<paquete>/DESCRIPTION")
```

## Cobertura

El control de calidad exige que pasen las pruebas, la ayuda y R CMD check sin
errores ni advertencias. La admisión a CRAN queda fuera del flujo porque los
paquetes internos se distribuyen por GitHub.

La meta es 75 % por paquete para Core, BD, Drive, Graph, Forecast y Shiny.
Cada ejecución automática exige los mínimos registrados en
[`coverage_floor.csv`](../scripts/coverage_floor.csv). En una PR se exige además
igualar o superar la cobertura de cada paquete en la base, redondeada a dos
decimales. Si la base es anterior a la política, se usan las referencias iniciales.
Una medición ausente o fallida bloquea la ejecución. El resumen de Actions indica
cuántos puntos faltan para la meta. Al mejorar la cobertura, suba el mínimo
registrado para proteger también los cambios directos a main.

Para exigir 75 % en todos los paquetes, ejecute **CI de R** desde Actions con
la opción estricta activada o use este comando desde la raíz.

```sh
Rscript scripts/coverage_gate.R 75 racafeCore racafeBD racafeDrive racafeGraph racafeForecast racafeShiny
```
