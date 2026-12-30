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

Se exige un mínimo del 75 % en cada uno de los seis paquetes originales.
En cada PR se compara además la cobertura por paquete con su base. Una mejora
en otra librería no compensa una caída. Una medición ausente en el código
propuesto bloquea la ejecución. El resumen de Actions muestra el margen
en puntos porcentuales sobre el mínimo exigido.

Para comprobar el mínimo desde la raíz, use el siguiente comando.

```sh
Rscript scripts/coverage_gate.R 75 racafeCore racafeBD racafeDrive racafeGraph racafeForecast racafeShiny
```
