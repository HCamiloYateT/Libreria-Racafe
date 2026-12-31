# Librería Racafe

Seleccione el paquete según la tarea. Cada guía incluye un ejemplo y enlaza la referencia de sus dependencias.

| Paquete | Tarea | Dependencias internas |
| --- | --- | --- |
| [racafeCore](racafeCore/README.md) | Limpiar datos, validar campos y mantener paquetes | Ninguna |
| [racafeGraph](racafeGraph/README.md) | Crear gráficos y aplicar la identidad visual | racafeCore |
| [racafeBD](racafeBD/README.md) | Consultar MySQL y SQL Server y escribir en MySQL | racafeCore |
| [racafeDrive](racafeDrive/README.md) | Explorar OneDrive y SharePoint y transferir archivos Excel | racafeCore |
| [racafeForecast](racafeForecast/README.md) | Pronosticar series, estimar compras y analizar cestas | racafeCore |
| [racafeForms](racafeForms/README.md) | Crear formularios Shiny y seleccionar meses en un calendario | racafeCore |
| [racafeShiny](racafeShiny/README.md) | Construir paneles, tablas, indicadores y secuencias de pasos | racafeCore y racafeGraph |
| [racafeMail](racafeMail/README.md) | Preparar, previsualizar y enviar correos corporativos | Ninguna |

## Instalación

Use R ≥ 4.1 en una sesión limpia. Para repositorios privados configure `GITHUB_PAT` fuera del código. Revise los controladores de [bases de datos](racafeBD/README.md) si va a instalar racafeBD.

El siguiente bloque instala los ocho paquetes en orden. Para instalar solo algunos, conserve también sus dependencias internas en el mismo orden.

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
paquetes <- c("racafeCore", "racafeGraph", "racafeBD", "racafeDrive",
              "racafeForecast", "racafeForms", "racafeShiny", "racafeMail")
local <- FALSE
ref <- Sys.getenv("RACAFE_REF", "main")
for (pkg in paquetes) {
  if (local) {
    remotes::install_local(pkg, dependencies = NA, upgrade = "never")
  } else {
    remotes::install_github("HCamiloYateT/Libreria-Racafe", subdir = pkg,
                            ref = ref, dependencies = NA, upgrade = "never")
  }
}
stopifnot(all(vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)))
sapply(paquetes, function(pkg) as.character(packageVersion(pkg)))
```

- **GitHub**. Por defecto se usa `main`. Se instalan dependencias obligatorias. Las demostraciones pueden requerir paquetes opcionales.
- **Clon local**. Abra R en la raíz del clon y cambie `local` a `TRUE`. Se usan los archivos de trabajo.
- **Servidor**. Defina `RACAFE_REF` con el SHA completo aprobado antes de ejecutar el ejemplo desde GitHub. Use una biblioteca de R separada, verifique la carga con la cuenta del servicio y conserve la biblioteca anterior para revertir. El SHA fija este repositorio, pero las versiones de CRAN se gestionan aparte. Evite instalar o actualizar al arrancar la aplicación.

## Desarrollo y pruebas

Consulte `help(package = "racafeForms")` para listar funciones o `?racafeForms::racafeInputMonth` para ver argumentos. Para actualizar en desarrollo o publicar un proyecto nuevo, consulte [racafeCore](racafeCore/README.md).

Desde la raíz, con las dependencias de pruebas instaladas, ejecute `Rscript dev.R test` y `Rscript scripts/check_documentation.R`. Al cambiar una API actualice su ayuda, las pruebas y el NEWS del paquete. Consulte la [política de versiones](VERSIONING.md) y las [reglas de dependencias y cobertura](docs/dependency-policy.md).
