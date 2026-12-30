# racafeShiny

Componentes de presentación para aplicaciones Shiny: formatos numéricos, estilos
de tablas `gt`, inputs, botones, sidebars, modales y un módulo de KPI. Depende de
`racafeCore` y `racafeGraph`.

## Instalación

Requiere **R >= 4.1.0**. Instale `remotes` una sola vez si no está disponible:

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
```

Instale primero las dependencias internas, en el orden del ejemplo.

### Desde GitHub

```r
repo <- "HCamiloYateT/Libreria-Racafe"
remotes::install_github(repo, subdir = "racafeCore", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeGraph", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeShiny", dependencies = NA, upgrade = "never")
```

### Desde un clon local

Ejecute desde la raíz de `Libreria-Racafe`, donde están las carpetas de los paquetes:

```r
remotes::install_local("racafeCore", dependencies = NA, upgrade = "never")
remotes::install_local("racafeGraph", dependencies = NA, upgrade = "never")
remotes::install_local("racafeShiny", dependencies = NA, upgrade = "never")
```

`dependencies = NA` instala las dependencias obligatorias; `upgrade = "never"`
evita actualizar otros paquetes ya instalados. Para herramientas de desarrollo,
pruebas y acceso a repositorios privados, consulte la [guía general](../README.md#instalación).

Compruebe la instalación:

```r
library(racafeShiny)
packageVersion("racafeShiny")
```

## Formatos y texto

```r
library(racafeShiny)

FormatearNumero(1250000, "dinero")
FormatearNumero(0.85, "porcentaje", meta = 0.80)
FormatearTexto("Meta alcanzada", color = "#28B78D", negrita = TRUE)

FormatoD3("dinero")
FormatoJS("porcentaje")
FormatoHOT("numero")

col_kpi(c(0.70, 0.92, 1.05))
chr_kpi(c(0.70, 0.92, 1.05))
col_num(1:5)
```

`DefinirFormato()` y `ObtenerFormato()` administran el registro de formatos del
paquete. `FormatrearTexto()` se mantiene como alias de compatibilidad para el
nombre correcto `FormatearTexto()`.

## Tablas `gt`

```r
ventas <- data.frame(
  region = c("Norte", "Sur"),
  cumplimiento = c(0.92, 1.04),
  variacion = c(-0.03, 0.08)
)

ventas |>
  gt::gt() |>
  gt_minimal_style() |>
  gt_pct_style(cumplimiento) |>
  gt_var_style(variacion) |>
  gt_sign_style(variacion)

gt_mensaje_vacio("Sin resultados para los filtros aplicados")
```

`gt_color_columns()` aplica un color fijo a columnas seleccionadas. Los helpers
devuelven objetos `gt_tbl`, por lo que se pueden encadenar con funciones de `gt`.

## Inputs y botones

```r
# Dentro de una UI de Shiny:
InputNumerico("meta", "Meta mensual", value = 1e6, dec = 0)

ListaDesplegable(
  "region", "Región",
  choices = c("Norte", "Sur", "Centro"),
  multiple = TRUE
)

BotonesRadiales(
  "periodo", "Periodo",
  choices = c("Mensual", "Trimestral", "Anual")
)

InputFecha("fecha", "Fecha")
InputMes("mes", "Mes")
BotonEstado("activar", "Activar")
Boton("guardar", label = "Guardar", icono = "floppy-disk")
BotonDescarga(
  "exportar", label = "Exportar", icono = "file-excel", title = "Exportar"
)
```

## Cajas de valor y módulo KPI

`CajaValor()` crea un componente estático. Para valores reactivos use el par
`racafeModulos::cajaValor_ui()` / `racafeModulos::cajaValor_server()` (racafeModulos >= 0.3.0):

```r
ui <- shiny::fluidPage(
  racafeModulos::cajaValor_ui("kpi_ventas", icono = "dollar-sign", texto = "Ventas")
)

server <- function(input, output, session) {
  ventas <- shiny::reactive(1250000)

  modulo <- racafeModulos::cajaValor_server(
    id = "kpi_ventas",
    valor_r = ventas,
    formato = "dinero",
    meta = 1000000
  )

  shiny::observeEvent(modulo$click_detalle(), {
    mostrarModal(
      "Contenido del detalle",
      titulo = "Detalle de ventas",
      tamano = "subventana3"
    )
  })
}

shiny::shinyApp(ui, server)
```

Los nombres anteriores en `racafeShiny` siguen exportados como alias de compatibilidad.
La implementación del módulo vive en `racafeModulos`; no hay un import obligatorio inverso.
Instale `racafeModulos >= 0.3.0` antes de utilizar estos alias.

## Otras utilidades

- `SidebarItemWrap()` adapta contenido para una barra lateral.
- `CajaIco()` crea una caja con icono.
- `DefinirColumnaHtml()`, `FormatearFila()` y `ObtenerReglaFila()` ayudan a
  construir tablas con HTML y reglas por fila.
- `mostrarModal()` acepta los tamaños corporativos `ventana`, `subventana1` a
  `subventana5` y `aviso`; las clases visuales deben existir en el CSS de la app.

Consulte `help(package = "racafeShiny")` y la ayuda de cada función para revisar
todos los argumentos disponibles.

## Ayuda en RStudio

```r
help(package = "racafeShiny")
help("racafeShiny-package", package = "racafeShiny")
```

El índice permite abrir la ayuda de cada función, con su sintaxis, argumentos y
valor de retorno. También puede usar `?racafeShiny::nombre_de_funcion`, sustituyendo
`nombre_de_funcion` por el nombre real, o pulsar **F1** sobre una función en RStudio.
Si actualiza desde una versión sin ayuda, reinstale el paquete y reinicie R.
Consulte la [guía general de ayuda](../README.md#ayuda-de-las-funciones-en-rstudio).

## Separadores numéricos

Los formatos numéricos predeterminados usan punto decimal y coma de miles: **1,234.56**.
Los valores reactivos siguen siendo numéricos; no convierta el texto formateado con
`as.numeric()` sin retirar antes los separadores de miles. Las fechas conservan su formato.

## Preloaders animados (1.7.0)

`racafePreloaderAnimado(gif, text, tiempo)` devuelve la lista `html` y `color` compatible con bs4Dash y waiter.
La tarjeta muestra el sello a 60 px y el texto con puntos suspensivos animados.
Aparecen uno, dos y tres puntos en un ciclo de 1,5 segundos. El texto permanece centrado.
El contador de minutos y segundos aparece debajo solo con `tiempo = TRUE`. Al activar movimiento reducido
se utiliza el sello fijo y los tres puntos permanecen visibles.

```r
racafeShiny::racafePreloaderAnimado("inicio", "Cargando aplicación")
racafeShiny::racafePreloaderAnimado("img/proceso.gif", "Procesando", tiempo = TRUE)
```

### Mostrar la tarjeta al pulsar un botón

```r
tarjeta <- racafeShiny::racafePreloaderAnimado("sincronizar", "Sincronizando pedidos", tiempo = TRUE)

ui <- shiny::fluidPage(
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = FALSE, triggers = c(sincronizar = "btn_sync"),
                             animaciones = list(sincronizar = tarjeta)),
  shiny::actionButton("btn_sync", "Sincronizar")
)

server <- function(input, output, session) {
  shiny::observeEvent(input$btn_sync, {
    Sys.sleep(4) # Sustituir por la operación real.
  })
}

shiny::shinyApp(ui, server)
```

El botón necesita un observador en el servidor. La tarjeta aparece con el clic y desaparece cuando Shiny vuelve
a estar inactivo. Los puntos y el tiempo transcurrido siguen activos durante el trabajo síncrono.
Para usarla al arrancar, asigne la tarjeta a `inicio` en `animaciones` y active `startup`.
La clave `calculando` controla la espera genérica si `busy = TRUE`. Las operaciones sin tarjeta conservan
la presentación anterior. Para módulos, pase `ns = ns` e indique los IDs locales.

### Catálogo local

| N.º | Clave | Texto predeterminado |
|---|---|---|
| 01 | inicio | Inicializando aplicación |
| 02 | general | Cargando |
| 03 | modulo | Cargando módulo |
| 04 | consultar | Consultando información |
| 05 | actualizar | Actualizando información |
| 06 | procesar | Procesando información |
| 07 | calculando | Realizando cálculos |
| 08 | validar | Validando información |
| 09 | guardar | Guardando información |
| 10 | cargar | Cargando archivo |
| 11 | descargar | Descargando archivo |
| 12 | generar | Generando documento |
| 13 | enviar | Enviando correo electrónico |
| 14 | ia | Ejecutando inteligencia artificial |
| 15 | sincronizar | Sincronizando información |

Se admite el número, la clave o el nombre base del recurso, por ejemplo `15`, `"sincronizar"` o
`"synchronizing_data"`. Una ruta con extensión se interpreta como un archivo propio. Copie el archivo en
`www/img/` para referenciarlo como `"img/mi-animacion.gif"`. También se admiten URL HTTPS y archivos WebP.
Los puntos se añaden automáticamente. `tiempo = FALSE` oculta el reloj.

### bs4Dash, control manual y demostración

En `bs4Dash::dashboardPage()`, use `preloader = racafeShiny::racafePreloaderAnimado(1)`.
Incluya `racafeShiny::racafeLoaderUI(startup = FALSE, busy = FALSE)` en el cuerpo para cargar los recursos
sin duplicar la espera. Con esa misma configuración puede usar un objeto manual en el servidor.

```r
espera <- racafeShiny::racafeLoader(session, preloader = tarjeta)
espera$show()
# Al resolver o rechazar la tarea asíncrona
espera$hide()
```

Un cambio de tarjeta mediante `espera$update(otra_tarjeta$html)` reinicia el reloj.
Para operaciones síncronas largas se recomienda el botón del primer ejemplo.
La demo usa la plantilla [APP_SINGLE](https://github.com/HCamiloYateT/PlantillaBs4Dash/tree/ee57859501b13fd635221d9b8ff44f2ecb4c2174/APP_SINGLE)
con una sola vista y sin paneles laterales. Requiere `bs4Dash` >= 2.3.0 y `racafeForms` >= 0.8.0.
Los estilos, scripts y logos de [Compartido](https://github.com/HCamiloYateT/Compartido) se leen por HTTPS al iniciar.
Para trabajar sin conexión, configure `options(racafeForms.shared_path = "ruta/a/Compartido")` antes de abrir la demo.

Elija una de las 15 animaciones, personalice el texto y el contador y pruébela durante cuatro segundos.
En «Cómo integrarlo en Shiny» puede copiar el ejemplo completo o descargarlo como `app.R`.
El botón muestra la tarjeta y `later::later()` programa el cierre a los cuatro segundos sin bloquear otras sesiones.
En una aplicación real, cierre la tarjeta al terminar la operación, también en caso de error.

```r
racafeShiny::racafeDemoPreloaders()
```

## Loaders corporativos (1.2.0)

Los loaders usan `waiter`, recursos locales y el logo corporativo `logo2.png` incluido
en el paquete. Funcionan sin Compartido, CDN ni acceso a internet. El logo aparece
encima del mensaje, conserva sus proporciones y cabe en móvil. Todas las operaciones
comparten tarjeta blanca, texto oscuro y animación roja; se respeta movimiento reducido.

| `type` | Mensaje predeterminado |
| --- | --- |
| inicio | Cargando aplicación… |
| actualizar | Actualizando información… |
| consultar | Consultando información… |
| calculando | Procesando cálculos… |
| guardar | Guardando información… |
| enviar | Enviando información… |
| generar | Generando documento… |
| descargar | Preparando descarga… |
| validar | Validando información… |
| importar | Importando información… |
| eliminar | Eliminando registro… |
| sincronizar | Sincronizando información… |

### API pública

```r
racafePreloader(type = "inicio", text = NULL, logo = NULL, show_logo = TRUE)
racafeLoaderUI(startup = TRUE, busy = TRUE, triggers = NULL, ns = NULL,
               logo = NULL, show_logo = TRUE)
racafeLoader(session = shiny::getDefaultReactiveDomain(), type = "inicio", text = NULL,
             logo = NULL, id = NULL, ns = NULL, show_logo = TRUE)
```

`text` permite personalizar el mensaje; se muestra como texto escapado. `logo = NULL`
ahora utiliza el logo corporativo local. Para cambiarlo indique una ruta o URL; si la
imagen falla, se intenta el logo local y la operación sigue funcionando. Para ocultarlo
use `show_logo = FALSE`. Los argumentos anteriores mantienen su posición; los tipos
`inicio`, `actualizar` y `calculando` conservan su funcionamiento y actualizan sus textos.
`waiter` sigue siendo la única dependencia del motor de loaders.

### Activación inmediata y módulos

```r
# Dentro del body de Shiny o bs4Dash:
racafeShiny::racafeLoaderUI(
  startup = FALSE, busy = TRUE,
  triggers = c(consultar = "consultar_firmas-actualizar",
               guardar = "crear_firma-crear_confirmado",
               enviar = "crear_firma-envio_confirmado",
               validar = "crear_masiva-revisar",
               enviar = "crear_masiva-confirmar_envio")
)
```

Los nombres repetidos de `triggers` son válidos. Puede usar IDs completos como arriba,
o IDs locales con `ns = ns`; no se duplica el namespace. Los vectores sin nombres
usan `calculando`. Incluya la configuración una vez en el body; los recursos se deduplican.
Los botones deben producir una acción en el servidor para que haya un ciclo busy/idle.

El clic activa el loader **en el navegador antes de enviar la acción**. `startup` cubre
la carga inicial y `busy` detecta actividad de Shiny. El automático cierra en idle,
error controlado y desconexión, y cede si ya existe un waiter. No cierra modales ni
notificaciones; al terminar desaparece y deja visibles los avisos de la operación.
Los loaders corporativos explícitos se limpian también al desconectar.

### Objetos por sesión y contenedor

```r
loader <- racafeShiny::racafeLoader(session, type = "consultar", id = "tabla_solicitudes")
loader$show()
loader$update(racafeShiny::racafePreloader("consultar", "Consultando solicitudes…")$html)
loader$hide()
```

El ID debe corresponder a un contenedor HTML existente. Dentro de un módulo se aplica
`session$ns` una sola vez; sin `id` se cubre la pantalla. Los objetos encapsulan
`waiter::Waiter`, fijan la sesión por método y ofrecen `show()`, `update(html)` y `hide()`.
No los comparta globalmente entre usuarios. `update()` recibe HTML de confianza;
use `racafePreloader()` para generar mensajes escapados.

Proteja el cierre explícito con `on.exit(loader$hide(), add = TRUE)` dentro de la función
que ejecuta la operación, o con `tryCatch(..., finally = loader$hide())`. Para promesas
cierre tanto al resolver como al rechazar; no use `on.exit()` en una función que solo
agenda el trabajo. `busy = FALSE` permite trabajar únicamente con objetos explícitos.

**Límite de Shiny:** `$show()` seguido inmediatamente de un cálculo síncrono puede no
llegar al navegador a tiempo; use `triggers` para ese caso. La animación no convierte
la operación en asíncrona ni permite enviar avances mientras R está bloqueado.
No se implementa `setProgress()` en esta versión: no se simulan porcentajes por registro.
Para progreso real el trabajo debe proporcionar avances y devolver el control al bucle
de eventos; el loader actual permite actualizar mensajes en esas oportunidades.

### Integración con el preloader de bs4Dash

```r
# En bs4Dash::dashboardPage():
preloader <- racafeShiny::racafePreloader("inicio", "Cargando autorización de datos…")
# En dashboardBody(), para el resto de operaciones:
recursos <- racafeShiny::racafeLoaderUI(startup = FALSE, triggers = c(guardar = "guardar"))
```

El preloader devuelve la lista `html`/`color` que espera bs4Dash. Use `startup = FALSE`
cuando bs4Dash ya controla el inicio. También se detecta un waiter existente para evitar
superponer el automático incluso si una aplicación dejó `startup = TRUE`.

### Actualización y demo

```r
remotes::install_github("HCamiloYateT/Libreria-Racafe", subdir = "racafeShiny",
                        dependencies = NA, upgrade = "never")
# Mientras la ampliación esté pendiente de integrar, añada:
# ref = "codex/shiny-loader-operations"
```

Reinicie la sesión de R y la aplicación tras actualizar. El motor no añade dependencias
obligatorias nuevas. La demo admite `readxl` para importar Excel, `racafeForms` para
mostrar `racafeNotify()` al finalizar y `bs4Dash` para ese layout; son dependencias opcionales.
Sin `readxl` la importación XLSX informa el requisito y cierra el loader; CSV usa R base.

```r
shiny::runApp(system.file("examples", "loaders.R", package = "racafeShiny"))
# Para bs4Dash, antes de ejecutar:
Sys.setenv(RACAFE_LOADER_BS4DASH = "1")
# Para probar también su preloader inicial nativo:
Sys.setenv(RACAFE_LOADER_PRELOADER = "1")
```

La demo incluye dos módulos, tabla local, consulta, actualización, guardado en memoria,
validación/importación de archivos, correo simulado, PDF real y preparación de descarga,
error controlado y operaciones consecutivas. No envía correos ni modifica bases de datos.
Los bloqueos intencionales con `Sys.sleep()` sirven exclusivamente para la demostración.
Vea el [informe de validación de 1.2.0](docs/loaders-1.2.0.md).

## Componentes UI de detalle (desarrollo, sin publicar)

```r
racafeShiny::racafeCollapsible(
  id = ns("detalle_pedidos"), title = "Detalle de pedidos, lotes y fechas", open = FALSE,
  shiny::tableOutput(ns("pedidos")), icon = "list", color = "#DA291C"
)
# Dentro de moduleServer: use ID local o el ID con namespace de la misma sesión.
racafeShiny::racafeUpdateCollapsible(session, "detalle_pedidos", open = TRUE)
```

`racafeCollapsible(id, title, open = FALSE, ..., icon = NULL, color = "#DA291C", class = NULL)`
usa HTML `details`/`summary`. El triángulo rojo apunta a la derecha al cerrar y hacia
abajo al abrir; Enter/Espacio y el foco del navegador funcionan sin dependencias externas.
`input$detalle_pedidos` es lógico. El binding propio sincroniza el estado y comunica
visibilidad a Shiny para reanudar tablas, gráficos y outputs suspendidos al ocultarse.
No reconstruye el contenido ni cambia el estado de los controles incluidos.

`color` admite nombres de R o hexadecimal; `icon` acepta nombre Font Awesome o etiqueta.
El título es texto escapado. `...` admite UI arbitraria y `class` añade clases al contenedor.

```r
shiny::showModal(shiny::modalDialog(
  title = "Información comercial", "Contenido o módulo hijo",
  footer = racafeShiny::racafeModalFooter(cerrar = FALSE, acciones = shiny::tagList(
    racafeForms::racafeButtonCancel("cancelar", "Cancelar", ns = ns),
    racafeForms::racafeButtonSave("guardar", "Guardar", ns = ns)
  ))
))
# En observers separados de cancelar y guardar, llame a shiny::removeModal(session).
```

`racafeModalFooter(cerrar = TRUE, acciones = NULL, ..., texto_cerrar = "Cerrar")` reutiliza
la estructura y botones de racafeForms, que debe estar instalado. El cierre nativo no
guarda ni emite un evento personalizado; para Cancelar/Guardar con eventos use IDs y
`cerrar = FALSE`. Puede añadir Confirmar o cualquier otro `racafeButton()` a `acciones`.
Se mantiene alineación derecha, separación de 8 px y altura compacta uniforme.
No se alteran botones Bootstrap ni pies de modal ajenos al contenedor corporativo.

**Nombres homónimos:** racafeForms ya exporta `racafeModalFooter(..., left, center, right)`.
Las firmas son distintas: use siempre `racafeShiny::racafeModalFooter()` para este
adaptador o `racafeForms::racafeModalFooter()` para el helper anterior, evitando depender
del orden de `library()`. Los helpers/modal existentes no cambian de apariencia por defecto.

La demo completa se distribuye en racafeModulos, `inst/examples/componentes-ui.R`, junto
con TarjetaUI/Tarjeta. Las instrucciones, archivos modificados y límites de validación
están en [Componentes UI de detalle](docs/ui-components.md). No se cambió la versión del
paquete ni se publicó una versión: instale la copia de revisión para usar las APIs nuevas.

## Componentes de navbar y detalle (1.3.0)

Listas seleccionables, grupos, tablas compactas gt/HTML y overlay por contenedor; reutiliza estilos y loaders existentes.

Consulta la [guía de instalación, compatibilidad y migración](../docs/navbar/README.md).
La ayuda de cada función está disponible con `?nombreFuncion` en RStudio.

## Tabla Vancouver (1.4.0)

`racafeTableVancouver()` devuelve un `gt_tbl` con fondo neutro, sin cuadrícula y con una línea roja
inferior de encabezado de 1px. Texto a la izquierda y cifras a la derecha. Reconoce Total en la primera
celda o en el encabezado visible de columna, sin calcular ni añadir totales.

```r
datos <- data.frame(Producto = c("Café", "Total"), Cantidad = c(2, 2), Total = c(1234.56, 1234.56))
racafeShiny::racafeTableVancouver(datos, header_color = "#DA291C", header_width = 1,
  align = c(Cantidad = "center"), min_width = "600px")
```

Se pueden configurar fondo, sombreado/borde de totales, etiquetas, alineación por columna, espaciado,
decimales, anchos, altura y notas. `decimals = NULL` conserva la presentación recibida; los textos se escapan.
La tabla ocupa el contenedor y el ancho mínimo habilita scroll horizontal en Shiny. No modifica estilos
ni resultados de funciones anteriores. [Guía y ejemplos](../docs/tables/vancouver.md).

### Conexiones en `racafeStepper()`

El argumento opcional `connections` recibe un data frame con una fila por par consecutivo de etapas.
Las columnas de texto `from` y `to` identifican las etapas. Se pueden añadir `title`, `value`, `unit`,
`target`, `description`, `status`, `color`, `style` (`solid` o `dashed`) y `tooltip`.
Las conexiones controlan su propia apariencia. Los marcadores siguen mostrando el estado de cada etapa.
`updateRacafeStepper()` conserva las conexiones si se omite el argumento y las retira con `connections = NULL`.
