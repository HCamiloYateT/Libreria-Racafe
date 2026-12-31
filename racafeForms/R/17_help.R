# Ayudas contextuales corporativas ----

# Panel flotante compartido por la ayuda al pasar el cursor y por la metodología. El icono mide lo mismo que la letra
# del título que acompaña, con un área de clic mayor.
.rf_help_style <- function() {
  shiny::singleton(shiny::tags$head(shiny::tags$style(shiny::HTML("
    .rf-hint,.rf-methodology{position:relative;display:inline-block;margin:0 0 0 8px;line-height:1;}
    .rf-help-trigger{display:inline-flex;align-items:center;justify-content:center;position:relative;box-sizing:border-box;
      width:1em;height:1em;padding:0;border:1px solid #DA291C;border-radius:50%;background:#fff;color:#DA291C;
      font-size:inherit;vertical-align:middle;cursor:pointer;list-style:none;}
    .rf-help-trigger>*{font-size:.6em;}
    .rf-help-trigger::after{content:'';position:absolute;inset:-6px;}
    .rf-help-trigger::-webkit-details-marker{display:none;}
    .rf-help-trigger:hover,.rf-help-trigger:focus-visible,.rf-methodology[open]>.rf-help-trigger{
      background:#DA291C;color:#fff;}
    .rf-help-trigger:focus-visible{outline:2px solid #DA291C;outline-offset:2px;}
    .rf-help-panel{position:absolute;top:calc(100% + 6px);left:0;z-index:1050;box-sizing:border-box;
      width:min(340px,calc(100vw - 40px));padding:10px 14px;border:1px solid #dee2e6;border-top:3px solid #DA291C;
      border-radius:6px;background:#fff;box-shadow:0 4px 14px rgba(16,24,40,.18);color:#343a40;font-size:12px;
      font-weight:400;line-height:1.5;text-align:left;white-space:normal;}
    .rf-help-panel--left{left:auto;right:0;}
    .rf-hint>.rf-help-panel{display:none;}
    .rf-hint:hover>.rf-help-panel,.rf-hint:focus-within>.rf-help-panel{display:block;}
    .rf-hint>.rf-help-panel::before{content:'';position:absolute;top:-10px;left:0;right:0;height:10px;}
    .rf-methodology>.rf-help-panel{width:min(560px,calc(100vw - 40px));max-height:60vh;overflow:auto;}
    .rf-help-title{display:block;margin-bottom:6px;color:#DA291C;font-size:13px;font-weight:700;}
    @media (max-width:768px){.rf-methodology[open]{display:block;width:100%;margin-left:0;}
      .rf-methodology>.rf-help-panel{position:static;width:100%;margin-top:6px;}}"))))
}

#' Ayuda corporativa al pasar el cursor
#' @param ... Texto o etiquetas HTML con la explicación.
#' @param icon Nombre de Font Awesome o un icono de Shiny.
#' @param label Descripción del botón para lectores de pantalla.
#' @param align Lado hacia el que se abre el panel; use `"left"` cerca del borde derecho de la página.
#' @return Botón circular rojo que muestra la explicación al pasar el cursor o al recibir el foco.
#' @details Funciona solo con CSS: no registra listeners ni requiere inicialización en contenido dinámico.
#' @export
#' @examples
#' racafeHint("Cuenta cada pedido en el mes de su factura.", align = "left")
racafeHint <- function(..., icon = "info", label = "Ver explicaci\u00f3n", align = c("right", "left")) {
  align <- match.arg(align)
  .rf_attach(shiny::tags$span(class = "rf-hint", .rf_help_style(),
    shiny::tags$button(type = "button", class = "rf-help-trigger", `aria-label` = .rf_scalar(label, "label"),
                       .rf_icon(icon)),
    shiny::tags$span(class = paste0("rf-help-panel", if (align == "left") " rf-help-panel--left"), role = "tooltip",
                     ...)))
}

# Un clic por fuera cierra la metodología abierta. Un solo listener por página, aunque se inserte varias veces.
.rf_help_script <- function() {
  shiny::singleton(shiny::tags$head(shiny::tags$script(shiny::HTML("
    if(!window.rfMethodologyClose){window.rfMethodologyClose=true;
      document.addEventListener('click',function(e){
        document.querySelectorAll('details.rf-methodology[open]').forEach(function(d){
          if(!d.contains(e.target))d.open=false;});},true);}"))))
}

#' Metodología corporativa en un icono desplegable
#' @param ... Texto o etiquetas HTML con la metodología.
#' @param title Título del panel y descripción del icono.
#' @param icon Nombre de Font Awesome o un icono de Shiny.
#' @param open TRUE muestra inicialmente el contenido.
#' @param align Lado hacia el que se abre el panel; use `"left"` cerca del borde derecho de la página.
#' @return Icono que abre y cierra un panel; un clic por fuera también lo cierra. Abrir una metodología cierra las demás en navegadores recientes.
#' @details Usa details nativo y un solo listener por página para el clic por fuera. En pantallas angostas el panel ocupa todo el ancho.
#' @export
#' @examples
#' racafeMethodology(racafeNoticeList(c("Cumplimiento = real / presupuesto.", "Brecha = real - presupuesto.")))
racafeMethodology <- function(..., title = "Metodolog\u00eda", icon = "lightbulb", open = FALSE,
                              align = c("right", "left")) {
  align <- match.arg(align)
  .rf_scalar(title, "title")
  .rf_attach(shiny::tags$details(class = "rf-methodology", name = "rf-methodology",
    open = if (.rf_flag(open, "open")) NA else NULL, .rf_help_style(), .rf_help_script(),
    shiny::tags$summary(class = "rf-help-trigger", title = title, `aria-label` = title, .rf_icon(icon)),
    shiny::tags$div(class = paste0("rf-help-panel", if (align == "left") " rf-help-panel--left"),
                    shiny::tags$span(class = "rf-help-title", title), ...)))
}
