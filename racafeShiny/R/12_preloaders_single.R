# APP_SINGLE de PlantillaBs4Dash ----
# Adaptación de ui.R, server.R y misc/ui en HCamiloYateT/PlantillaBs4Dash@ee57859.
# La demo no ejecuta global.R ni modifica las opciones, el idioma o los datos de la sesión de R.
.rsh_single_recursos <- function() {
  local <- getOption("racafeForms.shared_path", Sys.getenv("RACAFE_SHARED_PATH"))
  base <- "https://raw.githubusercontent.com/HCamiloYateT/Compartido/5b43e9e56604d52f81578b36478fc8526bf1a177"
  if (nzchar(local)) base <- normalizePath(local, winslash = "/", mustWork = TRUE)
  # Leer los dos PNG en R junto a los estilos para que el navegador no necesite acceso a GitHub.
  imagen <- function(nombre) {
    png <- readBin(paste0(base, "/img/", nombre), "raw", n = 1048576L)
    paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(png), fixed = TRUE))
  }
  recursos <- shiny::tagList(
    shiny::tags$span(hidden = NA, `data-rf-interactions` = "true"),
    racafeForms::racafeFormsDependencies(),
    shiny::includeCSS(paste0(base, "/Styles/style.css")),
    shiny::includeCSS(paste0(base, "/Styles/plantilla.css")),
    lapply(c("clipboard.js", "forms.js", "interactions.js"), function(archivo) {
      shiny::includeScript(paste0(base, "/Scripts/", archivo))
    })
  )
  list(marca = imagen("logo2.png"), logo = imagen("logo.png"), recursos = recursos)
}

.rsh_single_header <- function(titulo, marca) {
  tags <- shiny::tags
  header <- bs4Dash::bs4DashNavbar(
    status = "white", border = FALSE,
    title = tags$div(
      class = "brand-link template-brand",
      tags$a(href = "https://analitica.racafe.com/PortalAnalitica/", target = "_blank", rel = "noopener",
             tags$img(src = marca, alt = "Portal de anal\u00edtica")),
      tags$span(class = "brand-text", titulo)
    ),
    leftUi = tags$li(
      class = "dropdown template-user",
      shiny::uiOutput("user", inline = TRUE),
      tags$span(class = "template-user-separador", `aria-hidden` = "true", "|"),
      shiny::uiOutput("groups", inline = TRUE)
    )
  )
  # Retirar los controles laterales que bs4Dash añade por defecto.
  htmltools::tagQuery(header)$find(".nav-link")$filter(function(x, i) {
    !is.null(htmltools::tagGetAttribute(x, "data-widget"))
  })$parent()$remove()$allTags()
}

.rsh_single_ui <- function(activos = .rsh_single_recursos()) {
  titulo <- "Preloaders de Racaf\u00e9"
  tags <- shiny::tags
  header <- .rsh_single_header(titulo, activos$marca)
  body <- bs4Dash::bs4DashBody(
    activos$recursos,
    shiny::includeCSS(system.file("demo-preloaders", "demo.css", package = "racafeShiny", mustWork = TRUE)),
    racafeLoaderUI(startup = FALSE, busy = FALSE),
    tags$main(class = "template-main rsh-demo", tags$h1(titulo), .rsh_demo_preloaders_ui("demo"))
  )
  footer <- bs4Dash::bs4DashFooter(
    left = tags$span(class = "app-badge app-badge--demo", "DEMO"),
    right = tags$img(src = activos$logo, alt = "Racaf\u00e9", height = "40"), fixed = TRUE
  )
  ui <- bs4Dash::bs4DashPage(
    title = titulo, dark = NULL, help = NULL, scrollToTop = TRUE,
    preloader = racafePreloaderAnimado("inicio", "Cargando aplicaci\u00f3n"),
    header = header, sidebar = bs4Dash::bs4DashSidebar(disable = TRUE), body = body, footer = footer
  )
  shiny::tagList(htmltools::suppressDependencies("ionicons", "googlefonts"), ui)
}

.rsh_single_server <- function(input, output, session) {
  shiny::moduleServer("demo", .rsh_demo_preloaders_server)
  # Identidad de presentación, limitada a la sesión.
  output$user <- shiny::renderUI({
    usuario <- trimws(as.character(session$user))
    if (!length(usuario) || is.na(usuario[1]) || !nzchar(usuario[1])) usuario <- "HCYATE"
    shiny::tags$span(class = "template-user-identidad", toupper(usuario[1]))
  })
  output$groups <- shiny::renderUI({
    grupos <- trimws(as.character(session$groups))
    grupos <- unique(toupper(grupos[!is.na(grupos) & nzchar(grupos)]))
    if (!length(grupos)) grupos <- "ANAL\u00cdTICA"
    lapply(grupos, function(grupo) shiny::tags$span(class = "badge badge-secondary", grupo))
  })
}
