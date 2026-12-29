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

.rsh_single_avisos <- data.frame(
  id = c("catalogo", "codigo"), label = c("15 animaciones disponibles", "Descargar código R"),
  detalle = c("Selecciona un estado para ver su animación. El contador es opcional.",
              "El botón de descarga guarda la llamada de R con el mensaje y el estado seleccionados.")
)

.rsh_single_menu <- function() {
  requireNamespace("racafeModulos", quietly = TRUE) &&
    all(c("MenuHeaderUI", "MenuHeaderServer") %in% getNamespaceExports("racafeModulos"))
}

.rsh_single_header <- function(titulo, marca) {
  tags <- shiny::tags
  avisos <- if (.rsh_single_menu()) {
    racafeModulos::MenuHeaderUI("menu_avisos", icon = shiny::icon("bell"), title = "Avisos")
  } else {
    bs4Dash::dropdownMenu(
      type = "notifications", badgeStatus = "danger", icon = shiny::icon("bell"), headerText = "Avisos",
      .list = lapply(seq_len(nrow(.rsh_single_avisos)), function(i) {
        bs4Dash::notificationItem(.rsh_single_avisos$label[i], inputId = .rsh_single_avisos$id[i],
                                  icon = shiny::icon("circle-info"), status = "info")
      })
    )
  }
  header <- bs4Dash::bs4DashNavbar(
    status = "white", border = FALSE,
    title = tags$div(
      class = "brand-link template-brand",
      tags$a(href = "https://analitica.racafe.com/PortalAnalitica/", target = "_blank", rel = "noopener",
             tags$img(src = marca, alt = "Portal de analítica")),
      tags$span(class = "brand-text", titulo)
    ),
    leftUi = tags$li(
      class = "dropdown template-user",
      shiny::uiOutput("user", inline = TRUE),
      tags$span(class = "template-user-separador", `aria-hidden` = "true", "|"),
      shiny::uiOutput("groups", inline = TRUE),
      tags$div(
        class = "template-acciones",
        shiny::tagAppendAttributes(
          racafeForms::racafeButton("BTN_Actualizar", NULL, icon = "sync", variant = "ghost", size = "md",
                                    title = "Actualizar"),
          `aria-label` = "Actualizar"
        ),
        shiny::tagAppendAttributes(
          racafeForms::racafeButtonDownload("BTN_Descargar", label = NULL, variant = "ghost", size = "md"),
          title = "Descargar código R", `aria-label` = "Descargar código R"
        ),
        shiny::tagAppendAttributes(
          racafeForms::racafeButton("BTN_Ayuda", NULL, icon = "circle-question", variant = "ghost", size = "md",
                                    title = "Ayuda"),
          `aria-label` = "Ayuda"
        )
      )
    ),
    rightUi = avisos
  )
  # APP_SINGLE conserva la marca, las acciones y los avisos, sin controles laterales.
  htmltools::tagQuery(header)$find(".nav-link")$filter(function(x, i) {
    !is.null(htmltools::tagGetAttribute(x, "data-widget"))
  })$parent()$remove()$allTags()
}

.rsh_single_ui <- function(activos = .rsh_single_recursos()) {
  titulo <- "Preloaders de Racafé"
  tags <- shiny::tags
  header <- .rsh_single_header(titulo, activos$marca)
  body <- bs4Dash::bs4DashBody(
    activos$recursos,
    shiny::includeCSS(system.file("demo-preloaders", "demo.css", package = "racafeShiny", mustWork = TRUE)),
    racafeLoaderUI(startup = FALSE, busy = FALSE, triggers = c(actualizar = "BTN_Actualizar"),
                   animaciones = list(actualizar = racafePreloaderAnimado("actualizar"))),
    tags$main(class = "template-main rsh-demo", tags$h1(titulo), .rsh_demo_preloaders_ui("demo"))
  )
  footer <- bs4Dash::bs4DashFooter(
    left = tags$span(class = "app-badge app-badge--demo", "DEMO"),
    right = tags$img(src = activos$logo, alt = "Racafé", height = "40"), fixed = TRUE
  )
  ui <- bs4Dash::bs4DashPage(
    title = titulo, dark = NULL, help = NULL, scrollToTop = TRUE,
    preloader = racafePreloaderAnimado("inicio", "Cargando aplicación"),
    header = header, sidebar = bs4Dash::bs4DashSidebar(disable = TRUE), body = body, footer = footer
  )
  shiny::tagList(htmltools::suppressDependencies("ionicons", "googlefonts"), ui)
}

.rsh_single_server <- function(input, output, session) {
  demo <- shiny::moduleServer("demo", .rsh_demo_preloaders_server)
  # Identidad de presentación, limitada a la sesión.
  output$user <- shiny::renderUI({
    usuario <- trimws(as.character(session$user))
    if (!length(usuario) || is.na(usuario[1]) || !nzchar(usuario[1])) usuario <- "HCYATE"
    shiny::tags$span(class = "template-user-identidad", toupper(usuario[1]))
  })
  output$groups <- shiny::renderUI({
    grupos <- trimws(as.character(session$groups))
    grupos <- unique(toupper(grupos[!is.na(grupos) & nzchar(grupos)]))
    if (!length(grupos)) grupos <- "ANALÍTICA"
    lapply(grupos, function(grupo) shiny::tags$span(class = "badge badge-secondary", grupo))
  })
  shiny::observeEvent(input$BTN_Actualizar, {
    demo$actualizar()
    racafeForms::racafeNotify(session, "Vista previa actualizada", type = "success")
  })
  output$BTN_Descargar <- shiny::downloadHandler("preloader.R", function(file) {
    writeLines(enc2utf8(demo$codigo()), file, useBytes = TRUE)
  })
  shiny::observeEvent(input$BTN_Ayuda, {
    racafeForms::racafeNotify(session, "Preloaders de Racafé",
                              "Elige un estado, edita el texto y pulsa Probar para verlo a pantalla completa.")
  })
  if (.rsh_single_menu()) {
    racafeModulos::MenuHeaderServer(
      "menu_avisos", items_r = .rsh_single_avisos, key_cols = "id", badgeStatus_r = "danger",
      headerText = "Avisos", modal_size = "m",
      modal_titulo_fn = function(sel) .rsh_single_avisos$label[.rsh_single_avisos$id == sel$id],
      modal_contenido_fn = function(sel) shiny::p(.rsh_single_avisos$detalle[.rsh_single_avisos$id == sel$id])
    )
  } else {
    lapply(seq_len(nrow(.rsh_single_avisos)), function(i) {
      shiny::observeEvent(input[[.rsh_single_avisos$id[i]]], {
        shiny::showModal(shiny::modalDialog(.rsh_single_avisos$detalle[i], title = .rsh_single_avisos$label[i],
                                            easyClose = TRUE, footer = shiny::modalButton("Cerrar")))
      })
    })
  }
}
