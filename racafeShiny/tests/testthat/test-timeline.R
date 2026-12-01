test_that("la cronología escapa el texto y conserva HTML explícito y dependencias", {
  item <- racafeTimelineItem("a", "<script>texto</script>", description = "<b>texto</b>",
    metadata = list(Origen = shiny::strong("Portal"), Vacío = "", Ausente = NA_character_))
  first <- racafeTimeline("m-historial", item)
  rendered <- htmltools::renderTags(shiny::tagList(first, racafeTimeline("otra", item)))
  expect_length(Filter(function(dep) dep$name == "racafe-shiny-timeline", rendered$dependencies), 1L)
  expect_match(rendered$html, "&lt;script&gt;texto&lt;/script&gt;", fixed = TRUE)
  expect_match(rendered$html, "&lt;b&gt;texto&lt;/b&gt;", fixed = TRUE)
  expect_match(rendered$html, "<strong>Portal</strong>", fixed = TRUE)
  expect_false(grepl("Vacío|Ausente", rendered$html))
  controls <- regmatches(rendered$html, gregexpr('aria-controls="[^"]+"', rendered$html))[[1L]]
  expect_length(unique(controls), 2L)
  expect_match(as.character(first), "1 evento registrado", fixed = TRUE)
  empty <- as.character(racafeTimeline("vacia"))
  expect_match(empty, "0 eventos registrados", fixed = TRUE)
  expect_match(empty, "No se registran eventos.", fixed = TRUE)
  expect_false(grepl("racafe-timeline-marker", empty, fixed = TRUE))
})

test_that("las fechas y la expansión inicial son estables", {
  items <- list(
    racafeTimelineItem("a", "A", "2026-12-01 14:00:00", expanded = FALSE, description = "Detalle"),
    racafeTimelineItem("sin_fecha", "Sin fecha"),
    racafeTimelineItem("b", "B", "2026-12-01T19:00:00Z", content = "Detalle"),
    racafeTimelineItem("c", "C", as.Date("2026-11-30"), description = "Detalle"),
    racafeTimelineItem("d", "D", collapsible = FALSE, description = "Siempre"),
    racafeTimelineItem("e", "E", disabled = TRUE, expanded = TRUE, description = "Bloqueado")
  )
  rows <- function(tag) {
    html <- as.character(tag)
    regmatches(html, gregexpr('data-event-id="[^"]+"', html))[[1L]]
  }
  ids <- function(...) paste0('data-event-id="', c(...), '"')
  asc <- racafeTimeline("a", items = items, order = "asc")
  desc <- racafeTimeline("d", items = items, order = "desc")
  expect_equal(rows(asc), ids("c", "a", "b", "sin_fecha", "d", "e"))
  expect_equal(rows(desc), ids("a", "b", "c", "sin_fecha", "d", "e"))
  expect_equal(rows(racafeTimeline("n", items = items, order = "none")),
               ids("a", "sin_fecha", "b", "c", "d", "e"))
  expect_match(as.character(desc), 'data-event-id="b"[^>]+data-open="true"')
  expect_match(as.character(desc), 'data-event-id="c"[^>]+data-open="false"')
  expect_match(as.character(desc), 'data-event-id="d"[^>]+data-open="true"[^>]+data-toggle="false"')
  expect_warning(racafeTimeline("a", items = items, expand = "all", accordion = TRUE), "accordion")
  expect_warning(racafeTimeline("a", racafeTimelineItem("b", "B", "2026-02-31")), "date del evento")
  expect_warning(racafeTimeline("a", racafeTimelineItem("b", "B", "2026-11-01 01:30:00"),
                                tz = "America/New_York"), "date del evento")
  expect_match(as.character(asc), "30/11/2026", fixed = TRUE)
  expect_match(as.character(asc), "01/12/2026 14:00:00", fixed = TRUE)
})

test_that("las validaciones distinguen operaciones y modificaciones explícitas", {
  item <- racafeTimelineItem("a", "A")
  expect_error(racafeTimelineItem("", "A"), "id")
  expect_error(racafeTimelineItem("a", " "), "title")
  expect_error(racafeTimelineItem("a", "A", statusColor = "red;display:none"), "statusColor")
  expect_error(racafeTimelineItem("a", "A", color = "rgb(1,no,0)"), "color")
  expect_error(racafeTimeline("h", item, item), "duplicado")
  expect_error(racafeTimeline("h", item, expand = "x"), "inexistentes")
  expect_error(racafeTimeline("h", size = "xl"), "size")
  expect_error(racafeTimeline("h", variant = "x"), "variant")
  expect_error(racafeTimeline("h", order = "invalid"), "order")
  expect_error(racafeTimeline("h", lineWidth = -1), "lineWidth")
  expect_error(racafeTimeline("h", accordion = NA), "accordion")

  session <- list(ns = shiny::NS("padre-hijo"),
                  sendInputMessage = function(id, message) list(id = id, message = message))
  props <- updateRacafeTimeline(session, "historial", title = NULL, showCount = FALSE)
  expect_equal(props$id, "historial")
  expect_true("value" %in% names(props$message$title))
  expect_null(props$message$title$value)
  expect_false("subtitle" %in% names(props$message))
  expect_false(props$message$showCount)
  removal <- updateRacafeTimeline(session, "padre-hijo-historial", action = "remove", ids = "a")
  expect_equal(removal$id, "historial")
  expect_equal(removal$message$ids, list("a"))
  addition <- updateRacafeTimeline(session, "historial", action = "add", items = list(item))
  expect_match(addition$message$content$html, 'data-event-id="a"', fixed = TRUE)
  expect_error(updateRacafeTimeline(session, "h", items = list(), expand = "a"), "inexistentes")
  expect_error(updateRacafeTimeline(session, "h", ids = "a"), "remove")
})

test_that("el HTML se construye con hasta 500 eventos simples", {
  for (n in c(1L, 10L, 50L, 100L, 500L)) {
    items <- lapply(seq_len(n), function(i) racafeTimelineItem(as.character(i), paste("Evento", i)))
    html <- as.character(racafeTimeline("h", items = items))
    expect_length(regmatches(html, gregexpr('data-event-id="', html, fixed = TRUE))[[1L]], n)
  }
})
