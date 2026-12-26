# Análisis cualitativo: ventana propia -------------------------------------------------------
#
# El botón «QUALIA» de la pestaña Análisis abre otra ventana de la misma
# aplicación (dirección con ?cuali=<clave>), que es otra sesión de Shiny. Las
# dos comparten un objeto en memoria (quali_hub()): el proyecto cualitativo,
# su historial (Deshacer y Rehacer) y los avisos entre ventanas. La sesión
# principal lo guarda en el archivo .comet con lo demás.
#
# El navegador (www/quali.js) dibuja los documentos y los códigos y envía cada
# cambio como una operación de quali_apply(); el servidor la aplica y devuelve
# el estado. Los resultados de Análisis se dibujan aquí (R/quali_analysis.R).

.quali_hubs <- new.env(parent = emptyenv())

quali_hub <- function() {
  hub <- new.env(parent = emptyenv())
  # La clave solo la conoce la ventana principal: sin ella no se accede.
  hub$token <- paste(sample(c(letters, 0:9), 40, replace = TRUE), collapse = "")
  hub$q <- shiny::reactiveVal(NULL)
  hub$rev <- shiny::reactiveVal(0L)            # sube con cada cambio
  hub$opened <- shiny::reactiveVal(0L)         # sube al abrir otro proyecto
  hub$undo <- list(); hub$redo <- list()
  hub$settings <- shiny::reactiveVal(default_settings())
  hub$settings_in <- shiny::reactiveVal(NULL)  # preferencias cambiadas en la ventana de QUALIA
  hub$windows <- shiny::reactiveVal(0L)        # ventanas de QUALIA abiertas
  hub$dataset <- shiny::reactiveVal(NULL)      # base abierta en COMET (para unir)
  hub$incoming <- shiny::reactiveVal(NULL)     # base que llega de la ventana cualitativa
  hub$saved <- shiny::reactiveVal(NULL)        # último guardado del proyecto
  hub$closed <- shiny::reactiveVal(FALSE)
  .quali_hubs[[hub$token]] <- hub
  hub
}

quali_hub_close <- function(hub) {
  if (!is.null(.quali_hubs[[hub$token]])) rm(list = hub$token, envir = .quali_hubs)
  hub$closed(TRUE)
}

# Proyecto nuevo o abierto: sin historial.
quali_hub_set <- function(hub, q) {
  hub$undo <- list(); hub$redo <- list()
  hub$q(q)
  hub$rev(shiny::isolate(hub$rev()) + 1L)
  hub$opened(shiny::isolate(hub$opened()) + 1L)
}

# Cambio con historial. Las opciones de Análisis no pasan por aquí.
quali_hub_commit <- function(hub, q) {
  # El primer paso parte de un proyecto vacío, no de NULL: así, al deshacer
  # hasta el principio, el estado sigue siendo un proyecto válido.
  before <- shiny::isolate(hub$q()) %||% quali_project(shiny::isolate(hub$settings())$lang %||% "es")
  hub$undo <- utils::tail(c(hub$undo, list(before)), 100)
  hub$redo <- list()
  hub$q(q)
  hub$rev(shiny::isolate(hub$rev()) + 1L)
}

quali_hub_history <- function(hub, dir = "undo") {
  from <- if (identical(dir, "redo")) "redo" else "undo"
  to <- if (from == "undo") "redo" else "undo"
  h <- hub[[from]]
  if (!length(h)) return(FALSE)
  now <- shiny::isolate(hub$q()); q <- h[[length(h)]]
  q$analysis <- now$analysis
  hub[[from]] <- h[-length(h)]
  hub[[to]] <- c(hub[[to]], list(now))
  hub$q(q)
  hub$rev(shiny::isolate(hub$rev()) + 1L)
  TRUE
}

# Clave de la dirección (?cuali=...), o NULL si es la ventana principal.
quali_token <- function(search) {
  x <- shiny::parseQueryString(if (is.null(search)) "" else search)$cuali
  if (is.character(x) && length(x) == 1 && grepl("^[a-z0-9]{1,64}$", x)) x else NULL
}

# Estado para el navegador (sin los textos, que se piden de uno en uno).
quali_state <- function(q, hub = NULL) {
  un <- unname
  docs <- lapply(q$docs, function(d) {
    list(id = d$id, name = d$name, format = d$format, status = d$status, participant = d$participant, memo = d$memo,
         added = d$added, attrs = if (length(d$attrs)) as.list(d$attrs) else stats::setNames(list(), character(0)),
         words = quali_words(d$text), hash = rlang::hash(d$text))
  })
  tree <- quali_tree(q)
  codes <- lapply(seq_len(nrow(tree)), function(i) {
    k <- q$codes[[tree$id[i]]]; k$depth <- tree$depth[i]; k$levels <- I(as.character(k$levels)); k
  })
  list(docs = un(docs), codes = codes, attributes = lapply(seq_len(nrow(q$attributes)), function(i) as.list(q$attributes[i, ])),
       code_links = lapply(as.list(q$code_links), I), version = paste("COMET", comet_info()$version),
       map = lapply(names(q$map), function(k) list(id = k, x = q$map[[k]][1], y = q$map[[k]][2])),
       segments = lapply(as.list(q$segments[c("id", "doc", "start", "end", "memo", "quote")]), I), codings = lapply(as.list(q$codings), I),
       diary = un(q$diary), summaries = lapply(as.list(q$summaries), I), matrix = I(as.character(q$matrix$codes)),
       types = un(q$link_types), links = lapply(as.list(q$links), I), memo = q$memo,
       undo = length(hub$undo) > 0, redo = length(hub$redo) > 0)
}

# Interfaz -----------------------------------------------------------------------------------

quali_ui <- function(lang = "es") {
  splitter <- function(target, key, side, min, max) htmltools::tags$div(
    class = "cm-splitter", `data-target` = target, `data-key` = key, `data-side` = side, `data-min` = min, `data-max` = max,
    role = "separator", `aria-orientation` = "vertical")
  view <- function(id, ..., active = FALSE) htmltools::tags$div(class = paste("cq-view", if (active) "is-active"), id = paste0("cq-view-", id), ...)
  page <- app_page(
    title = tr("quali.title", lang),
    icon = "quali-favicon",
    head = htmltools::tagList(
      htmltools::tags$link(rel = "stylesheet", href = app_asset("quali.css")),
      htmltools::tags$script(src = app_asset("quali.js"))),
    htmltools::tags$div(
      class = "cm-app cq-app",
      htmltools::tags$header(class = "cm-appbar",
        htmltools::tags$div(class = "cm-brand cq-brand", htmltools::tags$img(src = "comet-www/comet-logo-white.svg", alt = "COMET"),
                            cm_icon("chat-text"), htmltools::tags$img(class = "cq-logo", src = app_asset("quali-logo-white.svg"), alt = "QUALIA")),
        htmltools::tags$div(class = "cm-tabs", id = "cq-tabs", role = "tablist"),
        shiny::uiOutput("header_actions", class = "cm-actions")),
      view("docs", active = TRUE, htmltools::tags$div(class = "cm-workspace",
        htmltools::tags$aside(id = "cq-docs-side", class = "cm-pane cq-side"),
        splitter("#cq-docs-side", "quali-docs", "before", 220, 560),
        htmltools::tags$section(id = "cq-docs-main", class = "cm-pane cq-main"),
        splitter("#cq-codes-panel", "quali-panel", "after", 190, 460),
        htmltools::tags$aside(id = "cq-codes-panel", class = "cm-pane cq-side cq-panel"))),
      view("codes", htmltools::tags$div(class = "cm-workspace",
        htmltools::tags$aside(id = "cq-tree-side", class = "cm-pane cq-side cq-side-wide"),
        splitter("#cq-tree-side", "quali-tree", "before", 240, 700),
        htmltools::tags$section(id = "cq-codes-main", class = "cm-pane cq-main cq-scroll"))),
      view("matrix", htmltools::tags$div(class = "cm-workspace",
        htmltools::tags$aside(id = "cq-mx-side", class = "cm-pane cq-side cq-side-wide"),
        splitter("#cq-mx-side", "quali-mx", "before", 240, 700),
        htmltools::tags$section(id = "cq-mx-main", class = "cm-pane cq-main cq-scroll"))),
      view("memos", htmltools::tags$div(class = "cm-workspace",
        htmltools::tags$aside(id = "cq-memo-side", class = "cm-pane cq-side"),
        splitter("#cq-memo-side", "quali-memo", "before", 220, 560),
        htmltools::tags$section(id = "cq-memo-main", class = "cm-pane cq-main cq-scroll"))),
      view("analysis", htmltools::tags$div(class = "cm-workspace",
        htmltools::tags$aside(id = "cq-an-side", class = "cm-pane cq-side cq-side-wide"),
        splitter("#cq-an-side", "quali-an", "before", 260, 700),
        htmltools::tags$section(class = "cm-pane cm-results", htmltools::tags$div(class = "cm-document cq-document",
          htmltools::tags$div(class = "cm-result cq-results", `data-id` = "quali", shiny::uiOutput("cq_results")))))),
      htmltools::tags$div(class = "cm-statusbar", id = "cq-status"),
      # Subida de documentos y descargas, que maneja quali.js.
      htmltools::tags$div(class = "d-none",
        shiny::fileInput("cq_files", NULL, multiple = TRUE, accept = paste0(".", quali_extensions())),
        shiny::fileInput("cq_book", NULL, accept = ".comet"),
        shiny::downloadLink("cq_file", "file")),
      settings_drawer_ui(),
      manual_window_ui(),
      htmltools::tags$div(id = "cq-pop", class = "cq-pop", hidden = NA),
      htmltools::tags$div(id = "cq-dialog", class = "cq-dialog-layer", hidden = NA)))
  page
}

# Servidor ------------------------------------------------------------------------------------

quali_server <- function(input, output, session, hub) {
  desktop_session_started()
  session_keep_alive(session, function() if (is.null(hub)) "es" else shiny::isolate(hub$settings())$lang)
  session$onSessionEnded(desktop_session_ended)
  if (is.null(hub)) {
    session$sendCustomMessage("cq-closed", list(text = tr("quali.no_main", "es")))
    return(invisible())
  }
  hub$windows(shiny::isolate(hub$windows()) + 1L)
  session$onSessionEnded(function() hub$windows(max(0L, shiny::isolate(hub$windows()) - 1L)))
  lang <- shiny::reactive(hub$settings()$lang)
  output$header_actions <- shiny::renderUI(header_actions_ui(lang(), quali = TRUE))
  settings_server(input, output, session, hub$settings, set = function(new) hub$settings_in(list(settings = new, nonce = stats::runif(1))),
                  L = function(key, ...) tr(key, lang(), ...), ui_lang = lang)
  L <- function(key, ...) tr(paste0("quali.", key), shiny::isolate(lang()), ...)
  say <- function(text, type = "message", duration = 5) shiny::showNotification(text, type = type, duration = duration)
  current <- function() shiny::isolate(hub$q()) %||% quali_project(shiny::isolate(lang()))
  fail <- function(e) say(tr(e$key, shiny::isolate(lang())), "warning", 7)
  shiny::observe({
    s <- hub$settings()
    session$sendCustomMessage("cq-texts", list(lang = s$lang, texts = translations()[[s$lang]]$quali$js, title = tr("quali.title", s$lang),
                                               palette = quali_palette(), icons = lapply(list(logo = "chat-text", import = "tray-arrow-down", paste = "clipboard-text", example = "book-open-text"),
                                                        function(i) as.character(cm_icon(i))), statuses = quali_statuses(), pdf = !is.null(pdf_browser())))
    session$sendCustomMessage("cm-fonts", list(ui = s$ui_font %||% "plex", res = clean_plot_style(s$plot_style)$font, theme = s$ui_theme %||% "light"))
  }, priority = 10)
  shiny::observe({
    hub$rev()
    q <- shiny::isolate(hub$q()) %||% quali_project(lang())
    session$sendCustomMessage("cq-state", quali_state(q, hub))
  })
  shiny::observe({
    if (isTRUE(hub$closed())) session$sendCustomMessage("cq-closed", list(text = tr("quali.closed", shiny::isolate(lang())), close = TRUE))
  })
  shiny::observe({
    ds <- hub$dataset()
    session$sendCustomMessage("cq-dataset", list(vars = I(if (is.null(ds)) character(0) else names(ds$vars))))
  })
  # Texto de un documento, cuando el navegador lo necesita.
  shiny::observeEvent(input$cq_open, {
    d <- current()$docs[[as.character(input$cq_open$id)]]
    if (!is.null(d)) session$sendCustomMessage("cq-text", list(id = d$id, text = d$text, hash = rlang::hash(d$text)))
  })
  # Cambios: uno o varios en un solo paso del historial.
  shiny::observeEvent(input$cq_op, {
    ops <- input$cq_op$ops
    q <- current(); id <- NULL
    lost <- NULL
    ok <- tryCatch({ for (op in ops) { r <- quali_apply(q, op); q <- r$q; id <- r$id }; TRUE }, comet_quali = function(e) {
      # Corregir el texto dejaría segmentos vacíos: la ventana pregunta antes.
      if (identical(e$key, "quali.err_text_lost")) lost <<- e$n else fail(e)
      FALSE
    })
    if (ok && !identical(q, current())) quali_hub_commit(hub, q)
    # Después del estado nuevo (que se envía al actualizarse los observadores).
    call <- input$cq_op$call
    session$onFlushed(function() session$sendCustomMessage("cq-done", list(ok = ok, id = id, call = call, lost = lost)), once = TRUE)
  })
  shiny::observeEvent(input$cq_history, quali_hub_history(hub, input$cq_history$dir))
  shiny::observeEvent(input$cq_files, {
    f <- input$cq_files
    q <- current(); n <- 0L; id <- NULL
    for (i in seq_len(nrow(f))) {
      ext <- tolower(tools::file_ext(f$name[i]))
      r <- tryCatch(quali_add_document(q, tools::file_path_sans_ext(f$name[i]), quali_read_document(f$datapath[i], ext), format = ext),
                    comet_quali = function(e) tr(e$key, lang()), error = function(e) L("err_read"))
      if (is.character(r)) say(L("import_error", name = f$name[i], error = r), "error", 10)
      else { q <- r$q; n <- n + 1L; id <- id %||% r$id }
    }
    if (n) { quali_hub_commit(hub, q); say(if (n == 1) L("imported_one") else L("imported", n = n)) }
    session$sendCustomMessage("cq-imported", list(id = id))
  })
  shiny::observeEvent(input$cq_example, {
    if (quali_is_empty(current())) quali_hub_commit(hub, quali_example())
  })
  shiny::observeEvent(hub$saved(), ignoreInit = TRUE, say(tr("project.saved", shiny::isolate(lang()), name = hub$saved()$name), duration = 4))
  # Buscar en todos los documentos.
  shiny::observeEvent(input$cq_search, {
    x <- input$cq_search
    unit <- if (isTRUE(x$unit %in% c("word", "sentence", "paragraph"))) x$unit else "sentence"
    d <- quali_search(current(), x$term, unit, skip = quali_line(x$skip))
    total <- nrow(d); d <- utils::head(d, 500)
    session$sendCustomMessage("cq-search", list(total = total, rows = lapply(seq_len(nrow(d)), function(i) as.list(d[i, ])), nonce = x$nonce))
  })
  # Atributos de los participantes desde la base abierta.
  shiny::observeEvent(input$cq_attrs, {
    ds <- shiny::isolate(hub$dataset())
    if (is.null(ds)) return(say(L("no_dataset"), "warning"))
    tryCatch({
      r <- quali_import_attributes(current(), ds, as.character(input$cq_attrs$key), as.character(unlist(input$cq_attrs$vars)))
      quali_hub_commit(hub, r$q)
      say(paste(L("attrs_done", n = r$matched), if (length(r$missing)) L("sent_missing", ids = paste(utils::head(r$missing, 10), collapse = ", "))),
          if (length(r$missing)) "warning" else "message", 8)
    }, comet_quali = fail)
  })
  # Libro de códigos de otro proyecto: primero se ve; después se elige.
  book <- NULL
  shiny::observeEvent(input$cq_book, {
    p <- tryCatch(read_project(input$cq_book$datapath[1]), error = function(e) NULL)
    book <<- p$quali
    if (is.null(book) || !length(book$codes)) return(say(L("err_book"), "warning", 7))
    q <- current(); have <- vapply(names(q$codes), function(i) quali_code_path(q, i), "")
    t <- quali_tree(book)
    session$sendCustomMessage("cq-book", list(name = input$cq_book$name[1], types = length(book$link_types), codes = lapply(seq_len(nrow(t)), function(i) {
      k <- book$codes[[t$id[i]]]
      list(id = k$id, name = k$name, depth = t$depth[i], parent = k$parent, color = k$color, definition = k$definition, same = quali_code_path(book, k$id) %in% have)
    })))
  })
  shiny::observeEvent(input$cq_book_add, {
    if (is.null(book)) return()
    tryCatch({
      r <- quali_import_codebook(current(), book, as.character(unlist(input$cq_book_add$codes)), isTRUE(input$cq_book_add$types))
      quali_hub_commit(hub, r$q)
      say(L("book_done", n = r$codes, t = r$types, s = r$same), duration = 8)
    }, comet_quali = fail)
  })
  # Manual de QUALIA (R/manual.R), en la misma ventana flotante que el de COMET.
  manual_at <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$open_manual, {
    if (is.null(shiny::isolate(manual_at()))) manual_at(manual_index(shiny::isolate(lang()), "quali")[[1]]$id)
    session$sendCustomMessage("cm-manual-show", list())
  })
  shiny::observeEvent(input$manual_chapter, {
    ch <- input$manual_chapter$id
    if (is.character(ch) && ch %in% vapply(manual_index(shiny::isolate(lang()), "quali"), `[[`, "", "id")) manual_at(ch)
  })
  output$manual_head <- shiny::renderUI(manual_head_ui(function(key, ...) tr(if (key == "manual.title") "quali.manual" else key, lang(), ...)))
  output$manual_nav <- shiny::renderUI(manual_nav_ui(manual_at(), lang(), "quali"))
  output$manual_page <- shiny::renderUI({
    ch <- manual_at()
    if (is.null(ch)) return(NULL)
    session$onFlushed(function() session$sendCustomMessage("cm-manual-top", list(anchor = NULL)), once = TRUE)
    htmltools::tags$article(class = "cm-man", htmltools::HTML(manual_chapter_html(ch, lang(), book = "quali")))
  })
  for (o in c("manual_head", "manual_nav", "manual_page")) shiny::outputOptions(output, o, suspendWhenHidden = FALSE)

  # Análisis: las opciones se guardan en el proyecto (sin pasar por Deshacer).
  options_now <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$cq_analysis, {
    o <- quali_analysis_options(input$cq_analysis)
    q <- shiny::isolate(hub$q())
    if (!is.null(q) && !identical(q$analysis, o)) { q$analysis <- o; hub$q(q) }
    options_now(o)
  })
  shiny::observe({
    # Al abrir otro proyecto o recargar, los controles toman lo guardado. No tras
    # cada cambio: podría pisar una opción que se acaba de marcar.
    hub$opened()
    q <- shiny::isolate(hub$q())
    session$sendCustomMessage("cq-analysis", list(options = quali_analysis_options(q$analysis)))
  }, priority = -1)
  res <- shiny::reactive({
    hub$rev(); o <- options_now()
    shiny::req(o)
    s <- results_settings(hub$settings())
    tryCatch(quali_run(shiny::isolate(hub$q()) %||% quali_project(s$ui_lang), o, s$lang, s),
             error = function(e) results(error_message(conditionMessage(e))))
  })
  # Tamaño de una figura, arrastrando su esquina: se guarda con las opciones.
  shiny::observeEvent(input$plot_resize, {
    r <- input$plot_resize
    o <- options_now()
    if (is.null(o) || !nzchar(r$title %||% "")) return()
    sz <- as.list(o$plots); sz[[r$title]] <- list(w = round(as.numeric(r$width) / 96, 2), h = round(as.numeric(r$height) / 96, 2))
    o$plots <- quali_clean_sizes(sz)
    q <- shiny::isolate(hub$q())
    if (!is.null(q)) { q$analysis <- o; hub$q(q) }
    options_now(o)
    session$sendCustomMessage("cq-plots", list(plots = o$plots))
  })
  # Resultados que hay ahora, para elegir cuáles se exportan.
  shiny::observe({
    it <- Filter(function(i) !is.null(i$title), res()$items)
    session$sendCustomMessage("cq-items", list(titles = I(unique(vapply(it, function(i) plain_text(localize(i$title, results_settings(hub$settings())$lang)), "")))))
  })
  output$cq_results <- shiny::renderUI({
    s <- results_settings(hub$settings())
    quali_render(res(), s)
  })
  # Para unir con la base abierta, un caso por participante si cada uno tiene un
  # solo documento: así vale su identificador y no el nombre del documento.
  dataset_now <- function(merge = FALSE) {
    o <- options_now() %||% quali_analysis_defaults()
    m <- c("presence", "n", "rate", "pct")[c(o$m_presence, o$m_n, o$m_rate, o$m_pct)]
    if (!quali_multi(current())) { o <- quali_one_unit(o); if (merge) o$unit <- "participant" }
    quali_dataset(current(), o$unit, m, o$codes, o$links, o$subcodes, quali_select_docs(current(), o),
                  results_settings(shiny::isolate(hub$settings()))$lang)
  }
  shiny::observeEvent(input$cq_export, {
    tryCatch({
      ds <- dataset_now(identical(input$cq_export$to, "merge"))
      if (identical(input$cq_export$to, "merge")) {
        base <- shiny::isolate(hub$dataset())
        if (is.null(base)) return(say(L("no_dataset"), "warning"))
        r <- quali_merge(base, ds, as.character(input$cq_export$key %||% ""))
        hub$incoming(list(ds = r$ds, merge = TRUE, nonce = stats::runif(1)))
        say(paste(L("sent_merge", n = r$matched), if (length(r$missing)) L("sent_missing", ids = paste(utils::head(r$missing, 10), collapse = ", "))),
            if (length(r$missing)) "warning" else "message", 8)
      } else {
        hub$incoming(list(ds = ds, merge = FALSE, nonce = stats::runif(1)))
        say(L("sent_new", n = nrow(ds$data), v = ncol(ds$data)), duration = 8)
      }
    }, comet_quali = fail)
  })
  # Archivos: la ventana pide primero dónde guardarlo y dice aquí qué es
  # (cq_prepare); después recoge el contenido. Una sola descarga para todos.
  prepared <- NULL
  shiny::observeEvent(input$cq_prepare, {
    prepared <<- input$cq_prepare
    session$sendCustomMessage("cq-ready", list(nonce = input$cq_prepare$nonce))
  })
  write_file <- function(x, file) {
    s <- results_settings(shiny::isolate(hub$settings()))
    fmt <- if (isTRUE(x$format %in% c("docx", "pdf", "html"))) x$format else "docx"
    switch(as.character(x$what),
      csv = quali_write_csv(dataset_now()$data, file, decimal_of(hub)),
      results = {
        r <- quali_plain_items(shiny::isolate(res()), s$lang)
        drop <- as.character(unlist(x$drop))
        r$items <- Filter(function(i) is.null(i$title) || !plain_text(localize(i$title, s$lang)) %in% drop, r$items)
        it <- list(list(id = "q", title = tr("quali.long", s$lang), result = r))
        switch(fmt, pdf = export_results_pdf(it, file, s, "QUALIA"),
               html = writeLines(enc2utf8(export_results_html(it, s, "QUALIA")), file, useBytes = TRUE),
               export_results_docx(it, file, s, "QUALIA"))
      },
      docs = quali_export_documents(current(), file, fmt, as.character(unlist(x$docs)), isTRUE(x$comments), isTRUE(x$memos), s),
      # Mapa como imagen, tal como está dibujado.
      map = {
        style <- clean_plot_style(s$plot_style)
        old <- options(comet.plot_style = style); on.exit(options(old))
        restore <- set_text_defaults(style); on.exit(restore(), add = TRUE)
        m <- quali_map_plot(current(), !isFALSE(x$parents))
        open_png(file, m$width, m$height, 300)
        tryCatch(print(m$plot), finally = grDevices::dev.off())
      },
      key = quali_write_csv(if (is.null(key_table)) data.frame() else key_table, file, decimal_of(hub)),
      stop("?"))
    invisible(file)
  }
  output$cq_file <- shiny::downloadHandler(
    filename = function() quali_file_name(prepared$name),
    content = function(file) tryCatch(write_file(prepared, file), error = function(e) {
      say(paste(L("save_failed"), if (inherits(e, "comet_quali")) tr(e$key, shiny::isolate(lang())) else conditionMessage(e)), "error", 10)
      stop(e)
    }))
  # Seudonimizar: propuestas y, al aplicar, la tabla de equivalencias. La tabla
  # solo existe en esta sesión: no se guarda en el proyecto.
  key_table <- NULL
  shiny::observeEvent(input$cq_find, {
    q <- current()
    d <- quali_find_identifiers(q)
    session$sendCustomMessage("cq-found", list(rows = lapply(seq_len(nrow(d)), function(i) as.list(d[i, ])),
      labels = I(quali_aliases(q, d, "labels", lang())), fictional = I(quali_aliases(q, d, "fictional", lang()))))
  })
  shiny::observeEvent(input$cq_pseudo, {
    pairs <- input$cq_pseudo$pairs
    q <- current()
    r <- tryCatch(quali_apply(q, list(type = "pseudonymize", pairs = pairs)), comet_quali = function(e) { fail(e); NULL })
    if (!is.null(r)) {
      quali_hub_commit(hub, r$q)
      d <- data.frame(vapply(pairs, function(p) quali_line(p$from), ""), vapply(pairs, function(p) quali_line(p$to), ""))
      names(d) <- c(L("p_original"), L("p_new"))
      key_table <<- unique(rbind(key_table, d[nzchar(d[[2]]), , drop = FALSE]))
    }
    session$onFlushed(function() session$sendCustomMessage("cq-pseudo-done", list(ok = !is.null(r))), once = TRUE)
  })
  shiny::outputOptions(output, "cq_file", suspendWhenHidden = FALSE)
}

quali_file_name <- function(x) {
  x <- gsub("[^[:alnum:]_ .-]+", "_", quali_line(x))
  if (nzchar(x)) x else "QUALIA"
}

# CSV con la marca de UTF-8, para que Excel muestre bien las tildes.
quali_write_csv <- function(d, file, dec = ".") {
  con <- file(file, "wb"); on.exit(close(con))
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  if (!ncol(d)) return(invisible())
  txt <- utils::capture.output(utils::write.table(d, sep = ";", dec = dec, na = "", row.names = FALSE, qmethod = "double"))
  writeBin(charToRaw(enc2utf8(paste0(paste(txt, collapse = "\r\n"), "\r\n"))), con)
}

decimal_of <- function(hub) if (identical(shiny::isolate(hub$settings())$decimal, ",")) "," else "."

# Resultados: los elementos comunes con render_results() y los propios aquí.
quali_render <- function(res, settings) {
  lang <- settings$lang
  L <- function(key, ...) tr(paste0("quali.r_", key), lang, ...)
  go <- function(doc, start, end) list(`data-doc` = doc, `data-start` = start, `data-end` = end)
  old <- with_style(settings); on.exit(options(old))
  htmltools::tagList(lapply(res$items, function(it) {
    if (it$type == "quali_kwic") {
      k <- it$data
      return(htmltools::tags$figure(class = "res-table cq-kwic",
        htmltools::tags$figcaption(it$title),
        htmltools::tags$table(htmltools::tags$tbody(lapply(seq_len(nrow(k)), function(i) htmltools::tags$tr(
          class = "cq-go", `data-doc` = k$doc[i], `data-start` = k$start[i], `data-end` = k$end[i],
          htmltools::tags$td(class = "cq-kwic-l", k$left[i]), htmltools::tags$td(class = "cq-kwic-k", k$key[i]),
          htmltools::tags$td(class = "cq-kwic-r", k$right[i]), htmltools::tags$td(class = "cq-kwic-d", k$name[i]))))),
        htmltools::tags$div(class = "res-table-note", note_label(lang), markup(it$note))))
    }
    if (it$type == "quali_segments") {
      return(htmltools::tags$div(class = "cq-retrieved",
        htmltools::tags$h3(class = "res-heading", it$title),
        lapply(it$groups, function(g) htmltools::tags$section(
          htmltools::tags$h4(htmltools::tags$span(class = "cq-dot", style = if (nzchar(g$color)) paste0("background:", g$color)), g$label,
                             htmltools::tags$span(class = "cq-count", nrow(g$rows))),
          lapply(seq_len(nrow(g$rows)), function(i) {
            r <- g$rows[i, ]
            htmltools::tags$blockquote(class = "cq-quote cq-go", style = if (nzchar(g$color)) paste0("border-color:", g$color),
              `data-doc` = r$doc, `data-start` = r$start, `data-end` = r$end, tabindex = "0", role = "button",
              htmltools::tags$p(r$text),
              htmltools::tags$footer(paste0(r$name, ", ", L("par"), " ", r$par), if (nzchar(r$level)) htmltools::tags$span(class = "cq-level", r$level)),
              if (nzchar(r$memo)) htmltools::tags$div(class = "cq-quote-memo", htmltools::tags$i(class = "bi bi-sticky"), " ", r$memo))
          })))))
    }
    tag <- render_results(structure(list(items = list(it)), class = "comet_results"), settings)
    if (isTRUE(it$wide_text)) htmltools::tags$div(class = "cq-wide-text", tag) else tag
  }))
}

# Copia de seguridad ----------------------------------------------------------------------------
#
# Codificar son horas de trabajo a mano: en el programa de escritorio y con
# run_app() (opción comet.recovery), el proyecto cualitativo se copia en la
# carpeta de COMET del usuario tras cada cambio. La copia se borra al guardar
# el proyecto o al cerrar sin cambios; si queda una, se ofrece al arrancar.

quali_recovery_dir <- function() file.path(desktop_dir(), "recuperar")
quali_recovery_file <- function(token) file.path(quali_recovery_dir(), paste0("cuali-", token, ".rds"))

quali_recovery_write <- function(token, q) {
  if (!isTRUE(getOption("comet.recovery"))) return(invisible(FALSE))
  f <- quali_recovery_file(token)
  if (quali_is_empty(q)) { unlink(f); return(invisible(FALSE)) }
  tryCatch({
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    # Se escribe aparte y se renombra: un corte a medias no estropea la copia anterior.
    tmp <- paste0(f, ".tmp")
    saveRDS(list(format = "comet-quali", saved = format(Sys.time(), "%Y-%m-%d %H:%M"), quali = q), tmp)
    file.rename(tmp, f)
  }, error = function(e) FALSE, warning = function(w) FALSE)
}

quali_recovery_clear <- function(token) unlink(quali_recovery_file(token))

# La copia más reciente que no es de una ventana abierta, o NULL.
quali_recovery_find <- function() {
  if (!isTRUE(getOption("comet.recovery"))) return(NULL)
  f <- list.files(quali_recovery_dir(), "^cuali-[a-z0-9]+\\.rds$", full.names = TRUE)
  f <- f[!sub("^cuali-(.*)\\.rds$", "\\1", basename(f)) %in% ls(.quali_hubs)]
  f <- f[order(file.mtime(f), decreasing = TRUE)]
  for (p in f) {
    x <- tryCatch(readRDS(p), error = function(e) NULL)
    if (!is.list(x) || !identical(x$format, "comet-quali") || !project_plain_data(x)) { unlink(p); next }
    q <- quali_validate(x$quali)
    if (quali_is_empty(q)) { unlink(p); next }
    return(list(path = p, q = q, saved = x$saved))
  }
  NULL
}
