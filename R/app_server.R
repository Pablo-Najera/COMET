# Servidor de la aplicación ----------------------------------------------------
#
# Estado:
#   dataset()       conjunto de datos activo (comet_dataset) o NULL
#   meta_rev()      contador que cambia cuando cambia la estructura de los
#                   datos (variables, nombres, medidas, etiquetas), pero no
#                   al editar celdas
#   selected_var()  variable que se muestra en el editor de variables
#   settings()      idioma, decimales y otras preferencias
#   ids, active     análisis abiertos y activo en cada área
#                   ("analysis" y "visual")
#   st$inst, st$res definición/opciones y resultado de cada análisis

# Un error inesperado en un observador cierra la sesión de Shiny y, en el
# programa de escritorio, COMET entero, con el trabajo sin guardar. Aquí se
# anota en el registro y se avisa, y la sesión sigue. `lang`, función con el
# idioma. Si Shiny cambia por dentro, queda su comportamiento habitual.
session_keep_alive <- function(session, lang) {
  if (!inherits(session, "ShinySession") || !is.function(session$unhandledError)) return(invisible(FALSE))
  tryCatch({
    unlockBinding("unhandledError", session)
    session$unhandledError <- function(e, close = TRUE) session_error(session, e, tryCatch(lang(), error = function(e) "es"))
    lockBinding("unhandledError", session)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

session_error <- function(session, e, lang = "es") {
  message(format(Sys.time()), " Error interno: ", conditionMessage(e))
  try(shiny::showNotification(tr("app.internal_error", lang, error = conditionMessage(e)), type = "error", duration = 15, session = session), silent = TRUE)
  invisible()
}

app_server <- function(input, output, session, initial = NULL, lang = "es") {
  # Programa de escritorio: al cerrar la última ventana, se cierra R.
  desktop_session_started()
  session_keep_alive(session, function() shiny::isolate(settings())$lang)
  session$onSessionEnded(desktop_session_ended)
  areas <- c("analysis", "visual")
  settings <- shiny::reactiveVal(utils::modifyList(default_settings(), list(lang = lang, show_syntax = FALSE)))
  dataset <- shiny::reactiveVal(initial)
  meta_rev <- shiny::reactiveVal(0)
  selected_var <- shiny::reactiveVal(NULL)
  ids <- shiny::reactiveValues(analysis = character(0), visual = character(0))
  active <- shiny::reactiveValues(analysis = NULL, visual = NULL)
  # Cambia cuando hay que volver a dibujar el panel de opciones (p. ej., al
  # elegir una variable cuyas categorías se muestran en otra opción).
  panel_rev <- shiny::reactiveValues(analysis = 0, visual = 0)
  titles_rev <- shiny::reactiveVal(0)
  st <- new.env(parent = emptyenv())
  st$inst <- list(); st$res <- list(); st$observers <- list(analysis = list(), visual = list())
  st$counter <- 0L; st$pending <- NULL  # datos que esperan confirmación

  # Valores derivados de los ajustes que solo avisan cuando cambian de verdad:
  # así, al cambiar, p. ej., la letra del programa, no se vuelven a dibujar los
  # paneles (que perderían su posición de desplazamiento).
  distinct <- function(fun) {
    rv <- shiny::reactiveVal(shiny::isolate(fun()))
    shiny::observe(rv(fun()), priority = 100)
    rv
  }
  ui_lang <- distinct(function() settings()$lang)
  res_view <- distinct(function() {
    s <- settings()
    list(lang = s$lang, show_syntax = isTRUE(s$show_syntax), rs = results_settings(s))
  })
  rerun_key <- distinct(function() settings()[c("lang", "results_lang", "decimal", "decimals", "p_decimals", "plot_style", "pub_style")])
  L <- function(key, ...) tr(key, ui_lang(), ...)
  view_of <- function(area) "analyses"
  # Cinta visible en el espacio de trabajo común: la de Análisis o la de Visualización.
  ribbon_mode <- shiny::reactiveVal("analysis")
  set_mode <- function(mode) {
    ribbon_mode(mode)
    session$sendCustomMessage("cm-work-mode", list(mode = mode))
  }

  # Análisis cualitativo: lo que comparten esta ventana y la suya (R/app_quali.R).
  hub <- quali_hub()
  # Con la ventana de QUALIA abierta, la barra tiene el botón para ir a ella.
  shiny::observe(session$sendCustomMessage("cq-window", list(open = hub$windows() > 0)))
  session$onSessionEnded(function() {
    # Sin cambios pendientes no hace falta la copia de seguridad.
    if (!isTRUE(saved$dirty)) quali_recovery_clear(hub$token)
    quali_hub_close(hub)
  })
  session$sendCustomMessage("cq-token", list(token = hub$token))
  shiny::observe(hub$settings(settings()))
  shiny::observe({ meta_rev(); hub$dataset(shiny::isolate(dataset())) })
  shiny::observeEvent(dataset(), ignoreNULL = FALSE, hub$dataset(dataset()))
  quali_changed <- shiny::debounce(shiny::reactive(hub$rev()), 1500)
  shiny::observeEvent(quali_changed(), ignoreInit = TRUE, if (isTRUE(saved$dirty) || !identical(quali_saved_rev(), hub$rev()))
    quali_recovery_write(hub$token, shiny::isolate(hub$q())))
  quali_saved_rev <- shiny::reactiveVal(0L)
  shiny::observeEvent(hub$incoming(), {
    x <- hub$incoming()
    if (isTRUE(x$merge)) { hist_note(); commit(x$ds, structural = TRUE) } else request_dataset(x$ds)
    shiny::updateTabsetPanel(session, "view", "data")
  })
  # QUALIA en uso en este proyecto: su botón queda resaltado en la cinta.
  shiny::observe({ hub$rev(); session$sendCustomMessage("cq-active", list(on = !quali_is_empty(shiny::isolate(hub$q())))) })
  # Copia de seguridad de una sesión que se cerró sin guardar.
  recover <- quali_recovery_find()
  if (!is.null(recover)) session$onFlushed(function() shiny::isolate(shiny::showModal(shiny::modalDialog(
    title = L("quali.recover_title"), easyClose = FALSE,
    htmltools::tags$p(L("quali.recover_text", date = recover$saved, n = length(recover$q$docs), s = nrow(recover$q$segments))),
    footer = htmltools::tagList(shiny::modalButton(L("quali.later")), shiny::actionButton("quali_discard", L("quali.discard")),
                                shiny::actionButton("quali_recover", L("quali.recover"), class = "btn-primary"))))), once = TRUE)
  shiny::observeEvent(input$quali_recover, {
    shiny::removeModal()
    quali_hub_set(hub, recover$q)
    quali_recovery_write(hub$token, recover$q)
    unlink(recover$path)
    shiny::showNotification(L("quali.recovered"), type = "message", duration = 8)
  })
  shiny::observeEvent(input$quali_discard, { shiny::removeModal(); unlink(recover$path) })

  # Hoja de datos ---------------------------------------------------------------
  grid_payload <- function(ds, lang) {
    vars <- ds$vars
    fields <- sprintf("f%d", seq_along(vars))
    list(
      n = nrow(ds$data),
      columns = unname(Map(function(v, f) list(
        field = f, name = v$name, label = v$label, measure = v$measure, type = v$type, derived = !is.null(v$derive),
        decimals = if (is.null(v$decimals) || is.na(v$decimals)) NULL else v$decimals,
        labels = if (nrow(v$values)) as.list(stats::setNames(v$values$label, v$values$value)) else NULL,
        missing = I(as.character(v$missing))
      ), vars, fields)),
      data = stats::setNames(lapply(ds$data, function(x) I(x)), fields),
      excluded = I(excluded_rows(ds)),
      texts = lapply(stats::setNames(nm = c("insert_variable", "delete_variable", "insert_case", "delete_case",
                                            "edit_variable", "new_column")),
                     function(k) tr(paste0("data.", k), lang))
    )
  }
  push_grid <- function(ds = shiny::isolate(dataset())) {
    if (is.null(ds)) session$sendCustomMessage("grid-clear", list())
    else session$sendCustomMessage("grid-load", grid_payload(ds, shiny::isolate(settings()$lang)))
  }
  # Guarda los cambios en los datos. Con structural = TRUE se avisa a los
  # paneles que dependen de las variables y se vuelve a enviar la hoja.
  commit <- function(ds, structural = FALSE) {
    # Las variables calculadas se actualizan con cada cambio en los datos.
    if (!is.null(ds) && length(derived_variables(ds))) ds <- update_derived(ds)
    dataset(ds)
    if (structural) {
      meta_rev(shiny::isolate(meta_rev()) + 1)
      push_grid(ds)
      clean_options(ds)
    }
    invisible(ds)
  }
  clean_options <- function(ds) {
    for (id in names(st$inst)) {
      a <- get_analysis(st$inst[[id]]$analysis)
      st$inst[[id]]$options <- resolve_options(a, st$inst[[id]]$options, ds)
    }
  }

  # Ejecución de análisis ---------------------------------------------------------
  # Los análisis se calculan en segundo plano (comet_worker()), salvo con
  # options(comet.background = FALSE) o si el proceso no se puede iniciar.
  # Tras un cambio en las variables se espera 1 s (por si se siguen eligiendo;
  # Pablo, 17-12; antes, 2,5 s); cualquier cálculo posterior anula el pendiente.
  worker <- if (isTRUE(getOption("comet.background", TRUE))) tryCatch(comet_worker(), error = function(e) NULL)
  session$onSessionEnded(function() if (!is.null(worker)) worker$close())
  st$tok <- list(); st$sent <- NULL; st$data_key <- 0L
  # Los cálculos diferidos (espera tras elegir variables, resultados del
  # proceso de fondo) pueden llegar con la sesión ya cerrada (p. ej., al
  # recargar la ventana): entonces no se hace nada. Antes, leer los ajustes de
  # una sesión cerrada detenía el servidor.
  alive <- function() !isTRUE(session$isClosed())
  var_delay <- 1
  bump <- function(id) st$tok[[id]] <- (if (is.null(st$tok[[id]])) 0 else st$tok[[id]]) + 1
  busy_msg <- function(id, text, cancel = FALSE)
    session$sendCustomMessage("cm-busy", list(id = id, on = TRUE, text = text,
                                              cancel = if (cancel) tr("results.cancel", shiny::isolate(settings())$lang)))
  schedule_compute <- function(id) {
    tok <- bump(id)
    busy_msg(id, tr("results.waiting", shiny::isolate(settings())$lang))
    later::later(function() {
      if (alive() && identical(st$tok[[id]], tok) && !is.null(st$inst[[id]])) shiny::withReactiveDomain(session, shiny::isolate(compute(id)))
    }, var_delay)
  }
  # Huella de los datos: cambia cuando cambian, para enviarlos al proceso
  # solo entonces.
  data_key <- function(ds) {
    if (!identical(ds, st$sent)) { st$sent <- ds; st$data_key <- st$data_key + 1L }
    st$data_key
  }
  compute <- function(id) {
    clear_stale(id)
    st$started[[id]] <- Sys.time()
    tok <- bump(id)
    inst <- st$inst[[id]]
    s <- shiny::isolate(settings())
    ds <- shiny::isolate(dataset())
    a <- get_analysis(inst$analysis)
    rs <- results_settings(s)
    if (is.null(ds) && a$status == "available") {
      if (!is.null(worker)) worker$drop(id)
      session$sendCustomMessage("cm-busy", list(id = id, on = FALSE))
      return(finish(id, results(note(tr("results.no_data", rs$lang)))))
    }
    if (!is.null(worker) && worker$ok()) {
      busy_msg(id, tr("results.computing", s$lang), cancel = TRUE)
      current <- function() alive() && identical(st$tok[[id]], tok) && !is.null(st$inst[[id]])
      in_session <- function(expr) shiny::withReactiveDomain(session, shiny::isolate(expr))
      worker$submit(
        id, "worker_run_analysis",
        args = list(analysis = inst$analysis, options = inst$options, lang = rs$lang, settings = rs),
        data = ds, data_key = data_key(ds),
        on_done = function(res) if (current()) in_session({
          session$sendCustomMessage("cm-busy", list(id = id, on = FALSE))
          finish(id, res)
        }),
        on_progress = function(text) if (current())
          busy_msg(id, tr("results.computing_step", s$lang, step = text), cancel = TRUE),
        on_cancel = function() if (current()) in_session({
          session$sendCustomMessage("cm-busy", list(id = id, on = FALSE))
          finish(id, cancelled_results(rs$lang))
        }),
        # Si falla el proceso, se calcula aquí.
        on_error = function(msg) if (current()) in_session(compute_here(id))
      )
      return(invisible())
    }
    compute_here(id)
  }
  # Cálculo en el proceso principal (sin segundo plano).
  compute_here <- function(id) {
    inst <- st$inst[[id]]
    s <- shiny::isolate(settings())
    # Indicador de "Calculando…" (y avance de los métodos largos) en la
    # cabecera del análisis; los mensajes llegan al navegador al momento.
    session$sendCustomMessage("cm-busy", list(id = id, on = TRUE, text = tr("results.computing", s$lang)))
    old <- options(comet.progress = function(text) session$sendCustomMessage("cm-busy", list(id = id, on = TRUE, text = tr("results.computing_step", s$lang, step = text))))
    on.exit({ options(old); session$sendCustomMessage("cm-busy", list(id = id, on = FALSE)) }, add = TRUE)
    rs <- results_settings(s)
    finish(id, run_analysis(inst$analysis, shiny::isolate(dataset()), inst$options, lang = rs$lang, settings = rs))
  }
  finish <- function(id, res) {
    if (is.null(st$res[[id]])) return(invisible())
    st$res[[id]](res)
    # Si un análisis tarda, se sugiere (una vez) desactivar la actualización
    # automática.
    secs <- if (is.null(st$started[[id]])) 0 else as.numeric(difftime(Sys.time(), st$started[[id]], units = "secs"))
    if (secs > 10 && auto_update() && !isTRUE(st$suggested)) {
      st$suggested <- TRUE
      shiny::showNotification(tr("results.suggest_manual", shiny::isolate(settings())$lang, secs = round(secs)),
                              type = "message", duration = 12)
    }
    ds <- shiny::isolate(dataset())
    if (length(res$save) && !is.null(ds)) {
      saved <- apply_saves(ds, res$save)
      if (length(saved$changed)) {
        # Consecuencia de un cambio ya anotado, no un paso más del historial.
        hist_note(); commit(saved$ds, structural = TRUE); hist_absorb()
        shiny::showNotification(tr("results.saved", shiny::isolate(settings())$lang, vars = paste(saved$changed, collapse = ", ")),
                                type = "message", duration = 4)
      }
    }
  }
  shiny::observeEvent(input$cm_cancel, {
    id <- input$cm_cancel$id
    if (!is.null(worker) && !is.null(id)) worker$cancel(id)
  })
  shiny::observeEvent(input$cm_rerun, {
    id <- input$cm_rerun$id
    if (!is.null(id) && !is.null(st$inst[[id]])) compute(id)
  })
  # Petición de cálculo tras un cambio: con "Actualizar los resultados
  # automáticamente" desactivado, el análisis queda pendiente (botón
  # Actualizar); si no, se calcula (con espera tras cambiar las variables).
  auto_update <- function() !isFALSE(shiny::isolate(settings())$auto_update)
  request <- function(id, delay = FALSE) {
    if (!auto_update()) return(mark_stale(id))
    if (delay) schedule_compute(id) else compute(id)
  }
  mark_stale <- function(id) {
    st$stale[[id]] <- TRUE
    bump(id)
    if (!is.null(worker)) worker$drop(id)
    session$sendCustomMessage("cm-busy", list(id = id, on = FALSE))
    session$sendCustomMessage("cm-stale", list(id = id, on = TRUE))
  }
  clear_stale <- function(id) {
    if (!isTRUE(st$stale[[id]])) return()
    st$stale[[id]] <- NULL
    session$sendCustomMessage("cm-stale", list(id = id, on = FALSE))
  }
  shiny::observeEvent(input$cm_update, {
    id <- input$cm_update$id
    if (!is.null(id) && !is.null(st$inst[[id]])) compute(id)
  })
  rerun_all <- function() for (id in names(st$inst)) request(id)

  add_analysis <- function(analysis_id, options = NULL, after = NULL, title = NULL, result = NULL, collapsed = NULL, id = NULL) {
    a <- get_analysis(analysis_id)
    # Todos los análisis y gráficos van a la misma lista de resultados.
    area <- "analysis"
    # Con `id`, un análisis eliminado que vuelve (Deshacer).
    if (is.null(id)) {
      st$counter <- st$counter + 1L
      id <- paste0("a", st$counter)
    }
    st$inst[[id]] <- list(id = id, analysis = analysis_id, area = area,
                          options = if (is.null(options)) default_options(a) else options, title = title,
                          collapsed = collapsed)
    st$res[[id]] <- shiny::reactiveVal(NULL)
    local({
      iid <- id
      output[[paste0("res_", iid)]] <- shiny::renderUI({
        r <- st$res[[iid]]()
        shiny::req(r)
        s <- res_view()
        syntax <- if (isTRUE(s$show_syntax) && !is.null(r$options)) {
          ds <- shiny::isolate(dataset())
          code <- paste(c(if (!is.null(ds)) dataset_code(ds),
                          analysis_syntax(st$inst[[iid]]$analysis, r$options)), collapse = "\n")
          htmltools::tags$div(
            class = "cm-syntax",
            htmltools::tags$div(class = "cm-syntax-head",
                                htmltools::tags$span(htmltools::tags$i(class = "bi bi-code-slash"), tr("analysis.syntax", s$lang)),
                                htmltools::tags$button(class = "cm-copy", type = "button",
                                                       `data-done` = tr("analysis.copied", s$lang),
                                                       tr("analysis.copy", s$lang))),
            htmltools::tags$pre(htmltools::HTML(paste0("<code>", htmltools::htmlEscape(code), "</code>")))
          )
        }
        rerun <- if (isTRUE(r$cancelled))
          htmltools::tags$button(type = "button", class = "btn btn-outline-primary btn-sm cm-rerun", `data-id` = iid,
                                 htmltools::tags$i(class = "bi bi-arrow-clockwise"), tr("results.rerun", s$lang))
        htmltools::tagList(syntax, render_results(r, s$rs), rerun)
      })
    })
    # Con un resultado guardado (proyecto abierto), no se recalcula.
    if (!is.null(result)) st$res[[id]](result) else compute(id)
    current <- ids[[area]]
    pos <- if (!is.null(after) && after %in% current) match(after, current) else length(current)
    ids[[area]] <- append(current, id, after = pos)
    active[[area]] <- id
    shiny::updateTabsetPanel(session, "view", view_of(area))
    # El visor va directamente al nuevo análisis.
    session$sendCustomMessage("cm-goto-result", list(id = id))
  }

  remove_analysis <- function(id) {
    inst <- st$inst[[id]]
    if (is.null(inst)) return()
    area <- inst$area
    if (!is.null(worker)) worker$drop(id)
    # Por si vuelve con Deshacer: sin cambios en los datos, no se recalcula.
    st$gone[[id]] <- list(ds = shiny::isolate(dataset()), options = inst$options, result = shiny::isolate(st$res[[id]]()), collapsed = inst$collapsed)
    st$inst[[id]] <- NULL; st$res[[id]] <- NULL
    ids[[area]] <- setdiff(ids[[area]], id)
    if (identical(active[[area]], id)) active[[area]] <- if (length(ids[[area]])) utils::tail(ids[[area]], 1) else NULL
  }

  # Datos: abrir ------------------------------------------------------------------
  load_dataset <- function(ds) {
    for (id in names(st$inst)) remove_analysis(id)
    selected_var(NULL)
    commit(ds, structural = TRUE)
    # Unos datos recién importados ya están en su archivo: no cuentan como cambio sin guardar.
    saved$rebase <- TRUE
    if (ncol(ds$data)) {
      shiny::showNotification(L("data.loaded", name = ds$name, n = nrow(ds$data), nvars = ncol(ds$data)),
                              type = "message", duration = 4)
    }
    hist_reset()
  }
  request_dataset <- function(ds) {
    if (length(st$inst)) {
      st$pending <- ds
      shiny::showModal(shiny::modalDialog(
        title = L("data.replace_title"), L("data.replace_text"),
        footer = htmltools::tagList(
          shiny::modalButton(L("common.cancel")),
          shiny::actionButton("confirm_replace", L("common.continue"), class = "btn-primary")
        )
      ))
    } else load_dataset(ds)
  }
  shiny::observeEvent(input$confirm_replace, {
    shiny::removeModal()
    if (!is.null(st$pending)) load_dataset(st$pending)
    st$pending <- NULL
  })
  shiny::observeEvent(input$file, {
    f <- input$file
    ds <- tryCatch(
      {
        d <- read_data(f$datapath, name = tools::file_path_sans_ext(f$name), ext = tools::file_ext(f$name))
        d$source <- f$name
        d
      },
      comet_bad_format = function(e) { shiny::showNotification(L("data.bad_format"), type = "error"); NULL },
      error = function(e) { shiny::showNotification(L("data.read_error", error = conditionMessage(e)), type = "error"); NULL }
    )
    if (!is.null(ds)) request_dataset(ds)
  })

  shiny::observeEvent(input$ribbon_action, {
    action <- input$ribbon_action$action
    ds <- dataset()
    switch(action,
      example = request_dataset(example_dataset()),
      blank = request_dataset(comet_dataset(data.frame(), name = L("data.untitled"))),
      new_variable = if (!is.null(ds)) {
        ds <- add_variable(ds)
        commit(ds, structural = TRUE)
        select_and_focus(utils::tail(names(ds$vars), 1))
      },
      new_case = if (!is.null(ds)) commit(add_rows(ds, 1), structural = TRUE),
      compute = tfs$compute(),
      recode = tfs$transform(),
      filter = tfs$filter(),
      restructure = rss$restructure(),
      merge = rss$merge(),
      split = rss$split(),
      weight = rss$weight(),
      assistant = show_assistant("visual"),
      assistant_analysis = show_assistant("analysis"),
      about = shiny::showModal(about_modal(L, ui_lang())),
      export = show_export(),
      new_project = if (is.null(ds) && !length(st$inst) && quali_is_empty(shiny::isolate(hub$q()))) new_project() else shiny::showModal(shiny::modalDialog(
        title = L("project.new_title"), L("project.new_text"), easyClose = TRUE,
        footer = htmltools::tagList(shiny::modalButton(L("common.cancel")),
                                    shiny::actionButton("confirm_new_project", L("common.continue"), class = "btn-primary"))))
    )
  })

  select_and_focus <- function(var) {
    selected_var(var)
    session$onFlushed(function() session$sendCustomMessage("focus-var-name", list()), once = TRUE)
  }

  # Datos: calcular, transformar y filtrar (R/app_transform.R).
  tfs <- transform_server(input, output, session, dataset,
                          apply_ds = function(ds) { hist_note(); commit(ds, structural = TRUE) }, L = L,
                          select = function(v) selected_var(v), lang = function() shiny::isolate(settings())$lang)

  # Datos: reestructurar, combinar, segmentar y ponderar (R/app_restructure.R).
  rss <- restructure_server(input, output, session, dataset,
                            apply_ds = function(ds) { hist_note(); commit(ds, structural = TRUE) }, L = L,
                            lang = function() shiny::isolate(settings())$lang, n_analyses = function() length(st$inst))

  # Datos: edición en la hoja -------------------------------------------------------
  shiny::observeEvent(input$grid_edits, {
    ds <- dataset()
    shiny::req(ds)
    hist_note()
    edits <- input$grid_edits$edits
    n_before <- nrow(ds$data)
    types_before <- vapply(ds$vars, `[[`, "", "type")
    cells <- list()
    for (e in edits) {
      row <- as.integer(e$row); var <- e$var
      if (is.na(row) || row < 1 || !var %in% names(ds$vars)) next
      new <- tryCatch(set_cell(ds, row, var, e$value), comet_not_numeric = function(err) {
        shiny::showNotification(L("data.cell_error", var = var, value = e$value), type = "error")
        NULL
      }, comet_derived_variable = function(err) NULL)
      if (!is.null(new)) ds <- new
      field <- paste0("f", match(var, names(ds$vars)))
      value <- if (row <= nrow(ds$data)) ds$data[[var]][row] else NA
      cells[[length(cells) + 1]] <- list(row = row, field = field, value = if (is.na(value)) NULL else value)
    }
    old <- dataset()
    ds <- commit(ds)
    # Celdas de las variables calculadas que han cambiado y casos que cumplen
    # el filtro.
    for (d in derived_variables(ds)) {
      a <- ds$data[[d]]; b <- old$data[[d]]
      n <- length(a)
      if (length(b) < n) b <- c(b, rep(NA, n - length(b)))
      changed <- which(xor(is.na(a), is.na(b[seq_len(n)])) | (!is.na(a) & !is.na(b[seq_len(n)]) & a != b[seq_len(n)]))
      field <- paste0("f", match(d, names(ds$vars)))
      for (row in changed) cells[[length(cells) + 1]] <- list(row = row, field = field, value = if (is.na(a[row])) NULL else a[row])
    }
    types_after <- vapply(ds$vars, `[[`, "", "type")
    if (!identical(types_before, types_after)) {
      commit(ds, structural = TRUE)
    } else {
      session$sendCustomMessage("grid-update", list(cells = cells, n = nrow(ds$data), excluded = I(excluded_rows(ds))))
      if (nrow(ds$data) != n_before) meta_rev(meta_rev() + 1)
    }
  })

  shiny::observeEvent(input$grid_action, {
    ds <- dataset()
    shiny::req(ds)
    hist_note()
    a <- input$grid_action
    switch(a$action,
      insert_variable = {
        pos <- match(a$var, names(ds$vars))
        ds <- add_variable(ds, after = pos - 1)
        commit(ds, structural = TRUE)
        select_and_focus(names(ds$vars)[pos])
      },
      delete_variable = {
        commit(remove_variables(ds, a$var), structural = TRUE)
        if (identical(selected_var(), a$var)) selected_var(NULL)
      },
      insert_case = commit(insert_rows(ds, as.integer(a$row)), structural = TRUE),
      delete_case = commit(remove_rows(ds, as.integer(a$row)), structural = TRUE),
      new_variable_with_value = {
        value <- a$value
        measure <- if (!is.na(parse_numbers(value))) "continuous" else "nominal"
        ds <- add_variable(ds, measure = measure)
        name <- utils::tail(names(ds$vars), 1)
        ds <- set_cell(ds, as.integer(a$row), name, value)
        commit(ds, structural = TRUE)
        selected_var(name)
      }
    )
  })

  shiny::observeEvent(input$grid_selected, {
    ds <- dataset()
    if (!is.null(ds) && input$grid_selected %in% names(ds$vars)) selected_var(input$grid_selected)
  })

  # Datos: editor de variables ------------------------------------------------------
  shiny::observeEvent(input$var_edit, {
    ds <- dataset()
    e <- input$var_edit
    shiny::req(ds, e$var %in% names(ds$vars))
    hist_note()
    fail <- function(key) {
      shiny::showNotification(L(key, var = e$var), type = "error")
      meta_rev(meta_rev() + 1)  # vuelve a dibujar el editor con los valores guardados
      NULL
    }
    new <- tryCatch(
      switch(e$field,
        name = rename_variable(ds, e$var, e$value),
        label = set_variable_info(ds, e$var, label = e$value),
        display = set_display_name(ds, e$var, e$value),
        measure = set_measure(ds, e$var, e$value),
        values = {
          rows <- e$value
          values <- data.frame(
            value = vapply(rows, function(r) as.character(r$value %||% ""), ""),
            label = vapply(rows, function(r) as.character(r$label %||% ""), ""),
            stringsAsFactors = FALSE
          )
          set_variable_info(ds, e$var, values = values)
        },
        missing = set_variable_info(ds, e$var, missing = strsplit(e$value, "[;[:space:]]+")[[1]]),
        decimals = set_decimals(ds, e$var, if (nzchar(trimws(e$value))) e$value else NA),
        freeze = freeze_variable(ds, e$var),
        edit_derived = { tfs$edit(e$var); NULL },
        fill_values = {
          v <- ds$vars[[e$var]]
          x <- ds$data[[e$var]]
          present <- unique(as.character(x[!is.na(x) & !(as.character(x) %in% v$missing)]))
          present <- present[nzchar(trimws(present))]
          present <- if (v$type == "numeric") present[order(as.numeric(present))] else sort(present)
          extra <- setdiff(present, v$values$value)
          set_variable_info(ds, e$var, values = rbind(v$values, data.frame(value = extra, label = extra)))
        },
        NULL
      ),
      comet_bad_name = function(err) fail("variable.name_error"),
      comet_not_numeric = function(err) fail(if (e$field == "measure") "data.measure_error" else "variable.numeric_error"),
      comet_bad_decimals = function(err) fail("variable.decimals_error")
    )
    if (is.null(new)) return()
    if (e$field == "name") {
      new_name <- names(new$vars)[match(e$var, names(ds$vars))]
      for (id in names(st$inst)) {
        st$inst[[id]]$options <- lapply(st$inst[[id]]$options, function(o) {
          if (is.character(o)) o[o == e$var] <- new_name
          o
        })
      }
      selected_var(new_name)
    }
    # Los decimales solo cambian la presentación: no se recalculan los análisis.
    if (e$field == "decimals") st$skip_rerun <- TRUE
    commit(new, structural = TRUE)
  })

  # Los análisis se recalculan cuando cambian los datos (con una pequeña espera
  # para no recalcular con cada pulsación al editar).
  data_changed <- shiny::debounce(shiny::reactive({ dataset(); meta_rev() }), 400)
  shiny::observeEvent(data_changed(), ignoreInit = TRUE, {
    # Al abrir un proyecto con sus resultados guardados, no se recalcula.
    if (isTRUE(st$skip_rerun)) { st$skip_rerun <- FALSE; return() }
    rerun_all()
  })

  # Análisis: alta, selección y opciones ----------------------------------------------
  shiny::observeEvent(input$new_analysis, {
    id <- input$new_analysis$id
    a <- tryCatch(get_analysis(id), error = function(e) NULL)
    shiny::req(a)
    shiny::removeModal()
    if (a$status != "available") {
      shiny::showNotification(L("results.planned"), type = "message", duration = 3)
      return()
    }
    hist_note()
    add_analysis(id)
  })
  shiny::observeEvent(input$select_instance, {
    inst <- st$inst[[input$select_instance]]
    if (!is.null(inst)) active[[inst$area]] <- inst$id
  })
  # Pulsar la cabecera del análisis desplegado lo pliega.
  shiny::observeEvent(input$toggle_instance, {
    inst <- st$inst[[input$toggle_instance$id]]
    if (is.null(inst)) return()
    # Con el resultado plegado en el visor, pulsar siempre despliega los dos.
    opening <- !identical(active[[inst$area]], inst$id) || isTRUE(inst$collapsed)
    active[[inst$area]] <- if (opening) inst$id else NULL
    # Al desplegarlo en las opciones, también en el visor (Pablo, 26-12).
    if (opening && isTRUE(inst$collapsed)) {
      st$inst[[inst$id]]$collapsed <- FALSE
      session$sendCustomMessage("cm-expand-result", list(id = inst$id))
    }
  })
  shiny::observeEvent(input$remove_instance, { hist_note(); remove_analysis(input$remove_instance) })
  # Eliminar pide confirmación (para no perder análisis por error).
  shiny::observeEvent(input$remove_request, {
    id <- input$remove_request$id
    inst <- st$inst[[id]]
    if (is.null(inst)) return()
    lang <- settings()$lang
    st$pending_remove <- id
    shiny::showModal(shiny::modalDialog(
      title = tr("results.remove_title", lang),
      htmltools::tags$p(class = "cm-confirm", tr("results.remove_body", lang, name = instance_title(inst, get_analysis(inst$analysis), lang))),
      footer = htmltools::tagList(
        shiny::modalButton(tr("common.cancel", lang)),
        shiny::actionButton("confirm_remove", tr("results.remove_confirm", lang), class = "cm-btn-remove")
      ),
      easyClose = TRUE, size = "m"
    ))
  })
  shiny::observeEvent(input$confirm_remove, {
    shiny::removeModal()
    if (!is.null(st$pending_remove)) { hist_note(); remove_analysis(st$pending_remove) }
    st$pending_remove <- NULL
  })
  # Plegar o desplegar un análisis en el visor (se recuerda al redibujar).
  shiny::observeEvent(input$collapse_instance, {
    id <- input$collapse_instance$id
    if (!is.null(st$inst[[id]])) st$inst[[id]]$collapsed <- isTRUE(input$collapse_instance$collapsed)
  })
  # Nuevo orden de los análisis (arrastrados en el índice); los resultados lo siguen.
  shiny::observeEvent(input$reorder_instances, {
    new <- as.character(unlist(input$reorder_instances$ids))
    for (ar in c("analysis", "visual")) {
      cur <- shiny::isolate(ids[[ar]])
      if (length(cur) && setequal(cur, new) && length(cur) == length(new)) ids[[ar]] <- new
    }
  })
  shiny::observeEvent(input$duplicate_instance, {
    src <- st$inst[[input$duplicate_instance$id]]
    hist_note()
    if (!is.null(src)) add_analysis(src$analysis, options = src$options, after = src$id, title = src$title)
  })
  # Nombre del análisis editado en el visor de resultados (vacío: el original).
  shiny::observeEvent(input$rename_instance, {
    id <- input$rename_instance$id
    if (is.null(st$inst[[id]])) return()
    title <- trimws(gsub("[\r\n]+", " ", as.character(input$rename_instance$title)))
    st$inst[[id]]$title <- if (nzchar(title)) title else NULL
    titles_rev(titles_rev() + 1)
  })
  # SEM: «Estimar» guarda la clave de la especificación actual; el análisis
  # solo estima si coincide (ver run_sem()).
  shiny::observeEvent(input$sem_estimate, {
    id <- input$sem_estimate$id
    inst <- st$inst[[id]]
    if (is.null(inst)) return()
    a <- get_analysis(inst$analysis)
    if (!"estimate" %in% vapply(flatten_options(a$options), `[[`, "", "id")) return()
    ro <- apply_visibility(a, resolve_options(a, inst$options, shiny::isolate(dataset())))
    st$inst[[id]]$options$estimate <- sem_key(ro)
    request(id)
  })
  # Botones de acción de las opciones. SEM: «Pasar a sintaxis de lavaan» y
  # «Volver al constructor de COMET».
  shiny::observeEvent(input$option_action, {
    ac <- input$option_action
    id <- ac$id; inst <- st$inst[[id]]
    if (is.null(inst)) return()
    lang <- ui_lang()
    T <- function(es, en) if (lang == "es") es else en
    if (identical(ac$action, "sem_to_syntax")) {
      a <- get_analysis(inst$analysis)
      ds <- shiny::isolate(dataset())
      opts <- resolve_options(a, inst$options, ds)
      if (any(vapply(sem_products(sem_spec(opts)), `[[`, TRUE, "latent"))) {
        shiny::showNotification(T("Las interacciones con variables latentes no se pueden escribir en sintaxis de lavaan (necesitan indicadores producto): para pasar a sintaxis, qu\u00edtalas antes.",
                                  "Interactions with latent variables cannot be written in lavaan syntax (they need product indicators): remove them before switching to syntax."),
                                type = "warning", duration = 8)
        return()
      }
      cats <- tryCatch(sem_categorical(opts, analysis_data(ds)), error = function(e) list())
      if (length(intersect(names(cats), sem_spec(opts)$vars))) {
        shiny::showNotification(T(paste("Las variables categ\u00f3ricas (nominales u ordinales tratadas como categ\u00f3ricas) entran como variables ficticias,",
                                        "que no est\u00e1n en los datos: para pasar a sintaxis, crea antes las ficticias con Calcular o qu\u00edtalas del modelo."),
                                  paste("Categorical variables (nominal, or ordinal treated as categorical) enter as dummy variables, which are not in the data:",
                                        "to switch to syntax, first create the dummies with Compute or remove them from the model.")),
                                type = "warning", duration = 9)
        return()
      }
      txt <- sem_builder_syntax(opts)
      if (is.null(txt)) {
        shiny::showNotification(T("Para pasar a sintaxis, los nombres de las variables deben valer como nombres de lavaan (letras, n\u00fameros, punto o gui\u00f3n bajo).",
                                  "To switch to syntax, the variable names must be valid lavaan names (letters, digits, dot or underscore)."),
                                type = "warning", duration = 6)
        return()
      }
      opts$syntax <- txt
      st$inst[[id]]$options <- opts
      panel_rev[[inst$area]] <- shiny::isolate(panel_rev[[inst$area]]) + 1
      request(id)
    }
    # Vuelta al constructor: conserva lo que tenía antes de pasar a sintaxis.
    if (identical(ac$action, "sem_to_builder") && sem_uses_syntax(inst$options)) {
      st$inst[[id]]$options$syntax <- ""
      panel_rev[[inst$area]] <- shiny::isolate(panel_rev[[inst$area]]) + 1
      request(id)
      shiny::showNotification(T("Modelo del constructor recuperado. Con Deshacer se vuelve a la sintaxis.",
                                "Model of the builder restored. Undo returns to the syntax."), type = "message", duration = 5)
    }
  })
  # SEM: importar el modelo de medida de un Análisis factorial del proyecto.
  sem_import_target <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$sem_import, {
    id <- input$sem_import$id
    lang <- ui_lang()
    T <- function(es, en) if (lang == "es") es else en
    afs <- Filter(function(i) identical(i$analysis, "factor"), st$inst)
    if (!length(afs)) {
      shiny::showNotification(T("No hay ning\u00fan An\u00e1lisis factorial en el proyecto.", "There is no Factor analysis in the project."),
                              type = "warning", duration = 4)
      return()
    }
    a <- get_analysis("factor")
    ds <- shiny::isolate(dataset())
    # Cada análisis, con los nombres de sus factores (o por qué no se puede copiar).
    labs <- vapply(afs, function(i) {
      res <- if (!is.null(st$res[[i$id]])) tryCatch(shiny::isolate(st$res[[i$id]]()), error = function(e) NULL) else NULL
      imp <- tryCatch(sem_import_measurement(i$options, res, names(ds$data)), error = function(e) NULL)
      what <- if (is.null(imp)) T("sin modelo que copiar (en un AFE, calc\u00falalo antes)", "no model to copy (for an EFA, run it first)")
              else paste(vapply(imp$factors, `[[`, "", "name"), collapse = ", ")
      paste0(instance_title(i, a, lang), " (", if (i$options$model %in% c("cfa", "ecfa")) T("AFC", "CFA") else T("AFE", "EFA"), "): ", what)
    }, "")
    ch <- stats::setNames(vapply(afs, `[[`, "", "id"), labs)
    sem_import_target(id)
    shiny::showModal(shiny::modalDialog(
      title = T("Importar el modelo de medida", "Import the measurement model"),
      shiny::checkboxGroupInput("sem_import_from", T("An\u00e1lisis factoriales", "Factor analyses"), choices = ch, selected = ch[[1]]),
      htmltools::tags$p(class = "cm-muted", T(paste("Del AFC se copian sus factores; del AFE, cada \u00edtem en el factor en el que m\u00e1s carga (si es al menos .30).",
                                                   "Tambi\u00e9n las correlaciones entre errores y el estimador. Las variables latentes que ya hubiera se sustituyen."),
                                             paste("From a CFA, its factors are copied; from an EFA, each item in the factor where it loads most (if at least .30).",
                                                   "The error correlations and the estimator too. Any existing latent variables are replaced."))),
      footer = htmltools::tagList(shiny::modalButton(T("Cancelar", "Cancel")),
                                  shiny::actionButton("sem_import_go", T("Importar", "Import"), class = "btn-primary")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$sem_import_go, {
    id <- sem_import_target(); srcs <- input$sem_import_from
    shiny::removeModal()
    inst <- st$inst[[id]]
    if (is.null(inst) || !length(srcs)) return()
    lang <- ui_lang()
    T <- function(es, en) if (lang == "es") es else en
    ds <- shiny::isolate(dataset())
    imps <- lapply(srcs, function(src) {
      af <- st$inst[[src]]
      if (is.null(af)) return(NULL)
      res <- if (!is.null(st$res[[src]])) tryCatch(shiny::isolate(st$res[[src]]()), error = function(e) NULL) else NULL
      sem_import_measurement(af$options, res, names(ds$data))
    })
    imp <- sem_import_merge(imps)
    if (is.null(imp)) {
      shiny::showNotification(T("Ning\u00fan An\u00e1lisis factorial elegido tiene un modelo de medida que copiar (en un AFE, calc\u00falalo antes).",
                                "None of the chosen Factor analyses has a measurement model to copy (for an EFA, run it first)."), type = "warning", duration = 5)
      return()
    }
    a <- get_analysis(inst$analysis)
    # Asignación directa: modifyList fusionaría las listas sin nombres (y perdería los factores).
    opts <- inst$options
    for (k in c("items", "factors", "error_cors", "estimator")) opts[k] <- list(imp[[k]])
    st$inst[[id]]$options <- resolve_options(a, opts, ds)
    panel_rev[[inst$area]] <- shiny::isolate(panel_rev[[inst$area]]) + 1
    msg <- T(sprintf("Importadas %d variables latentes.", length(imp$factors)), sprintf("%d latent variables imported.", length(imp$factors)))
    if (any(vapply(imps, is.null, TRUE)))
      msg <- paste(msg, T("Alg\u00fan an\u00e1lisis no ten\u00eda modelo que copiar.", "Some analysis had no model to copy."))
    if (length(imp$shared))
      msg <- paste(msg, T(sprintf("Ojo: %s quedan en m\u00e1s de una variable latente.", paste(imp$shared, collapse = ", ")),
                          sprintf("Note: %s are in more than one latent variable.", paste(imp$shared, collapse = ", "))))
    shiny::showNotification(msg, type = if (length(imp$shared)) "warning" else "message", duration = if (length(imp$shared)) 8 else 3)
    request(id)
  })
  # SEM: lo que se hace en el diagrama (efectos, covarianzas, correlaciones
  # entre errores, igualdades y posiciones). Se deshace con el historial común.
  sem_hist_ids <- c("paths", "error_cors", "equalities", ".sem_pos")
  sem_commit <- function(id, new_opts) { hist_note(); sem_apply(id, new_opts) }
  # Aviso cuando una variable cambia de papel al añadir o quitar efectos
  # (Pablo, 19-12): lo que cambia en el modelo.
  sem_role_notice <- function(old, new) {
    ch <- sem_role_changes(old, new)
    lang <- shiny::isolate(ui_lang())
    T <- function(es, en) if (lang == "es") es else en
    q <- function(v) paste0("\u00ab", v, "\u00bb", collapse = ", ")
    if (length(ch$to_endo))
      shiny::showNotification(T(sprintf(paste("%s recibe ahora un efecto y pasa a ser end\u00f3gena: sus covarianzas con las ex\u00f3genas",
                                              "dejan de estimarse y su varianza pasa a ser residual."), q(ch$to_endo)),
                                sprintf(paste("%s now receives an effect and becomes endogenous: its covariances with the exogenous variables",
                                              "are no longer estimated and its variance becomes a residual variance."), q(ch$to_endo))),
                              type = "message", duration = 7)
    if (length(ch$to_exo))
      shiny::showNotification(T(sprintf("%s ya no recibe efectos y vuelve a ser ex\u00f3gena.", q(ch$to_exo)),
                                sprintf("%s no longer receives effects and is exogenous again.", q(ch$to_exo))),
                              type = "message", duration = 5)
  }
  # Variables nominales del modelo (no pueden recibir efectos).
  sem_nominal <- function(opts) {
    ds <- shiny::isolate(dataset())
    if (is.null(ds)) return(character(0))
    ms <- c("nominal", if (isTRUE(opts$ord_categorical)) "ordinal")
    intersect(as.character(opts$observed), variables_by_measure(ds, ms))
  }
  # Opciones nuevas del análisis: se guardan, se llevan al panel de opciones
  # (efectos, igualdades y correlaciones entre errores) y se recalcula.
  sem_apply <- function(id, opts) {
    ds <- shiny::isolate(dataset())
    opts$paths <- normalize_paths(opts$paths, sem_roles(opts))
    sem_role_notice(st$inst[[id]]$options, opts)
    opts <- sem_keep_moved(st$inst[[id]]$options, opts)
    st$inst[[id]]$options <- opts
    session$sendCustomMessage("paths-update", list(id = option_input_id(id, "paths"), roles = lapply(sem_roles(opts), I),
                                                   multigroup = length(opts$group) > 0,
                                                   value = jsonlite::fromJSON(paths_json(opts$paths), simplifyVector = FALSE)))
    session$sendCustomMessage("eqs-update", list(id = option_input_id(id, "equalities"),
                                                 params = jsonlite::fromJSON(sem_params_json(opts, ds), simplifyVector = FALSE),
                                                 value = jsonlite::fromJSON(eqs_json(opts$equalities), simplifyVector = FALSE)))
    a <- get_analysis(st$inst[[id]]$analysis)
    eo <- Filter(function(o) o$id == "error_cors", flatten_options(a$options))
    if (length(eo)) {
      sel <- as.character(opts$error_cors %||% character(0))
      ch <- eo[[1]]$choices(opts)
      shiny::updateSelectizeInput(session, option_input_id(id, "error_cors"), choices = c(intersect(sel, ch), setdiff(ch, sel)),
                                  selected = sel)
    }
    request(id)
  }
  # SEM: variable movida en el diagrama (modo Mover) o «Recolocar».
  shiny::observeEvent(input$sem_move, {
    m <- input$sem_move
    id <- m$id; inst <- st$inst[[id]]
    if (is.null(inst)) return()
    opts <- inst$options
    if (isTRUE(m$reset)) opts[[".sem_pos"]] <- NULL
    else {
      # Una o varias variables (o indicadores, "<latente>::<ítem>") movidas a la vez.
      moves <- if (!is.null(m$moves)) m$moves else list(list(name = m$name, dx = m$dx, dy = m$dy))
      pos <- opts[[".sem_pos"]] %||% list()
      for (mv in moves) {
        nm <- as.character(mv$name)
        if (length(nm) != 1 || !nzchar(nm)) next
        old <- as.numeric(unlist(pos[[nm]] %||% c(0, 0)))
        pos[[nm]] <- round(old + c(as.numeric(mv$dx), as.numeric(mv$dy)), 2)
      }
      opts[[".sem_pos"]] <- pos
    }
    sem_commit(id, opts)
  })
  # SEM: arco de una covarianza o correlación entre errores arrastrado en el
  # modo Mover (0.1.12): se guarda el factor de su curvatura.
  shiny::observeEvent(input$sem_bend, {
    m <- input$sem_bend
    id <- m$id; inst <- st$inst[[id]]
    key <- as.character(m$key %||% "")
    r <- suppressWarnings(as.numeric(m$ratio))
    if (is.null(inst) || length(key) != 1 || !grepl("^(cov|err):", key) || length(r) != 1 || !is.finite(r) || r <= 0) return()
    opts <- inst$options
    pos <- opts[[".sem_pos"]] %||% list()
    old <- suppressWarnings(as.numeric(unlist(pos[[paste0("~", key)]]))[1])
    # Sin mover todavía: el factor con el que se dibujó (negativo, al otro lado).
    if (length(old) != 1 || !is.finite(old)) old <- suppressWarnings(as.numeric(m$base %||% 1))[1]
    if (length(old) != 1 || !is.finite(old) || old == 0) old <- 1
    pos[[paste0("~", key)]] <- round(sign(old) * min(4.5, max(.1, abs(old) * r)), 3)
    opts[[".sem_pos"]] <- pos
    sem_commit(id, opts)
  })
  # SEM: «Covarianzas tenues», en la barra del diagrama. Solo cambia el dibujo.
  shiny::observeEvent(input$sem_exo, {
    id <- input$sem_exo$id; inst <- st$inst[[id]]
    if (is.null(inst)) return()
    hist_note()
    now <- inst$options$diagram_exo
    to <- if (is.null(now) || identical(now, "faint")) "normal" else "faint"
    st$inst[[id]]$options$diagram_exo <- to
    shiny::updateRadioButtons(session, option_input_id(id, "diagram_exo"), selected = to)
    request(id)
  })
  # SEM: efectos dibujados en el diagrama (modo Conectar): de una o varias
  # variables a otra, o de una o varias moderadoras a un efecto. Dibujar un
  # efecto que ya existe lo quita; dibujarlo al revés lo invierte; soltar una
  # moderadora en un efecto que ya modera quita solo la moderación (Pablo,
  # 17-12). Los papeles no cambian: un efecto imposible con ellos se avisa.
  shiny::observeEvent(input$sem_edit, {
    e <- input$sem_edit
    id <- e$id
    inst <- st$inst[[id]]
    if (is.null(inst) || is.null(e$from) || is.null(e$to)) return()
    opts <- inst$options
    roles <- sem_roles(opts)
    paths <- normalize_paths(opts$paths, roles)
    froms <- unique(as.character(unlist(e$from))); to <- as.character(e$to)
    lang <- ui_lang()
    T <- function(es, en) if (lang == "es") es else en
    is_reg <- function(p, f, d) p$type == "reg" && identical(sort(p$from), sort(f)) && p$to == d
    has <- function(f, d) any(vapply(paths, is_reg, TRUE, f = f, d = d))
    drop <- function(f, d) paths <<- Filter(function(p) !is_reg(p, f, d), paths)
    bad <- character(0); warn_main <- FALSE; changed <- FALSE
    nominal <- sem_nominal(opts)
    if (!is.null(e$x)) {
      x <- as.character(e$x)
      for (w in froms) {
        if (has(c(x, w), to)) { drop(c(x, w), to); changed <- TRUE; next }
        if (w %in% c(x, to) || to %in% nominal || !sem_path_allowed(w, to, "reg", roles) || !sem_path_allowed(x, to, "reg", roles)) { bad <- c(bad, w); next }
        if (!has(w, to)) paths <- c(paths, list(list(from = w, to = to, type = "reg", eq = "")))
        paths <- c(paths, list(list(from = c(x, w), to = to, type = "reg", eq = "")))
        changed <- TRUE
      }
      msg_bad <- T("Esa variable no puede moderar ese efecto: debe poder predecir la variable a la que llega.",
                   "That variable cannot moderate that effect: it must be able to predict the variable the effect points to.")
    } else {
      for (from in froms) {
        f <- from; d <- to
        if (f == d) next
        if (has(f, d)) {
          # Quitar. Si modera ese efecto o es su moderadora, la interacción se queda (con aviso).
          drop(f, d); changed <- TRUE
          if (any(vapply(paths, function(p) p$type == "reg" && length(p$from) == 2 && p$to == d && f %in% p$from, TRUE))) warn_main <- TRUE
          next
        }
        if (d %in% nominal) { bad <- c(bad, from); next }
        if (has(d, f) && sem_path_allowed(f, d, "reg", roles)) {
          # Al revés: se invierte.
          drop(d, f); paths <- c(paths, list(list(from = f, to = d, type = "reg", eq = ""))); changed <- TRUE
          next
        }
        # Si el sentido no es posible pero el contrario sí, se usa el contrario (con una sola variable de origen).
        if (length(froms) == 1 && !sem_path_allowed(f, d, "reg", roles) && sem_path_allowed(d, f, "reg", roles)) {
          if (has(d, f)) { drop(d, f); changed <- TRUE; next }
          f <- to; d <- from
        }
        if (!sem_path_allowed(f, d, "reg", roles)) { bad <- c(bad, from); next }
        paths <- c(paths, list(list(from = f, to = d, type = "reg", eq = ""))); changed <- TRUE
      }
      msg_bad <- T(paste("Una variable nominal no puede recibir efectos: entra como variables ficticias, que solo pueden ser predictoras o moderadoras.",
                         "Para que reciba efectos har\u00eda falta otro tipo de modelo (p. ej., una regresi\u00f3n log\u00edstica o multinomial)."),
                   paste("A nominal variable cannot receive effects: it enters as dummy variables, which can only be predictors or moderators.",
                         "For it to receive effects, another kind of model would be needed (e.g., a logistic or multinomial regression)."))
    }
    if (length(bad)) shiny::showNotification(if (changed) paste0(msg_bad, " (", paste(bad, collapse = ", "), ")") else msg_bad,
                                             type = "warning", duration = 5)
    if (!changed) return()
    new <- opts; new$paths <- normalize_paths(paths, roles)
    if (!is.null(sem_cycle(sem_spec(new)))) {
      shiny::showNotification(T("Ese efecto formar\u00eda un ciclo.", "That effect would form a cycle."), type = "warning", duration = 4)
      return()
    }
    if (warn_main)
      shiny::showNotification(T(paste("Sin el efecto directo, la interacci\u00f3n es dif\u00edcil de interpretar y depende del centrado",
                                      "(principio de marginalidad). El efecto quitado no se dibuja."),
                                paste("Without the direct effect, the interaction is hard to interpret and depends on centering",
                                      "(principle of marginality). The removed effect is not drawn.")), type = "warning", duration = 7)
    sem_commit(id, new)
  })
  # SEM: Correlacionar en el diagrama. Entre dos variables del modelo
  # estructural: entre exógenas, quita o vuelve a poner su covarianza (están
  # por defecto); entre mediadoras o endógenas, pone o quita la correlación de
  # sus residuos. Entre dos indicadores: la correlación entre sus errores.
  shiny::observeEvent(input$sem_cov, {
    e <- input$sem_cov
    id <- e$id; inst <- st$inst[[id]]
    a <- as.character(e$a); b <- as.character(e$b)
    if (is.null(inst) || length(a) != 1 || length(b) != 1 || a == b) return()
    lang <- ui_lang()
    T <- function(es, en) if (lang == "es") es else en
    opts <- inst$options; new <- opts
    roles <- sem_roles(opts)
    ia <- grepl("::", a, fixed = TRUE); ib <- grepl("::", b, fixed = TRUE)
    if (ia != ib) {
      shiny::showNotification(T("Solo se correlacionan dos indicadores (sus errores) o dos variables del modelo estructural.",
                                "Only two indicators (their errors) or two variables of the structural model can be correlated."),
                              type = "warning", duration = 5)
      return()
    }
    if (ia) {
      ia_ <- sub("^.*::", "", a); ib_ <- sub("^.*::", "", b)
      if (ia_ == ib_) return()
      ec <- as.character(opts$error_cors %||% character(0))
      k1 <- paste(ia_, ib_, sep = " \u2013 "); k2 <- paste(ib_, ia_, sep = " \u2013 ")
      if (any(c(k1, k2) %in% ec)) new$error_cors <- setdiff(ec, c(k1, k2))
      else {
        items <- as.character(opts$items)
        new$error_cors <- c(ec, if (match(ia_, items, nomatch = 0) <= match(ib_, items, nomatch = 0)) k1 else k2)
      }
    } else {
      paths <- normalize_paths(opts$paths, roles)
      pair <- function(p) p$type != "reg" && setequal(c(p$from, p$to), c(a, b))
      exo_pair <- a %in% roles$exo && b %in% roles$exo
      if (exo_pair) {
        if (any(vapply(paths, function(p) pair(p) && p$type == "nocov", TRUE))) paths <- Filter(Negate(pair), paths)
        else paths <- c(Filter(Negate(pair), paths), list(list(from = a, to = b, type = "nocov", eq = "")))
      } else if (sem_path_allowed(a, b, "cov", roles)) {
        if (any(vapply(paths, pair, TRUE))) paths <- Filter(Negate(pair), paths)
        else paths <- c(paths, list(list(from = a, to = b, type = "cov", eq = "")))
      } else {
        shiny::showNotification(T(paste("Solo se correlacionan dos ex\u00f3genas o los residuos de dos end\u00f3genas;",
                                        "no una ex\u00f3gena con una end\u00f3gena."),
                                  paste("Only two exogenous variables or the residuals of two endogenous variables can be correlated;",
                                        "not an exogenous with an endogenous variable.")), type = "warning", duration = 6)
        return()
      }
      new$paths <- paths
    }
    sem_commit(id, new)
  })
  # SEM: quitar lo seleccionado en el diagrama (tecla Supr): efectos,
  # covarianzas y correlaciones entre errores, por sus claves del dibujo.
  shiny::observeEvent(input$sem_delete, {
    e <- input$sem_delete
    id <- e$id; inst <- st$inst[[id]]
    keys <- as.character(unlist(e$keys))
    if (is.null(inst) || !length(keys)) return()
    opts <- inst$options; new <- opts
    roles <- sem_roles(opts)
    paths <- normalize_paths(opts$paths, roles)
    for (k in keys) {
      if (startsWith(k, "reg:")) {
        body <- sub("^reg:", "", k); to <- sub("^.*>", "", body); from <- strsplit(sub(">[^>]*$", "", body), " \u00d7 ", fixed = TRUE)[[1]]
        paths <- Filter(function(p) !(p$type == "reg" && setequal(p$from, from) && length(p$from) == length(from) && p$to == to), paths)
      } else if (startsWith(k, "cov:")) {
        pr <- strsplit(sub("^cov:", "", k), "|", fixed = TRUE)[[1]]
        if (length(pr) != 2) next
        if (all(pr %in% roles$exo)) {
          paths <- c(Filter(function(p) !(p$type != "reg" && setequal(c(p$from, p$to), pr)), paths),
                     list(list(from = pr[1], to = pr[2], type = "nocov", eq = "")))
        } else paths <- Filter(function(p) !(p$type == "cov" && setequal(c(p$from, p$to), pr)), paths)
      } else if (startsWith(k, "err:")) {
        pr <- strsplit(sub("^err:", "", k), "|", fixed = TRUE)[[1]]
        ec <- as.character(new$error_cors %||% character(0))
        new$error_cors <- setdiff(ec, c(paste(pr[1], pr[2], sep = " \u2013 "), paste(pr[2], pr[1], sep = " \u2013 ")))
      }
    }
    new$paths <- paths
    if (identical(new, opts)) return()
    sem_commit(id, new)
  })
  # Gráfico redimensionado arrastrando su esquina: nuevo ancho y alto (cm).
  shiny::observeEvent(input$plot_resize, {
    r <- input$plot_resize
    id <- r$id
    inst <- st$inst[[id]]
    if (is.null(inst)) return()
    a <- get_analysis(inst$analysis)
    if (!all(c("viz_width", "viz_height") %in% vapply(flatten_options(a$options), `[[`, "", "id"))) {
      # Gráficos de los análisis: el tamaño (pulgadas) se guarda en el análisis,
      # por número de gráfico y con su título.
      if (is.null(r$index)) return()
      inch <- function(px) round(as.numeric(px) / 96, 2)
      opts <- inst$options
      sz <- opts[[".plot_sizes"]] %||% list()
      sz[[as.character(r$index)]] <- list(w = inch(r$width), h = inch(r$height), title = as.character(r$title %||% ""))
      opts[[".plot_sizes"]] <- sz
      st$inst[[id]]$options <- opts
      request(id)
      return()
    }
    cm <- function(px, lo, hi) min(hi, max(lo, round(as.numeric(px) / 96 * 2.54 * 2) / 2))
    w <- cm(r$width, 5, 40); h <- cm(r$height, 4, 40)
    opts <- inst$options
    if (identical(opts$viz_width, w) && identical(opts$viz_height, h)) return()
    opts$viz_width <- w; opts$viz_height <- h
    st$inst[[id]]$options <- opts
    shiny::updateNumericInput(session, option_input_id(id, "viz_width"), value = w)
    shiny::updateNumericInput(session, option_input_id(id, "viz_height"), value = h)
    request(id)
  })
  shiny::observeEvent(input$view_switch, {
    v <- input$view_switch
    if (v %in% c("analyses", "visual")) {
      set_mode(if (v == "visual") "visual" else "analysis")
      shiny::updateTabsetPanel(session, "view", "analyses")
    } else shiny::updateTabsetPanel(session, "view", v)
  })

  shiny::observe({
    session$sendCustomMessage("comet-active", list(analysis = active$analysis, visual = active$visual))
  })

  # Un observador por opción del análisis activo de cada área. Se rehacen al
  # cambiar de análisis activo o de idioma, o la estructura de los datos.
  for (area in areas) local({
    ar <- area
    shiny::observeEvent(list(active[[ar]], meta_rev(), ui_lang()), ignoreNULL = FALSE, {
      for (o in st$observers[[ar]]) o$destroy()
      st$observers[[ar]] <- list()
      id <- active[[ar]]
      if (is.null(id) || is.null(st$inst[[id]])) return()
      a <- get_analysis(st$inst[[id]]$analysis)
      for (option in flatten_options(a$options)) local({
        opt <- option
        oid <- opt$id
        iid <- option_input_id(id, oid)
        st$observers[[ar]][[length(st$observers[[ar]]) + 1]] <- shiny::observeEvent(
          input[[iid]], ignoreInit = TRUE, ignoreNULL = FALSE, {
            if (is.null(st$inst[[id]])) return()
            value <- input[[iid]]
            if (opt$type == "variables") value <- as.character(value)[nzchar(as.character(value))]
            current <- st$inst[[id]]$options
            updated <- current
            updated[[oid]] <- value
            # Modelos mixtos: al elegir la VD, se propone su tipo.
            if (a$id == "mixed" && oid == "dv" && !identical(as.character(value), as.character(current$dv))) {
              type <- mixed_suggest_type(shiny::isolate(dataset()), as.character(value))
              if (!is.null(type) && !identical(type, updated$dv_type)) {
                updated$dv_type <- type
                session$sendInputMessage(option_input_id(id, "dv_type"), list(value = type))
              }
            }
            updated <- resolve_options(a, updated, shiny::isolate(dataset()))
            # Un número fuera de sus límites se corrige: la caja muestra el
            # valor que se usa, con un aviso (p. ej., 20 réplicas del AFEC → 100).
            if (opt$type == "number" && length(value) == 1 && !is.na(suppressWarnings(as.numeric(value))) &&
                !isTRUE(all.equal(as.numeric(value), as.numeric(updated[[oid]])))) {
              shiny::updateNumericInput(session, iid, value = updated[[oid]])
              lg <- ui_lang()
              lim <- if (is.finite(opt$min %||% -Inf) && is.finite(opt$max %||% Inf))
                sprintf(if (lg == "es") "entre %s y %s" else "between %s and %s", format(opt$min), format(opt$max))
              else if (is.finite(opt$min %||% -Inf)) sprintf(if (lg == "es") "como m\u00ednimo %s" else "at least %s", format(opt$min))
              else sprintf(if (lg == "es") "como m\u00e1ximo %s" else "at most %s", format(opt$max))
              shiny::showNotification(sprintf(if (lg == "es") "%s: el valor debe ser %s; se usa %s." else "%s: the value must be %s; %s is used.",
                                              localize(opt$label, lg), lim, format(updated[[oid]])),
                                      type = "warning", duration = 6)
            }
            if (!identical(updated, current)) {
              st$inst[[id]]$options <- updated
              # Opciones que se muestran u ocultan según lo elegido: se
              # aplica en el navegador, sin redibujar el panel.
              hid_old <- option_visibility(a, current)
              hid_new <- option_visibility(a, updated)
              if (!identical(hid_old, hid_new))
                session$sendCustomMessage("cm-visibility", list(id = id, hidden = as.list(hid_new)))
              # Números automáticos que dependen de lo elegido (p. ej., las réplicas).
              for (ao in Filter(function(x) x$type == "number" && is.function(x$auto), flatten_options(a$options))) {
                lang_now <- shiny::isolate(settings()$lang)
                old_t <- option_auto_text(ao, current, shiny::isolate(dataset()), lang_now)
                new_t <- option_auto_text(ao, updated, shiny::isolate(dataset()), lang_now)
                if (!identical(old_t, new_t))
                  session$sendCustomMessage("cm-placeholder", list(input = option_input_id(id, ao$id), text = new_t))
              }
              request(id, delay = opt$type == "variables")
              # Los selectores que dependen de esta opción se actualizan en su
              # sitio (sin redibujar el panel, que cerraría el desplegable).
              # SEM: un efecto añadido o quitado en la lista puede cambiar el papel de una variable.
              if (opt$type == "paths") {
                ro <- sem_roles(current); rn <- sem_roles(updated)
                if (!identical(ro, rn)) {
                  sem_role_notice(current, updated)
                  updated <- sem_keep_moved(current, updated)
                  st$inst[[id]]$options <- updated
                  session$sendCustomMessage("paths-update", list(
                    id = iid, roles = lapply(rn, I), multigroup = length(updated$group) > 0,
                    value = jsonlite::fromJSON(paths_json(updated[[oid]]), simplifyVector = FALSE)))
                }
              }
              dependents <- Filter(function(x) oid %in% x$of || (x$type == "mixed" && x$id == oid), flatten_options(a$options))
              for (dep in dependents) {
                if (dep$type == "paths") {
                  # Los papeles cambian los efectos posibles (y quitan los que ya no tienen sentido).
                  session$sendCustomMessage("paths-update", list(
                    id = option_input_id(id, dep$id), roles = lapply(sem_roles(updated), I), multigroup = length(updated$group) > 0,
                    value = jsonlite::fromJSON(paths_json(updated[[dep$id]]), simplifyVector = FALSE)))
                  next
                }
                if (dep$type == "eqs") {
                  session$sendCustomMessage("eqs-update", list(
                    id = option_input_id(id, dep$id), params = jsonlite::fromJSON(sem_params_json(updated, shiny::isolate(dataset())), simplifyVector = FALSE),
                    value = jsonlite::fromJSON(eqs_json(updated[[dep$id]]), simplifyVector = FALSE)))
                  next
                }
                if (dep$type == "mixed") {
                  session$sendCustomMessage("mixed-update", list(
                    id = option_input_id(id, dep$id), value = mixed_json(updated[[dep$id]]),
                    html = as.character(mixed_cards_ui(shiny::isolate(dataset()), updated, shiny::isolate(ui_lang())))))
                  next
                }
                if (dep$type == "subscales") {
                  session$sendCustomMessage("subscales-choices", list(
                    id = option_input_id(id, dep$id), choices = as.list(subscale_choices(dep, updated))))
                  next
                }
                ch <- if (dep$type == "pick") dep$choices(updated) else {
                  of <- updated[[dep$of]]
                  ds <- shiny::isolate(dataset())
                  if (length(of) == 1 && of %in% names(ds$vars)) variable_levels(ds, of) else character(0)
                }
                sel <- updated[[dep$id]]
                ch <- c(intersect(sel, ch), setdiff(ch, sel))
                shiny::updateSelectizeInput(session, option_input_id(id, dep$id), choices = ch, selected = sel)
              }
            }
          }
        )
      })
    })
  })

  # Buscador: se envía el índice al navegador al empezar y al cambiar de idioma.
  shiny::observe({
    lang <- ui_lang()
    for (ar in areas) {
      session$sendCustomMessage("search-index", list(
        area = ar, items = search_index(lang, ar),
        texts = list(empty = tr("toolbar.search_empty", lang), soon = tr("menu.soon", lang))
      ))
    }
  })

  # Los informes APA llevan los números ya formateados: al cambiar el idioma o
  # los decimales, se recalcula todo.
  shiny::observeEvent(rerun_key(), ignoreInit = TRUE, rerun_all())
  shiny::observeEvent(settings()$auto_update, ignoreInit = TRUE, {
    if (auto_update()) for (id in names(st$inst)) if (isTRUE(st$stale[[id]])) compute(id)
  })
  shiny::observeEvent(ui_lang(), ignoreInit = TRUE, push_grid())
  # Ajustes recordados entre sesiones (en el navegador). Solo se guardan
  # después de haber leído los anteriores, para no sobrescribirlos.
  restored <- FALSE
  shiny::observeEvent(input$stored_settings, once = TRUE, ignoreNULL = FALSE, {
    restored <<- TRUE
    saved <- clean_settings(input$stored_settings)
    if (length(saved)) settings(utils::modifyList(shiny::isolate(settings()), saved))
    redraw_settings()
  })
  shiny::observeEvent(settings(), {
    if (restored) session$sendCustomMessage("store-settings", stored_settings(settings()))
    s <- settings()
    session$sendCustomMessage("cm-fonts", list(ui = s$ui_font %||% "plex", res = clean_plot_style(s$plot_style)$font,
                                               theme = s$ui_theme %||% "light"))
  })

  # Manual (R/manual.R): ventana con el índice y el capítulo elegido ----------------------
  manual_at <- shiny::reactiveVal(NULL)
  manual_anchor <- NULL
  shiny::observeEvent(input$open_manual, {
    a <- input$open_manual$analysis
    ch <- if (is.character(a) && nzchar(a)) manual_chapter_of(a, shiny::isolate(ui_lang())) else NULL
    manual_anchor <<- if (is.null(ch)) NULL else a
    if (is.null(ch)) ch <- shiny::isolate(manual_at()) %||% manual_index(shiny::isolate(ui_lang()))[[1]]$id
    manual_at(ch)
    session$sendCustomMessage("cm-manual-show", list())
  })
  output$manual_head <- shiny::renderUI(manual_head_ui(L))
  shiny::observeEvent(input$manual_chapter, {
    ch <- input$manual_chapter$id
    if (is.character(ch) && ch %in% vapply(manual_index(shiny::isolate(ui_lang())), `[[`, "", "id")) manual_at(ch)
  })
  output$manual_nav <- shiny::renderUI(manual_nav_ui(manual_at(), ui_lang()))
  output$manual_page <- shiny::renderUI({
    ch <- manual_at()
    if (is.null(ch)) return(NULL)
    anchor <- manual_anchor
    manual_anchor <<- NULL
    session$onFlushed(function() session$sendCustomMessage("cm-manual-top", list(anchor = anchor)), once = TRUE)
    htmltools::tags$article(class = "cm-man", htmltools::HTML(manual_chapter_html(ch, ui_lang())))
  })
  for (o in c("manual_head", "manual_nav", "manual_page")) shiny::outputOptions(output, o, suspendWhenHidden = FALSE)

  # Asistentes «¿Qué análisis hago?» y «¿Qué gráfico uso?» (R/assistant.R) -------------
  asst <- shiny::reactiveValues(area = "analysis", nonce = 0)
  show_assistant <- function(area) {
    asst$area <- area
    ds <- shiny::isolate(dataset())
    goals <- assistant_goals(area)
    lang <- settings()$lang
    vars <- if (is.null(ds)) character(0) else names(ds$vars)
    labels <- if (is.null(ds)) character(0) else vapply(vars, function(v) {
      lab <- ds$vars[[v]]$label; if (!is.null(lab) && nzchar(lab)) paste0(v, " \u2014 ", lab) else v }, "")
    shiny::showModal(shiny::modalDialog(
      title = htmltools::tagList(cm_icon("signpost"), " ",
                                 L(if (area == "visual") "assistant.title" else "assistant.analysis_title")),
      size = "xl", easyClose = TRUE,
      if (is.null(ds)) htmltools::tags$p(L("assistant.no_data")) else htmltools::tags$div(
        class = "cm-asst",
        htmltools::tags$div(
          class = "cm-asst-left",
          htmltools::tags$p(class = "cm-muted", L(if (area == "visual") "assistant.visual_intro" else "assistant.analysis_intro")),
          htmltools::tags$h6(class = "cm-asst-step", "1. ", L("assistant.step_goal")),
          shiny::radioButtons("assistant_goal", NULL, choiceNames = unname(lapply(goals, localize, lang = lang)),
                              choiceValues = names(goals), selected = character(0)),
          htmltools::tags$h6(class = "cm-asst-step", "2. ", L("assistant.step_vars")),
          shiny::selectizeInput("assistant_vars", NULL, choices = stats::setNames(vars, labels), multiple = TRUE,
                                options = list(placeholder = L("assistant.vars_placeholder"), plugins = list("remove_button"),
                                               hideSelected = FALSE)),
          shiny::uiOutput("assistant_roles_ui")),
        htmltools::tags$div(class = "cm-asst-right", shiny::uiOutput("assistant_cards"))),
      footer = shiny::modalButton(L("common.close"))
    ))
  }
  asst_roles <- shiny::reactive({
    ds <- dataset(); shiny::req(ds)
    area <- asst$area; goal <- input$assistant_goal
    vars <- as.character(input$assistant_vars)
    measures <- vapply(names(ds$vars), function(v) ds$vars[[v]]$measure %||% "continuous", "")
    r <- assistant_default_roles(area, goal, vars, measures)
    for (role in assistant_roles(area, goal)) {
      v <- input[[paste0("assistant_role_", role)]]
      if (role == "repeated") { if (!is.null(v)) r$repeated <- isTRUE(v); next }
      if (!is.null(v)) r[[role]] <- intersect(as.character(v), vars)
    }
    r
  })
  output$assistant_roles_ui <- shiny::renderUI({
    goal <- input$assistant_goal; area <- asst$area
    vars <- as.character(input$assistant_vars)
    if (is.null(goal) || !length(vars)) return(NULL)
    ds <- shiny::isolate(dataset()); lang <- ui_lang()
    measures <- vapply(names(ds$vars), function(v) ds$vars[[v]]$measure %||% "continuous", "")
    def <- assistant_default_roles(area, goal, vars, measures)
    roles <- setdiff(assistant_roles(area, goal), "vars")
    if (!length(roles)) return(NULL)
    single <- c("group", "group2", "outcome1", "cat")
    htmltools::tagList(
      htmltools::tags$h6(class = "cm-asst-step", "3. ", L("assistant.step_roles")),
      lapply(roles, function(role) {
        id <- paste0("assistant_role_", role); lab <- localize(assistant_role_label(role), lang)
        if (role == "repeated") return(shiny::checkboxInput(id, lab, isTRUE(def$repeated)))
        if (role %in% single) return(shiny::selectInput(id, lab, choices = c(stats::setNames("", L("assistant.none")), vars),
                                                        selected = if (length(def[[role]])) def[[role]][1] else "", selectize = FALSE))
        shiny::selectizeInput(id, lab, choices = vars, selected = def[[role]], multiple = TRUE,
                              options = list(plugins = list("remove_button"), hideSelected = FALSE))
      }))
  })
  asst_candidates <- shiny::reactive({
    ds <- dataset(); shiny::req(ds)
    area <- asst$area; goal <- input$assistant_goal
    vars <- as.character(input$assistant_vars)
    if (is.null(goal)) {
      # Sin objetivo: los compatibles de todos los objetivos, con los papeles propuestos.
      measures <- vapply(names(ds$vars), function(v) ds$vars[[v]]$measure %||% "continuous", "")
      # Escalas y acuerdo solo si se eligen expresamente: cualquier conjunto de variables pasaría por ítems o jueces.
      goals <- setdiff(names(assistant_goals(area)), c("scale", "agreement"))
      cands <- unlist(lapply(goals, function(g)
        Filter(function(x) isTRUE(x$ok), assistant_candidates(area, ds, g, assistant_default_roles(area, g, vars, measures)))),
        recursive = FALSE)
      cands[!duplicated(vapply(cands, `[[`, "", "id"))]
    } else assistant_candidates(area, ds, goal, asst_roles())
  })
  output$assistant_cards <- shiny::renderUI({
    lang <- ui_lang()
    vars <- as.character(input$assistant_vars)
    if (!length(vars)) return(htmltools::tags$div(class = "cm-asst-empty", htmltools::tags$i(class = "bi bi-hand-index"),
                                                  htmltools::tags$p(L("assistant.choose_vars"))))
    cands <- asst_candidates()
    if (!length(cands)) return(htmltools::tags$p(class = "cm-muted", L("assistant.nothing")))
    htmltools::tagList(
      if (is.null(input$assistant_goal)) htmltools::tags$p(class = "cm-muted cm-small", L("assistant.choose_goal_hint")),
      htmltools::tags$div(class = "cm-asst-cards", lapply(cands, function(cnd) {
        a <- get_analysis(cnd$id)
        htmltools::tags$div(
          class = paste("cm-asst-card", if (!isTRUE(cnd$ok)) "is-unfit"),
          htmltools::tags$div(class = "cm-asst-card-head",
            cm_icon(menu_icon(a$menu)),
            htmltools::tags$strong(localize(a$title, lang)),
            htmltools::tags$small(class = "cm-muted", tr(paste0("menu.", a$menu), lang))),
          htmltools::tags$p(class = "cm-asst-desc", localize(cnd$desc, lang)),
          htmltools::tags$p(class = paste("cm-asst-why", if (!isTRUE(cnd$ok)) "is-reason"),
                            htmltools::tags$i(class = paste0("bi bi-", if (isTRUE(cnd$ok)) "check-circle" else "x-circle")), " ",
                            localize(if (isTRUE(cnd$ok)) cnd$why else cnd$reason, lang)),
          if (isTRUE(cnd$ok)) htmltools::tags$button(
            type = "button", class = "btn btn-sm btn-primary cm-asst-open",
            onclick = sprintf("Shiny.setInputValue('assistant_open', {id: '%s', nonce: Date.now()}, {priority: 'event'})", cnd$id),
            htmltools::tags$i(class = "bi bi-box-arrow-in-right"), " ", L("assistant.open_with")))
      })))
  })
  shiny::observeEvent(input$assistant_open, {
    id <- input$assistant_open$id
    cnd <- Filter(function(x) identical(x$id, id) && isTRUE(x$ok), asst_candidates())
    if (!length(cnd)) return()
    area <- asst$area
    shiny::removeModal()
    add_analysis(id, options = assistant_options(id, cnd[[1]]$options, shiny::isolate(dataset())))
    set_mode(if (area == "visual") "visual" else "analysis")
  })

  # Preferencias (R/app_settings.R): el mismo panel que en la ventana de QUALIA. ---------
  redraw_settings <- settings_server(input, output, session, settings, set = function(new) settings(new), L = L, ui_lang = ui_lang)
  shiny::observeEvent(hub$settings_in(), settings(hub$settings_in()$settings))

  # Salidas: cabecera y cintas -----------------------------------------------------------
  output$header_tabs <- shiny::renderUI({
    view <- if (is.null(input$view)) "data" else input$view
    if (view == "analyses" && ribbon_mode() == "visual") view <- "visual"
    tabs <- c(data = "database", analyses = "sigma", visual = "presentation-chart")
    lapply(names(tabs), function(v) {
      htmltools::tags$button(
        type = "button", class = paste("cm-tab", if (view == v) "is-active"), `data-view` = v,
        cm_icon(tabs[[v]]), htmltools::tags$span(L(paste0("tabs.", v)))
      )
    })
  })

  output$header_actions <- shiny::renderUI(header_actions_ui(ui_lang()))

  # Menú Archivo: proyectos (.comet), importar datos y exportar resultados.
  output$header_file <- shiny::renderUI({
    item <- function(icon, label, action) htmltools::tags$li(htmltools::tags$button(
      type = "button", class = "dropdown-item cm-ribbon-action", `data-action` = action,
      cm_icon(icon), " ", label))
    dl <- function(id, icon, label) htmltools::tags$li(htmltools::tags$a(
      id = id, class = "dropdown-item shiny-download-link", href = "", target = "_blank", download = NA,
      cm_icon(icon), " ", label))
    htmltools::tags$div(
      class = "dropdown",
      htmltools::tags$button(type = "button", class = "cm-filebtn", `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
                             cm_icon("list"), htmltools::tags$span(L("toolbar.file"))),
      htmltools::tags$ul(class = "dropdown-menu",
        item("file", L("toolbar.new_project"), "new_project"),
        item("folder-open", L("toolbar.open_project"), "open_project"),
        item("floppy-disk", L("toolbar.save_project"), "save"),
        item("floppy-disk", L("toolbar.save_project_as"), "save_as"),
        # Enlace de descarga del proyecto: lo usan «Guardar» y «Guardar como»
        # (comet.js) o, sin acceso a archivos en el navegador, se descarga.
        htmltools::tags$li(class = "d-none", htmltools::tags$a(id = "save_project", class = "shiny-download-link", href = "",
                                                               target = "_blank", download = NA)),
        htmltools::tags$li(htmltools::tags$hr(class = "dropdown-divider")),
        item("tray-arrow-down", L("toolbar.import_data"), "open"),
        item("export", L("toolbar.export_results"), "export"),
        htmltools::tags$li(htmltools::tags$hr(class = "dropdown-divider")),
        item("info", L("about.title"), "about")),
      htmltools::tags$input(id = "project_file", type = "file", class = "cm-file-input", accept = ".comet")
    )
  })

  # Proyectos ---------------------------------------------------------------------------
  # Proyecto en uso: su nombre (el del archivo, si se ha abierto o guardado) y,
  # en el programa de escritorio, su archivo si R lo conoce (abierto con doble
  # clic o guardado ahí): «Guardar» escribe en él.
  proj <- shiny::reactiveValues(name = NULL, path = NULL)
  project_name <- function() {
    nm <- shiny::isolate(proj$name)
    if (is.null(nm)) {
      ds <- shiny::isolate(dataset())
      nm <- if (!is.null(ds) && nzchar(ds$name %||% "")) ds$name else L("project.untitled")
    }
    gsub("[^[:alnum:]_ .-]+", "_", nm)
  }
  set_project <- function(name = NULL, path = NULL, reset = FALSE, from_upload = FALSE) {
    proj$name <- if (!is.null(name)) sub("\\.comet$", "", name, ignore.case = TRUE)
    proj$path <- path
    if (reset) saved$rebase <- TRUE
    session$sendCustomMessage("cm-project", list(name = proj$name, hasPath = !is.null(path), reset = reset,
                                                 fromUpload = from_upload, suggested = project_name()))
  }
  shiny::observeEvent(dataset(), ignoreNULL = FALSE, {
    session$sendCustomMessage("cm-project", list(name = shiny::isolate(proj$name), hasPath = !is.null(shiny::isolate(proj$path)),
                                                 reset = FALSE, suggested = project_name()))
  })
  # Cambios sin guardar: huella del proyecto (datos y análisis con sus opciones,
  # sin resultados ni plegado) frente a la del último guardado o apertura. Si
  # difieren, al cerrar la ventana el navegador pregunta antes de salir.
  saved <- new.env(parent = emptyenv())
  saved$key <- NULL; saved$rebase <- TRUE; saved$dirty <- FALSE
  ds_key <- shiny::reactive({
    meta_rev()
    ds <- dataset()
    if (is.null(ds)) NULL else rlang::hash(ds)
  })
  project_key <- function() rlang::hash(list(
    shiny::isolate(ds_key()),
    lapply(ordered_instances(), function(inst) inst[c("analysis", "options", "title")]),
    # Al abrirse, QUALIA completa sus opciones con las de por defecto: no es un cambio.
    shiny::isolate(hub$rev()), quali_analysis_options(shiny::isolate(hub$q())$analysis)))
  mark_saved <- function() {
    saved$key <- project_key()
    quali_saved_rev(shiny::isolate(hub$rev()))
    quali_recovery_clear(hub$token)
  }
  shiny::observe({
    shiny::invalidateLater(1500)
    k <- project_key()
    # Tras abrir un proyecto o empezar uno nuevo, la referencia se toma cuando
    # los análisis ya se han colocado.
    if (isTRUE(saved$rebase) || is.null(saved$key)) { saved$key <- k; saved$rebase <- FALSE }
    d <- !identical(k, saved$key)
    if (!identical(d, saved$dirty)) {
      saved$dirty <- d
      session$sendCustomMessage("cm-dirty", list(dirty = d))
    }
  })
  project_list <- function() lapply(ordered_instances(), function(inst) {
    list(analysis = inst$analysis, options = inst$options, title = inst$title, collapsed = inst$collapsed,
         result = shiny::isolate(st$res[[inst$id]]()))
  })
  shiny::observeEvent(input$project_saved, {
    mark_saved()
    set_project(input$project_saved$name)
    shiny::showNotification(L("project.saved", name = input$project_saved$name), type = "message", duration = 3)
    hub$saved(list(name = input$project_saved$name, nonce = stats::runif(1)))
  })
  shiny::observeEvent(input$project_save_failed, {
    shiny::showNotification(paste(L("project.save_failed"), input$project_save_failed$message), type = "error", duration = 8)
  })
  shiny::observeEvent(input$save_in_place, {
    path <- proj$path
    if (is.null(path)) return()
    ok <- tryCatch({ save_project(path, shiny::isolate(dataset()), project_list(), shiny::isolate(hub$q())); TRUE },
                   error = function(e) { shiny::showNotification(paste(L("project.save_failed"), conditionMessage(e)), type = "error"); FALSE })
    if (ok) {
      mark_saved()
      shiny::showNotification(L("project.saved", name = basename(path)), type = "message", duration = 3)
      hub$saved(list(name = basename(path), nonce = stats::runif(1)))
    }
  })
  ordered_instances <- function() {
    all_ids <- c(shiny::isolate(ids$analysis), shiny::isolate(ids$visual))
    Filter(Negate(is.null), lapply(all_ids, function(id) st$inst[[id]]))
  }
  # Deshacer y Rehacer ------------------------------------------------------------------
  # Un solo historial para todo lo que se hace en esta ventana: los datos, sus
  # variables y los análisis con sus opciones (también el diagrama de SEM). Es
  # de la sesión y empieza de nuevo con otros datos u otro proyecto. QUALIA
  # tiene el suyo. Cada paso guarda el estado entero (R no copia lo que no
  # cambia). hist_note() anota el estado si ha cambiado: se llama cada medio
  # segundo y antes de cada acción, para que no se junten dos en un paso.
  hist <- new.env(parent = emptyenv())
  hist$undo <- list(); hist$redo <- list(); hist$now <- NULL
  hist_snap <- function() list(
    ds = shiny::isolate(dataset()),
    inst = lapply(ordered_instances(), function(i) list(id = i$id, analysis = i$analysis, options = i$options, title = i$title)))
  # Al dibujar el panel, los controles envían los mismos valores, pero a veces
  # con otro tipo (NA o NA_real_, 5L o 5): no es un cambio.
  hist_norm <- function(o) lapply(o, function(v) if (length(v) == 1 && is.atomic(v) && is.na(v)) NA else if (is.integer(v)) as.numeric(v) else v)
  # «Estimar» (SEM) no es un paso: no cambia lo especificado.
  hist_key <- function(s) list(s$ds, lapply(s$inst, function(i) { i$options$estimate <- NULL; i$options <- hist_norm(i$options); i }))
  hist_send <- function() session$sendCustomMessage("cm-history", list(undo = length(hist$undo) > 0, redo = length(hist$redo) > 0))
  hist_absorb <- function() hist$now <- hist_snap()
  hist_reset <- function() { hist$undo <- list(); hist$redo <- list(); st$gone <- list(); hist_absorb(); hist_send() }
  hist_note <- function() {
    now <- hist_snap()
    if (!is.null(hist$now) && !identical(hist_key(now), hist_key(hist$now))) {
      hist$undo <- utils::tail(c(hist$undo, list(hist$now)), 100)
      hist$redo <- list()
      hist$now <- now
      hist_send()
    } else hist$now <- now
    invisible()
  }
  shiny::observe({ shiny::invalidateLater(500); hist_note() })
  hist_restore_data <- function(ds) {
    old <- shiny::isolate(dataset())
    dataset(ds)
    v <- shiny::isolate(selected_var())
    if (!is.null(v) && !v %in% names(ds$vars)) selected_var(NULL)
    # Solo han cambiado celdas: se corrigen en la hoja sin volver a enviarla.
    cells <- if (!is.null(ds) && !is.null(old) && identical(shiny::isolate(input$view) %||% "data", "data") &&
                 identical(ds$vars, old$vars) && nrow(ds$data) == nrow(old$data))
      unlist(lapply(seq_along(ds$vars), function(k) {
        a <- ds$data[[k]]; b <- old$data[[k]]
        lapply(which(is.na(a) != is.na(b) | (!is.na(a) & !is.na(b) & a != b)), function(row)
          list(row = row, field = paste0("f", k), value = if (is.na(a[row])) NULL else a[row]))
      }), recursive = FALSE)
    if (length(cells) && length(cells) <= 500)
      return(session$sendCustomMessage("grid-update", list(cells = cells, n = nrow(ds$data), excluded = I(excluded_rows(ds)))))
    meta_rev(shiny::isolate(meta_rev()) + 1)
    push_grid(ds)
  }
  hist_restore <- function(to) {
    new_data <- !identical(to$ds, shiny::isolate(dataset()))
    if (new_data) hist_restore_data(to$ds)
    want <- vapply(to$inst, `[[`, "", "id")
    for (id in setdiff(names(st$inst), want)) remove_analysis(id)
    for (x in to$inst) {
      id <- x$id; inst <- st$inst[[id]]
      if (is.null(inst)) {
        g <- st$gone[[id]]
        same <- !is.null(g) && identical(g$ds, to$ds) && identical(g$options, x$options)
        add_analysis(x$analysis, options = x$options, title = x$title, result = if (same) g$result, collapsed = g$collapsed, id = id)
        next
      }
      if (!identical(inst$title, x$title)) { st$inst[[id]]$title <- x$title; titles_rev(shiny::isolate(titles_rev()) + 1) }
      if (identical(hist_norm(inst$options), hist_norm(x$options))) next
      keys <- union(names(inst$options), names(x$options))
      changed <- keys[!vapply(keys, function(k) identical(inst$options[[k]], x$options[[k]]), TRUE)]
      if (!length(setdiff(changed, c(sem_hist_ids, "estimate")))) {
        st$inst[[id]]$options$estimate <- x$options$estimate
        sem_apply(id, x$options)
        next
      }
      st$inst[[id]]$options <- x$options
      active[[inst$area]] <- id
      panel_rev[[inst$area]] <- shiny::isolate(panel_rev[[inst$area]]) + 1
      # Con otros datos se recalculan todos (data_changed()).
      if (!new_data) request(id)
    }
    if (!identical(shiny::isolate(ids$analysis), want)) ids$analysis <- want
  }
  shiny::observeEvent(input$cm_history, {
    hist_note()
    from <- if (identical(input$cm_history$dir, "redo")) "redo" else "undo"
    to <- if (from == "undo") "redo" else "undo"
    n <- length(hist[[from]])
    if (!n) return()
    x <- hist[[from]][[n]]
    hist[[from]] <- hist[[from]][-n]
    hist[[to]] <- c(hist[[to]], list(hist$now))
    hist_restore(x)
    hist_absorb()
    hist_send()
  })
  output$save_project <- shiny::downloadHandler(
    filename = function() paste0(project_name(), ".comet"),
    content = function(file) {
      save_project(file, shiny::isolate(dataset()), project_list(), shiny::isolate(hub$q()))
      # Sin la ventana de guardar del navegador, el proyecto se descarga: se da por guardado.
      mark_saved()
    }
  )
  shiny::outputOptions(output, "save_project", suspendWhenHidden = FALSE)
  # Exportar resultados: ventana para elegir el formato (Word, PDF o página
  # web) y los análisis (todos, por defecto). R/export.R.
  exportable <- function() {
    s <- results_settings(shiny::isolate(settings()))
    Filter(function(x) !is.null(x$result) && !isTRUE(x$result$cancelled), lapply(ordered_instances(), function(inst) {
      list(id = inst$id, title = instance_title(inst, get_analysis(inst$analysis), s$lang),
           result = shiny::isolate(st$res[[inst$id]]()))
    }))
  }
  show_export <- function() {
    ex <- exportable()
    if (!length(ex)) { shiny::showNotification(L("export.nothing"), type = "warning", duration = 5); return() }
    has_pdf <- !is.null(pdf_browser())
    fmt <- c("docx", "pdf", "html")
    names(fmt) <- c(L("export.docx"), L("export.pdf"), L("export.html"))
    shiny::showModal(shiny::modalDialog(
      title = htmltools::tagList(cm_icon("export"), " ", L("export.title")),
      size = "m", easyClose = TRUE,
      htmltools::tags$div(class = "cm-export-dialog",
        shiny::radioButtons("export_format", L("export.format"), choices = if (has_pdf) fmt else fmt[-2], selected = "docx"),
        if (!has_pdf) htmltools::tags$p(class = "cm-muted cm-small", L("export.no_pdf")),
        htmltools::tags$div(class = "cm-export-which",
          htmltools::tags$label(class = "control-label", L("export.which")),
          htmltools::tags$span(class = "cm-export-all",
            htmltools::tags$button(type = "button", class = "btn btn-link btn-sm", `data-export-all` = "1", L("export.all")),
            htmltools::tags$button(type = "button", class = "btn btn-link btn-sm", `data-export-all` = "0", L("export.none")))),
        shiny::checkboxGroupInput("export_ids", NULL, choiceNames = vapply(ex, `[[`, "", "title"),
                                  choiceValues = vapply(ex, `[[`, "", "id"), selected = vapply(ex, `[[`, "", "id")),
        htmltools::tags$p(class = "cm-muted cm-small", L("export.help"))),
      footer = htmltools::tagList(shiny::modalButton(L("common.cancel")),
                                  shiny::downloadButton("export_file", L("export.button"), class = "btn-primary", icon = NULL))
    ))
  }
  output$export_file <- shiny::downloadHandler(
    filename = function() {
      fmt <- input$export_format %||% "docx"
      paste0(project_name(), ".", if (fmt %in% c("docx", "pdf", "html")) fmt else "docx")
    },
    content = function(file) {
      s <- results_settings(shiny::isolate(settings()))
      ids <- as.character(input$export_ids)
      items <- Filter(function(x) x$id %in% ids, exportable())
      if (!length(items)) items <- exportable()
      fmt <- input$export_format %||% "docx"
      title <- project_name()
      res <- tryCatch({
        switch(fmt,
          pdf = export_results_pdf(items, file, s, title),
          html = writeLines(enc2utf8(export_results_html(items, s, title)), file, useBytes = TRUE),
          export_results_docx(items, file, s, title))
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste(L("export.failed"), conditionMessage(e)), type = "error", duration = 10)
        FALSE
      })
      if (isTRUE(res)) shiny::removeModal()
    }
  )
  load_project_file <- function(path, name = basename(path), from_upload = FALSE) {
    p <- tryCatch(read_project(path), error = function(e) NULL)
    if (is.null(p)) { shiny::showNotification(L("project.bad"), type = "error"); return(invisible(FALSE)) }
    for (id in names(st$inst)) remove_analysis(id)
    selected_var(NULL)
    st$skip_rerun <- length(p$analyses) > 0 && all(vapply(p$analyses, function(a) !is.null(a$result), TRUE))
    dataset(p$dataset)
    quali_hub_set(hub, p$quali)
    quali_saved_rev(shiny::isolate(hub$rev()))
    quali_recovery_clear(hub$token)
    meta_rev(shiny::isolate(meta_rev()) + 1)
    push_grid(p$dataset)
    for (a in p$analyses) {
      an <- get_analysis(a$analysis)
      add_analysis(a$analysis, options = resolve_options(an, a$options, p$dataset), title = a$title,
                   result = a$result, collapsed = a$collapsed)
    }
    # R conoce el archivo solo si se abrió desde el disco (doble clic); los
    # subidos con «Abrir proyecto» son una copia temporal.
    set_project(name, path = if (!from_upload && isTRUE(getOption("comet.desktop"))) normalizePath(path) else NULL,
                reset = TRUE, from_upload = from_upload)
    hist_reset()
    shiny::showNotification(L("project.loaded", name = name), type = "message", duration = 4)
    if (!p$same_version && length(p$analyses)) shiny::showNotification(L("project.recomputed"), type = "message", duration = 6)
    # Un proyecto con análisis cualitativo abre también QUALIA, si el navegador deja.
    if (!quali_is_empty(p$quali)) session$onFlushed(function() session$sendCustomMessage("cq-open", list()), once = TRUE)
    if (length(p$unknown)) shiny::showNotification(L("project.unknown", ids = paste(p$unknown, collapse = ", ")), type = "warning", duration = 8)
    invisible(TRUE)
  }
  shiny::observeEvent(input$project_file, {
    f <- input$project_file
    load_project_file(f$datapath, f$name, from_upload = TRUE)
  })
  # Programa de escritorio: proyectos .comet abiertos con doble clic. El
  # primero llega al arrancar; los siguientes, con COMET ya abierto, por el
  # archivo de avisos (R/desktop.R). Si hay trabajo abierto, se pregunta antes.
  pending_project <- shiny::reactiveVal(NULL)
  ask_open_project <- function(path) {
    if (!file.exists(path)) { shiny::showNotification(L("project.bad"), type = "error"); return() }
    busy <- !is.null(shiny::isolate(dataset())) || length(st$inst) > 0 || !quali_is_empty(shiny::isolate(hub$q()))
    if (!busy) return(load_project_file(path))
    pending_project(path)
    shiny::showModal(shiny::modalDialog(
      title = L("project.open_title"), easyClose = TRUE,
      htmltools::tags$p(L("project.open_confirm", name = basename(path))),
      footer = htmltools::tagList(shiny::modalButton(L("common.cancel")),
                                  shiny::actionButton("confirm_open_project", L("project.open_button"), class = "btn-primary"))))
  }
  shiny::observeEvent(input$confirm_open_project, {
    shiny::removeModal()
    path <- pending_project(); pending_project(NULL)
    if (!is.null(path)) load_project_file(path)
  })
  if (isTRUE(getOption("comet.desktop"))) {
    first <- desktop_take_project()
    if (!is.null(first)) session$onFlushed(function() shiny::isolate(ask_open_project(first)), once = TRUE)
    shiny::observe({
      shiny::invalidateLater(1000)
      path <- desktop_inbox_read()
      if (!is.null(path)) shiny::isolate(ask_open_project(path))
    })
  }
  new_project <- function() {
    set_project(reset = TRUE)
    for (id in names(st$inst)) remove_analysis(id)
    selected_var(NULL)
    dataset(NULL)
    quali_hub_set(hub, NULL)
    quali_recovery_clear(hub$token)
    meta_rev(shiny::isolate(meta_rev()) + 1)
    push_grid(NULL)
    hist_reset()
    shiny::updateTabsetPanel(session, "view", "data")
  }
  shiny::observeEvent(input$confirm_new_project, { shiny::removeModal(); new_project() })

  rbtn <- function(icon, label, action = NULL, class = "", disabled = FALSE, title = NULL, ...) {
    htmltools::tags$button(
      type = "button", class = paste("cm-rbtn", if (!is.null(action)) "cm-ribbon-action", class),
      `data-action` = action, disabled = if (disabled) NA else NULL, title = title, ...,
      cm_icon(icon), htmltools::tags$span(label)
    )
  }
  rgroup <- function(...) htmltools::tags$div(class = "cm-rgroup", ...)

  output$ribbon_data <- shiny::renderUI({
    has_data <- !is.null(dataset())
    soon <- L("toolbar.soon")
    htmltools::tagList(
      rgroup(
        htmltools::tags$label(
          class = "cm-rbtn", title = L("toolbar.open"),
          cm_icon("folder-open"), htmltools::tags$span(L("toolbar.open")),
          htmltools::tags$input(id = "file", type = "file", class = "cm-file-input",
                                accept = paste0(".", supported_extensions(), collapse = ","))
        ),
        rbtn("book-open-text", L("toolbar.example"), "example"),
        rbtn("file-plus", L("app.new_sheet"), "blank")
      ),
      rgroup(
        rbtn("columns-plus-right", L("toolbar.new_variable"), "new_variable", disabled = !has_data),
        rbtn("rows-plus-bottom", L("toolbar.new_case"), "new_case", disabled = !has_data)
      ),
      rgroup(
        htmltools::tags$button(type = "button", class = "cm-rbtn cm-toggle-labels", `aria-pressed` = "false",
                               cm_icon("tag"), htmltools::tags$span(L("toolbar.value_labels")))
      ),
      rgroup(
        rbtn("function", L("toolbar.compute"), "compute", disabled = !has_data),
        rbtn("swap", L("toolbar.recode"), "recode", disabled = !has_data),
        rbtn("funnel", L("toolbar.filter"), "filter", disabled = !has_data,
             class = if (has_data && filter_active(dataset())) "is-on"),
        rbtn("square-split-vertical", L("toolbar.split"), "split", disabled = !has_data,
             class = if (has_data && split_active(dataset())) "is-on"),
        rbtn("barbell", L("toolbar.weight"), "weight", disabled = !has_data,
             class = if (has_data && weight_active(dataset())) "is-on")
      ),
      rgroup(
        rbtn("arrows-out-line-horizontal", L("toolbar.restructure"), "restructure", disabled = !has_data),
        rbtn("unite-square", L("toolbar.merge"), "merge", disabled = !has_data)
      )
    )
  })

  ribbon_for <- function(area) {
    lang <- ui_lang()
    all <- list_analyses(area)
    groups <- unique(c(names(menu_groups())[menu_groups() == area], vapply(all, `[[`, "", "menu")))
    groups <- groups[groups %in% vapply(all, `[[`, "", "menu")]
    # Análisis previstos (familias enteras): juntos en «Próximamente», en gris.
    soon <- groups[vapply(groups, function(g) all(vapply(Filter(function(a) a$menu == g, all), function(a) a$status == "planned", TRUE)), TRUE)]
    menus <- lapply(setdiff(groups, soon), function(g) {
      members <- Filter(function(a) a$menu == g, all)
      title <- if (g %in% names(menu_groups())) tr(paste0("menu.", g), lang)
        else localize(members[[1]]$menu_title %||% g, lang)
      icon <- cm_icon(menu_icon(g))
      if (length(members) == 1) {
        a <- members[[1]]
        return(htmltools::tags$button(
          type = "button", class = paste("cm-rbtn", if (a$status != "planned") "cm-new-analysis" else "is-planned"),
          `data-analysis` = a$id, title = if (a$status != "planned") localize(a$title, lang)
                                          else paste0(localize(a$title, lang), " (", tr("menu.soon", lang), ")"),
          icon, htmltools::tags$span(title)
        ))
      }
      htmltools::tags$div(
        class = "dropdown",
        htmltools::tags$button(type = "button", class = "cm-rbtn", `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
                               icon, htmltools::tags$span(title, htmltools::tags$i(class = "bi bi-chevron-down cm-caret"))),
        htmltools::tags$ul(class = "dropdown-menu", lapply(members, function(a) {
          ok <- a$status == "available"
          htmltools::tags$li(htmltools::tags$button(
            type = "button", class = paste("dropdown-item", if (ok) "cm-new-analysis" else "is-planned"),
            `data-analysis` = a$id, disabled = if (ok) NULL else NA,
            localize(a$title, lang),
            if (!ok) htmltools::tags$span(class = "cm-badge", tr("menu.soon", lang))
          ))
        }))
      )
    })
    soon_menu <- if (length(soon)) htmltools::tags$div(
      class = "dropdown",
      htmltools::tags$button(type = "button", class = "cm-rbtn is-planned cm-soon", `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
                             cm_icon("clock"), htmltools::tags$span(tr("menu.soon", lang), htmltools::tags$i(class = "bi bi-chevron-down cm-caret"))),
      htmltools::tags$ul(class = "dropdown-menu", lapply(soon, function(g) {
        m <- Filter(function(a) a$menu == g, all)
        htmltools::tags$li(htmltools::tags$button(type = "button", class = "dropdown-item is-planned", disabled = NA, `data-soon` = g,
          if (g %in% names(menu_groups())) tr(paste0("menu.", g), lang) else localize(m[[1]]$menu_title %||% g, lang)))
      })))
    htmltools::tagList(
      rgroup(menus, soon_menu),
      if (area == "visual") rgroup(rbtn("signpost", tr("toolbar.assistant", lang), "assistant")),
      if (area == "analysis") rgroup(rbtn("signpost", tr("toolbar.assistant_analysis", lang), "assistant_analysis")),
      # Los módulos no son análisis: aparte, tras dos rayas.
      if (area == "analysis") htmltools::tags$div(class = "cm-rgroup cm-rgroup-modules", lapply(list_modules(), function(m)
        htmltools::tags$button(type = "button", class = "cm-rbtn cm-module", `data-module` = m$id,
                               title = paste0(m$title, ": ", localize(m$description, lang)), cm_icon(m$icon), htmltools::tags$span(m$title)))),
      htmltools::tags$div(
        class = "cm-search",
        htmltools::tags$i(class = "bi bi-search"),
        htmltools::tags$input(type = "search", class = "cm-search-input", `data-area` = area,
                              placeholder = tr(if (area == "visual") "toolbar.search_visual" else "toolbar.search", lang),
                              autocomplete = "off", `aria-label` = tr("toolbar.search", lang)),
        htmltools::tags$div(class = "cm-search-results", hidden = NA)
      )
    )
  }
  output$ribbon_analysis <- shiny::renderUI(ribbon_for("analysis"))
  output$ribbon_visual <- shiny::renderUI(ribbon_for("visual"))

  # Salidas: vista de datos ---------------------------------------------------------------
  output$welcome <- shiny::renderUI({
    if (!is.null(dataset())) return(NULL)
    htmltools::tags$div(
      class = "cm-welcome",
      htmltools::tags$img(src = "comet-www/comet-logo.svg", alt = "COMET", class = "cm-welcome-logo"),
      htmltools::tags$h2(L("app.welcome_title")),
      htmltools::tags$p(L("app.welcome_text")),
      htmltools::tags$div(
        class = "cm-welcome-actions",
        htmltools::tags$button(type = "button", class = "btn btn-primary cm-ribbon-action", `data-action` = "open",
                               cm_icon("folder-open"), " ", L("toolbar.open")),
        htmltools::tags$button(type = "button", class = "btn btn-outline-secondary cm-ribbon-action", `data-action` = "example",
                               cm_icon("book-open-text"), " ", L("toolbar.example")),
        htmltools::tags$button(type = "button", class = "btn btn-outline-secondary cm-ribbon-action", `data-action` = "blank",
                               cm_icon("file-plus"), " ", L("app.new_sheet"))
      )
    )
  })

  shiny::outputOptions(output, "welcome", suspendWhenHidden = FALSE)

  # Barra de estado (en las tres pestañas): los datos a la izquierda y la
  # versión de COMET a la derecha (abre «Acerca de COMET»).
  output$status_data <- shiny::renderUI({
    ds <- dataset()
    version <- htmltools::tags$button(
      type = "button", class = "cm-status-version cm-ribbon-action", `data-action` = "about", title = L("about.open"),
      paste("COMET", comet_info()$version))
    if (is.null(ds)) return(htmltools::tagList(htmltools::tags$span(L("data.no_data")), version))
    htmltools::tagList(
      htmltools::tags$span(htmltools::tags$i(class = "bi bi-database"), ds$name),
      htmltools::tags$span(L("data.cases", n = nrow(ds$data))),
      htmltools::tags$span(L("data.variables_count", n = ncol(ds$data))),
      if (!is.null(ds$filter)) htmltools::tags$button(
        type = "button", class = paste("cm-status-filter cm-ribbon-action", if (filter_active(ds)) "is-on"), `data-action` = "filter",
        title = ds$filter$condition, htmltools::tags$i(class = "bi bi-funnel"),
        if (filter_active(ds)) L("filter.status", n = nrow(ds$data) - length(excluded_rows(ds)), total = nrow(ds$data))
        else L("filter.status_off")),
      if (!is.null(ds$split)) htmltools::tags$button(
        type = "button", class = paste("cm-status-filter cm-ribbon-action", if (split_active(ds)) "is-on"), `data-action` = "split",
        cm_icon("square-split-vertical"), if (split_active(ds)) L("cases.split_status", vars = paste(ds$split$vars, collapse = ", ")) else L("cases.split_status_off")),
      if (!is.null(ds$weight)) htmltools::tags$button(
        type = "button", class = paste("cm-status-filter cm-ribbon-action", if (weight_active(ds)) "is-on"), `data-action` = "weight",
        cm_icon("barbell"), if (weight_active(ds)) L("cases.weight_status", var = ds$weight$var) else L("cases.weight_status_off")),
      version
    )
  })

  output$variable_panel <- shiny::renderUI({
    meta_rev()
    ds <- dataset()
    lang <- ui_lang()
    var <- selected_var()
    head <- htmltools::tags$div(class = "cm-pane-head", htmltools::tags$i(class = "bi bi-sliders"),
                                tr("variable.title", lang))
    if (is.null(ds) || is.null(var) || !var %in% names(ds$vars)) {
      return(htmltools::tagList(head, htmltools::tags$p(class = "cm-muted cm-pane-empty", tr("variable.none", lang))))
    }
    htmltools::tagList(head, variable_editor(ds, var, lang))
  })

  # Salidas: opciones y resultados de cada área -------------------------------------------
  for (area in areas) local({
    ar <- area
    # Panel de opciones: todos los análisis apilados (como en JASP), con el
    # activo desplegado; sirve de índice de lo que se ha hecho.
    output[[paste0("options_", ar)]] <- shiny::renderUI({
      id <- active[[ar]]
      current <- ids[[ar]]
      lang <- ui_lang()
      meta_rev()
      panel_rev[[ar]]
      ds <- shiny::isolate(dataset())
      titles_rev()
      head <- htmltools::tags$div(class = "cm-pane-head", htmltools::tags$i(class = "bi bi-sliders"),
                                  tr("analysis.options", lang),
                                  htmltools::tags$button(type = "button", class = "cm-fold",
                                                         `data-t-fold` = tr("analysis.fold", lang),
                                                         `data-t-unfold` = tr("analysis.unfold", lang),
                                                         title = tr("analysis.fold", lang), `aria-label` = tr("analysis.fold", lang),
                                                         htmltools::tags$i(class = "bi bi-chevron-double-left")))
      if (!length(current)) {
        return(htmltools::tagList(head, htmltools::tags$p(class = "cm-muted cm-pane-empty",
          tr(if (ar == "visual") "analysis.no_active_visual" else "analysis.no_active", lang))))
      }
      stack <- lapply(current, function(iid) {
        inst <- st$inst[[iid]]
        if (is.null(inst)) return(NULL)
        a <- get_analysis(inst$analysis)
        open <- identical(iid, id)
        htmltools::tags$section(
          class = paste("cm-stack-item", if (open) "is-open"), `data-id` = iid,
          htmltools::tags$div(
            class = "cm-stack-head", `data-id` = iid, role = "button", tabindex = "0", draggable = "true",
            title = tr("analysis.drag_to_reorder", lang),
            `aria-expanded` = if (open) "true" else "false",
            `data-name` = instance_title(inst, a, lang),
            htmltools::tags$span(class = "cm-stack-icon", cm_icon(menu_icon(a$menu %||% ""))),
            htmltools::tags$i(class = paste0("bi bi-chevron-", if (open) "down" else "right")),
            htmltools::tags$span(class = "cm-stack-title", instance_title(inst, a, lang)),
            htmltools::tags$span(
              class = "cm-stack-actions",
              if (!is.null(manual_chapter_of(inst$analysis, lang)))
                htmltools::tags$button(type = "button", class = "cm-stack-manual", `data-cm-manual` = inst$analysis,
                                       title = tr("manual.about", lang), `aria-label` = tr("manual.about", lang), cm_icon("book-open")),
              htmltools::tags$button(type = "button", class = "cm-stack-dup", `data-id` = iid,
                                     title = tr("results.duplicate", lang), htmltools::tags$i(class = "bi bi-copy")),
              htmltools::tags$button(type = "button", class = "cm-remove", `data-id` = iid,
                                     title = tr("analysis.remove", lang), htmltools::tags$i(class = "bi bi-x-lg"))
            )
          ),
          if (open) htmltools::tags$div(
            class = "cm-options-body",
            lapply(a$options, build_option_ui, instance = iid, values = inst$options, dataset = ds, lang = lang,
                   hidden = option_visibility(a, inst$options))
          )
        )
      })
      htmltools::tagList(head, htmltools::tags$div(class = "cm-stack", stack))
    })
    output[[paste0("results_", ar)]] <- shiny::renderUI({
      lang <- ui_lang()
      current <- ids[[ar]]
      titles_rev()
      if (!length(current)) {
        return(htmltools::tags$div(
          class = "cm-results-empty",
          cm_icon(if (ar == "visual") "presentation-chart" else "sigma"),
          tr(if (ar == "visual") "results.empty_visual" else "results.empty", lang)
        ))
      }
      rlang <- res_view()$rs$lang
      htmltools::tags$div(class = "cm-document",
                          `data-t-duplicate` = tr("results.duplicate", lang),
                          `data-t-remove` = tr("results.remove_analysis", lang),
                          `data-t-copyall` = tr("results.copy_all", lang),
                          lapply(current, function(id) {
        a <- get_analysis(st$inst[[id]]$analysis)
        collapsed <- isTRUE(st$inst[[id]]$collapsed)
        htmltools::tags$article(
          class = paste("cm-result", if (collapsed) "is-collapsed", if (isTRUE(st$stale[[id]])) "is-stale"), `data-id` = id, `data-area` = ar,
          htmltools::tags$header(
            class = "cm-result-head",
            htmltools::tags$h2(class = "cm-result-title", contenteditable = "true", spellcheck = "false",
                               title = tr("results.rename", lang), `data-id` = id,
                               `data-original` = localize(a$title, rlang),
                               instance_title(st$inst[[id]], a, rlang)),
            htmltools::tags$span(class = "cm-busy", `data-id` = id, role = "status", `aria-live` = "polite",
                                 htmltools::tags$span(class = "cm-spinner", `aria-hidden` = "true"),
                                 htmltools::tags$span(class = "cm-busy-text", tr("results.computing", lang)),
                                 htmltools::tags$button(type = "button", class = "cm-cancel", `data-id` = id, hidden = NA,
                                                        tr("results.cancel", lang))),
            # Con "Actualizar los resultados automáticamente" desactivado.
            htmltools::tags$button(type = "button", class = "cm-update", `data-id` = id,
                                   hidden = if (!isTRUE(st$stale[[id]])) NA,
                                   htmltools::tags$i(class = "bi bi-arrow-repeat"), tr("results.update", lang)),
            htmltools::tags$span(
              class = "cm-result-actions",
              htmltools::tags$button(type = "button", class = "cm-collapse", `data-id` = id,
                                     title = tr("results.collapse", lang), `aria-label` = tr("results.collapse", lang),
                                     `aria-expanded` = if (collapsed) "false" else "true",
                                     htmltools::tags$i(class = "bi bi-chevron-up")),
              htmltools::tags$button(type = "button", class = "cm-remove", `data-id` = id,
                                     title = tr("analysis.remove", lang), `aria-label` = tr("analysis.remove", lang),
                                     htmltools::tags$i(class = "bi bi-x-lg"))
            )
          ),
          shiny::uiOutput(paste0("res_", id))
        )
      }))
    })
  })

  # Estado inicial.
  if (!is.null(initial)) session$onFlushed(function() push_grid(initial), once = TRUE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Nombre de un análisis: el que le haya puesto el usuario o el del catálogo.
instance_title <- function(inst, a, lang) if (!is.null(inst$title)) inst$title else localize(a$title, lang)

# Ajustes que se recuerdan entre sesiones y comprobación de los leídos del
# navegador (se descarta lo que no sea válido).
stored_settings <- function(s) {
  s[intersect(c("lang", "results_lang", "pub_style", "decimal", "decimals", "p_decimals", "ui_font", "ui_theme", "show_syntax", "auto_update", "plot_style"), names(s))]
}

clean_settings <- function(x) {
  if (!is.list(x) || !length(x)) return(list())
  out <- list()
  if (isTRUE(x$lang %in% comet_languages())) out$lang <- x$lang
  if (isTRUE(x$results_lang %in% comet_languages())) out$results_lang <- x$results_lang
  if (isTRUE(x$decimal %in% c(".", ","))) out$decimal <- x$decimal
  if (isTRUE(x$pub_style %in% c("apa", "ama", "chicago"))) out$pub_style <- x$pub_style
  if (isTRUE(x$ui_font %in% names(ui_font_choices()))) out$ui_font <- x$ui_font
  if (isTRUE(x$ui_theme %in% c("light", "dark"))) out$ui_theme <- x$ui_theme
  int <- function(v, lo, hi) { v <- suppressWarnings(as.integer(v)); if (length(v) == 1 && !is.na(v) && v >= lo && v <= hi) v }
  out$decimals <- int(x$decimals, 0, 6)
  out$p_decimals <- int(x$p_decimals, 2, 6)
  if (is.logical(x$show_syntax) && length(x$show_syntax) == 1 && !is.na(x$show_syntax)) out$show_syntax <- x$show_syntax
  if (is.logical(x$auto_update) && length(x$auto_update) == 1 && !is.na(x$auto_update)) out$auto_update <- x$auto_update
  if (is.list(x$plot_style)) out$plot_style <- clean_plot_style(x$plot_style)
  Filter(Negate(is.null), out)
}

# Desplegable de letra en el panel de opciones.
font_select <- function(id, label, choices, selected, lang) {
  shiny::selectInput(id, label, choices = stats::setNames(names(choices), vapply(choices, localize, "", lang = lang)),
                     selected = selected, selectize = FALSE)
}

# Controles del estilo de los gráficos en el panel de opciones. La letra está
# arriba, con la del programa ("Letra de los resultados y gráficos").
plot_style_controls <- function(st, lang) {
  ch <- plot_style_choices()
  sel <- function(k, label) {
    opts <- ch[[k]]
    shiny::selectInput(paste0("set_st_", k), tr(label, lang),
                       choices = stats::setNames(names(opts), vapply(opts, localize, "", lang = lang)),
                       selected = st[[k]], selectize = FALSE)
  }
  htmltools::tags$div(class = "cm-style-settings",
    htmltools::tags$h6(class = "cm-settings-heading", cm_icon("palette"), " ", tr("settings.plot_style", lang)),
    htmltools::tags$p(class = "cm-muted cm-small", tr("settings.plot_style_help", lang)),
    htmltools::tags$div(class = "cm-settings-grid",
      shiny::numericInput("set_st_size", tr("settings.st_size", lang), st$size, min = 6, max = 24, step = 1),
      sel("theme", "settings.st_theme"), sel("grid", "settings.st_grid"),
      sel("legend", "settings.st_legend"), sel("palette", "settings.st_palette"),
      sel("fill", "settings.st_fill"), sel("accent", "settings.st_accent")),
    htmltools::tags$div(class = "cm-style-preview", shiny::uiOutput("style_preview")),
    shiny::actionLink("style_reset", tr("settings.st_reset", lang)))
}

# Estilo a partir de los controles del panel (lo que falte, del estilo actual).
style_from_inputs <- function(input, current) {
  st <- clean_plot_style(current)
  for (k in c("font", "theme", "grid", "legend", "palette", "fill", "accent")) {
    v <- input[[paste0("set_st_", k)]]
    if (!is.null(v)) st[[k]] <- v
  }
  if (!is.null(input$set_st_size)) st$size <- input$set_st_size
  clean_plot_style(st)
}

# Guarda en los datos las variables que devuelve un análisis. Solo modifica
# las que han cambiado, para no provocar recálculos en cadena.
apply_saves <- function(ds, saves) {
  changed <- character(0)
  for (name in names(saves)) {
    sv <- saves[[name]]
    values <- sv$values
    if (length(values) != nrow(ds$data)) next
    measure <- if (is.null(sv$measure)) "continuous" else sv$measure
    label <- if (is.null(sv$label)) "" else as.character(sv$label)
    if (name %in% names(ds$vars)) {
      same <- isTRUE(all.equal(ds$data[[name]], values, check.attributes = FALSE)) &&
        identical(ds$vars[[name]]$label, label)
      if (same) next
    } else {
      ds <- add_variable(ds, name, measure = measure)
      # Variables calculadas (puntuaciones factoriales, z, residuos...): 5
      # decimales en la hoja si no son enteras.
      if (is.numeric(values) && any(abs(values - round(values)) > 1e-9, na.rm = TRUE)) ds$vars[[name]]$decimals <- 5L
    }
    ds$data[[name]] <- if (is.numeric(values)) as.numeric(values) else as.character(values)
    ds$vars[[name]]$type <- if (is.numeric(values)) "numeric" else "text"
    ds$vars[[name]]$label <- label
    changed <- c(changed, name)
  }
  list(ds = ds, changed = changed)
}

# Editor de la variable seleccionada.
variable_editor <- function(ds, var, lang) {
  v <- ds$vars[[var]]
  x <- ds$data[[var]]
  is_missing <- is.na(x) | (as.character(x) %in% v$missing) | (is.character(x) & !nzchar(trimws(ifelse(is.na(x), "", x))))
  field <- function(label, input, help = NULL) {
    htmltools::tags$div(class = "cm-field", htmltools::tags$label(label), input,
                        if (!is.null(help)) htmltools::tags$div(class = "cm-help", help))
  }
  value_row <- function(value = "", label = "") {
    htmltools::tags$tr(
      htmltools::tags$td(htmltools::tags$input(type = "text", class = "form-control form-control-sm", value = value)),
      htmltools::tags$td(htmltools::tags$input(type = "text", class = "form-control form-control-sm", value = label)),
      htmltools::tags$td(
        class = "cm-values-actions",
        htmltools::tags$button(type = "button", class = "cm-mini", `data-values-action` = "up",
                               title = tr("variable.move_up", lang), htmltools::tags$i(class = "bi bi-arrow-up")),
        htmltools::tags$button(type = "button", class = "cm-mini", `data-values-action` = "down",
                               title = tr("variable.move_down", lang), htmltools::tags$i(class = "bi bi-arrow-down")),
        htmltools::tags$button(type = "button", class = "cm-mini", `data-values-action` = "remove",
                               title = tr("variable.remove", lang), htmltools::tags$i(class = "bi bi-x-lg"))
      )
    )
  }
  derived <- if (!is.null(v$derive)) htmltools::tags$div(
    class = paste("cm-derived", if (!is.null(v$derive$error)) "is-error"),
    htmltools::tags$div(class = "cm-derived-head", htmltools::tags$i(class = "bi bi-calculator"),
                        tr(paste0("transform.kind_", v$derive$type), lang)),
    htmltools::tags$code(derive_description(ds, var, lang)),
    if (!is.null(v$derive$error)) htmltools::tags$div(class = "cm-derived-error", v$derive$error),
    htmltools::tags$div(class = "cm-help", tr("transform.live_help", lang)),
    htmltools::tags$div(
      class = "cm-derived-actions",
      htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary", `data-var-action` = "edit_derived",
                             htmltools::tags$i(class = "bi bi-pencil"), " ", tr("transform.edit_button", lang)),
      htmltools::tags$button(type = "button", class = "btn btn-sm btn-link", `data-var-action` = "freeze",
                             title = tr("transform.freeze_help", lang), tr("transform.freeze", lang)))
  )
  htmltools::tags$div(
    class = "cm-var-editor", `data-var` = var,
    derived,
    field(tr("variable.name", lang),
          htmltools::tags$input(type = "text", class = "form-control form-control-sm", `data-field` = "name", value = v$name)),
    field(tr("variable.display", lang),
          htmltools::tags$input(type = "text", class = "form-control form-control-sm", `data-field` = "display",
                                value = if (is.null(v$display)) "" else v$display, placeholder = v$name),
          help = tr("variable.display_help", lang)),
    field(tr("variable.label", lang),
          htmltools::tags$input(type = "text", class = "form-control form-control-sm", `data-field` = "label", value = v$label)),
    field(tr("variable.measure", lang), htmltools::tags$div(
      class = "cm-segmented", role = "radiogroup",
      lapply(measure_types(), function(m) {
        id <- paste0("measure-", m)
        htmltools::tagList(
          htmltools::tags$input(type = "radio", name = "cm-measure", id = id, value = m, `data-field` = "measure",
                                checked = if (m == v$measure) NA else NULL),
          htmltools::tags$label(`for` = id, htmltools::tags$span(class = paste0("cm-measure cm-measure-", m)),
                                tr(paste0("measures.", m), lang))
        )
      })
    )),
    field(tr("variable.values", lang), htmltools::tags$div(
      class = "cm-values",
      htmltools::tags$table(
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th(tr("variable.value", lang)), htmltools::tags$th(tr("variable.value_label", lang)),
          htmltools::tags$th()
        )),
        htmltools::tags$tbody(lapply(seq_len(nrow(v$values)), function(i) value_row(v$values$value[i], v$values$label[i])))
      ),
      htmltools::tags$template(value_row()),
      htmltools::tags$div(
        class = "cm-values-buttons",
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-values-action` = "add",
                               htmltools::tags$i(class = "bi bi-plus-lg"), " ", tr("variable.add_value", lang)),
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-link", `data-var-action` = "fill_values",
                               tr("variable.fill_values", lang))
      )
    ), help = tr("variable.values_help", lang)),
    if (v$type == "numeric") field(tr("variable.decimals", lang),
          htmltools::tags$input(type = "number", class = "form-control form-control-sm cm-input-narrow", `data-field` = "decimals",
                                min = 0, max = 10, step = 1, value = if (is.null(v$decimals) || is.na(v$decimals)) "" else v$decimals),
          help = tr("variable.decimals_help", lang)),
    field(tr("variable.missing", lang),
          htmltools::tags$input(type = "text", class = "form-control form-control-sm", `data-field` = "missing",
                                value = paste(v$missing, collapse = " ")),
          help = tr("variable.missing_help", lang)),
    htmltools::tags$div(
      class = "cm-var-summary",
      htmltools::tags$h3(tr("variable.summary", lang)),
      htmltools::tags$dl(
        htmltools::tags$dt(tr("variable.valid", lang)), htmltools::tags$dd(sum(!is_missing)),
        htmltools::tags$dt(tr("variable.missing_count", lang)), htmltools::tags$dd(sum(is_missing)),
        htmltools::tags$dt(tr("variable.distinct", lang)), htmltools::tags$dd(length(unique(x[!is_missing]))),
        htmltools::tags$dt(tr("variable.stored", lang)),
        htmltools::tags$dd(tr(paste0("variable.stored_", v$type), lang))
      )
    )
  )
}

# Código de R para cargar los datos, para la sintaxis que se muestra.
dataset_code <- function(ds) {
  read <- if (identical(ds$name, "ejemplo") && is.null(ds$source)) "datos <- comet::example_dataset()"
    else paste0("datos <- comet::read_data(\"", if (is.null(ds$source)) paste0(ds$name, ".csv") else ds$source, "\")")
  # Variables calculadas, transformaciones y filtro.
  c(read, transform_code(ds))
}
