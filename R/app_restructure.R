# Aplicación: Reestructurar, Combinar, Segmentar y Ponderar ------------------------------------
#
# Ventanas de la pestaña Datos (cálculo en R/restructure.R y R/cases.R). Se
# llaman desde app_server() con las mismas piezas de estado que las de
# Calcular, Transformar y Filtrar (R/app_transform.R), más:
#   n_analyses()   número de análisis abiertos (para avisar de lo que cambia)

restructure_server <- function(input, output, session, dataset, apply_ds, L, lang, n_analyses) {
  st <- new.env(parent = emptyenv())
  st$sets <- list(); st$next_id <- 0L; st$index_auto <- ""
  sets_rev <- shiny::reactiveVal(0)
  other <- shiny::reactiveVal(NULL)
  box <- function(ok, ...) htmltools::tags$div(class = paste("cm-tf-preview", if (!ok) "is-error"), ...)
  ptext <- function(e) if (!is.null(e$key)) (if (inherits(e, "comet_bad_cases")) cases_text else restructure_text)(e, lang()) else conditionMessage(e)
  help <- function(text) htmltools::tags$div(class = "cm-help", text)
  title <- function(icon, text) htmltools::tagList(cm_icon(icon), " ", text)
  multi <- function(id, label, choices, selected = NULL, max = NULL, plugins = TRUE)
    shiny::selectizeInput(id, label, choices = choices, selected = selected, multiple = TRUE, width = "100%",
                          options = c(list(hideSelected = FALSE, maxItems = max), if (plugins) list(plugins = list("remove_button", "drag_drop"))))
  attempt <- function(expr) tryCatch(expr, comet_bad_restructure = function(e) e, comet_bad_cases = function(e) e,
                                     comet_no_variable = function(e) e, comet_bad_formula = function(e) e)

  # Resultado previsto: tamaño, avisos y primeras filas.
  preview_ui <- function(r) {
    if (is.null(r)) return(NULL)
    if (inherits(r, "error")) return(box(FALSE, ptext(r)))
    notes <- lapply(restructure_notes(r), restructure_text, lang = lang())
    show <- utils::head(r$data, 6)
    # Primero el identificador y lo que cambia; después, el resto.
    old <- names(shiny::isolate(dataset())$vars)
    lead <- names(show)[vapply(r$vars, function(v) v$measure == "id", TRUE)]
    cols <- unique(c(utils::head(lead, 1), setdiff(names(show), old), names(show)))
    cols <- utils::head(cols, 12)
    cell <- function(v, x) {
      x <- as.character(x); lab <- r$vars[[v]]$values
      x <- ifelse(x %in% lab$value, lab$label[match(x, lab$value)], x)
      ifelse(is.na(x), "", x)
    }
    body <- lapply(cols, function(v) cell(v, show[[v]]))
    htmltools::tagList(
      box(TRUE, L("restructure.preview", n = nrow(r$data), nvars = ncol(r$data))),
      if (length(notes)) htmltools::tags$ul(class = "cm-tf-notes", lapply(notes, htmltools::tags$li)),
      htmltools::tags$div(class = "cm-tf-table", htmltools::tags$table(
        htmltools::tags$thead(htmltools::tags$tr(lapply(cols, htmltools::tags$th), if (ncol(r$data) > length(cols)) htmltools::tags$th("\u2026"))),
        htmltools::tags$tbody(lapply(seq_len(nrow(show)), function(i) htmltools::tags$tr(lapply(body, function(b) htmltools::tags$td(b[i]))))))))
  }
  change_help <- function() help(htmltools::tagList(L("restructure.replace_help"), if (n_analyses() > 0) paste0(" ", L("restructure.replace_analyses"))))
  footer <- function(ok_id, save_id) htmltools::tagList(
    shiny::downloadButton(save_id, L("restructure.save_as"), class = "btn-outline-secondary me-auto", icon = NULL),
    shiny::modalButton(L("common.cancel")),
    shiny::actionButton(ok_id, L("restructure.apply"), class = "btn-primary"))
  finish <- function(r) {
    if (is.null(r)) return()
    if (inherits(r, "error")) return(shiny::showNotification(ptext(r), type = "error", duration = 8))
    attr(r, "comet_notes") <- NULL
    shiny::removeModal()
    apply_ds(r)
    shiny::showNotification(L("restructure.done", n = nrow(r$data), nvars = ncol(r$data)), type = "message", duration = 5)
  }
  save_as <- function(get) shiny::downloadHandler(
    filename = function() paste0(gsub("[^[:alnum:]_ .-]", "", dataset()$name), "_2.comet"),
    content = function(file) {
      r <- get()
      if (is.null(r) || inherits(r, "error")) {
        shiny::showNotification(if (is.null(r)) L("restructure.err_no_columns") else ptext(r), type = "error", duration = 8)
        stop("comet")
      }
      attr(r, "comet_notes") <- NULL
      r$name <- paste0(r$name, "_2")
      save_project(file, r)
    })

  # Reestructurar -------------------------------------------------------------------------------
  new_set <- function(name = "", vars = character(0)) {
    st$next_id <- st$next_id + 1L
    list(id = st$next_id, name = name, vars = vars)
  }
  sync_sets <- function() st$sets <- lapply(st$sets, function(s) {
    s$name <- input[[paste0("rs_name_", s$id)]] %||% s$name
    # Una caja vacía llega como NULL: se distingue por si ya se ha dibujado.
    if (!is.null(input[[paste0("rs_name_", s$id)]])) s$vars <- input[[paste0("rs_cols_", s$id)]] %||% character(0)
    s
  })
  open_restructure <- function() {
    ds <- dataset()
    if (is.null(ds) || !ncol(ds$data)) return()
    v <- names(ds$vars)
    st$sets <- list(new_set()); st$index_auto <- ""
    sets_rev(sets_rev() + 1)
    ids <- v[vapply(ds$vars, function(x) x$measure == "id", TRUE)]
    # Si el identificador se repite, los datos ya están en formato largo.
    long_now <- length(ids) && anyDuplicated(ds$data[[ids[1]]]) > 0
    cat <- function(m) v[vapply(ds$vars, function(x) x$measure %in% m, TRUE)]
    shiny::showModal(shiny::modalDialog(
      title = title("arrows-out-line-horizontal", L("restructure.title")), size = "l", easyClose = FALSE,
      htmltools::tags$div(class = "cm-tf cm-restructure",
        shiny::radioButtons("rs_kind", NULL, width = "100%", selected = if (long_now) "wide" else "long",
                            choices = stats::setNames(c("long", "wide"), c(L("restructure.to_long"), L("restructure.to_wide")))),
        shiny::conditionalPanel("input.rs_kind == 'long'",
          help(L("restructure.long_help")),
          htmltools::tags$label(class = "control-label", L("restructure.sets")),
          shiny::uiOutput("rs_sets"),
          shiny::uiOutput("rs_separate"),
          shiny::actionButton("rs_add", htmltools::tagList(htmltools::tags$i(class = "bi bi-plus-lg"), " ", L("restructure.add_set")),
                              class = "btn-sm btn-outline-secondary"),
          htmltools::tags$div(class = "cm-tf-gap"),
          shiny::textInput("rs_index", L("restructure.index"), width = "100%", placeholder = "tiempo(pre, post, seguimiento)"),
          help(L("restructure.index_help")),
          shiny::selectInput("rs_id", L("restructure.id"), width = "100%", selected = if (length(ids)) ids[1] else "",
                             choices = c(stats::setNames("", L("restructure.id_new")), stats::setNames(v, v))),
          shiny::checkboxInput("rs_drop", L("restructure.drop_empty"), FALSE, width = "100%")),
        shiny::conditionalPanel("input.rs_kind == 'wide'",
          help(L("restructure.wide_help")),
          multi("rs_ids", L("restructure.ids"), v, if (length(ids)) ids[1]),
          multi("rs_index_vars", L("restructure.index_vars"), cat(c("nominal", "ordinal", "continuous"))),
          multi("rs_values", L("restructure.values"), v),
          shiny::radioButtons("rs_order", L("restructure.order"), width = "100%", inline = TRUE,
                              choices = stats::setNames(c("variable", "index"), c(L("restructure.order_variable"), L("restructure.order_index"))))),
        shiny::uiOutput("rs_preview"),
        change_help()),
      footer = footer("rs_ok", "rs_save")))
  }
  output$rs_sets <- shiny::renderUI({
    sets_rev()
    ds <- shiny::isolate(dataset())
    if (is.null(ds)) return(NULL)
    v <- names(ds$vars)[vapply(ds$vars, function(x) x$measure != "id", TRUE)]
    htmltools::tags$div(class = "cm-rs-sets", lapply(st$sets, function(s) htmltools::tags$div(class = "cm-rs-set",
      shiny::textInput(paste0("rs_name_", s$id), NULL, value = s$name, placeholder = L("restructure.set_name"), width = "100%"),
      multi(paste0("rs_cols_", s$id), NULL, v, s$vars),
      if (length(st$sets) > 1) htmltools::tags$button(type = "button", class = "cm-mini cm-rs-remove", `data-set` = s$id, title = L("variable.remove"),
                                                      htmltools::tags$i(class = "bi bi-x-lg")) else htmltools::tags$span())))
  })
  shiny::observeEvent(input$rs_add, { sync_sets(); st$sets[[length(st$sets) + 1]] <- new_set(); sets_rev(sets_rev() + 1) })
  shiny::observeEvent(input$rs_remove, {
    sync_sets()
    st$sets <- Filter(function(s) s$id != as.integer(input$rs_remove$id), st$sets)
    sets_rev(sets_rev() + 1)
  })
  current_sets <- function() {
    sets_rev()
    for (s in st$sets) { input[[paste0("rs_name_", s$id)]]; input[[paste0("rs_cols_", s$id)]] }
    sync_sets()
    st$sets
  }
  # Con varias columnas de más de una variable (ans_pre, ans_post, dep_pre,
  # dep_post), se ofrece separarlas por su nombre.
  guessed <- shiny::reactive({
    s <- current_sets()
    if (length(s) != 1 || length(s[[1]]$vars) < 4) return(NULL)
    g <- guess_sets(s[[1]]$vars)
    if (is.null(g) || length(g$sets) < 2) NULL else g
  })
  output$rs_separate <- shiny::renderUI({
    g <- guessed()
    if (is.null(g)) return(NULL)
    shiny::actionButton("rs_split", L("restructure.separate", n = length(g$sets), vars = some_names(names(g$sets), 5)), class = "btn-sm btn-outline-primary cm-rs-separate")
  })
  shiny::observeEvent(input$rs_split, {
    g <- guessed()
    if (is.null(g)) return()
    st$sets <- lapply(names(g$sets), function(n) new_set(n, g$sets[[n]]))
    sets_rev(sets_rev() + 1)
  })
  # Nombre y niveles propuestos a partir de las columnas, mientras no se
  # escriban a mano.
  shiny::observe({
    s <- current_sets()
    if (!length(s)) return()
    vars <- s[[1]]$vars
    typed <- shiny::isolate(input$rs_index) %||% ""
    if (length(vars) < 2 || (nzchar(typed) && !identical(typed, st$index_auto))) return()
    g <- guess_sets(vars)
    lv <- if (!is.null(g) && length(g$sets) == 1) g$levels else vars
    lv <- gsub("[(),;]", " ", lv)
    st$index_auto <- paste0(L("restructure.index_default"), "(", paste(lv, collapse = ", "), ")")
    shiny::updateTextInput(session, "rs_index", value = st$index_auto)
    # Y el nombre de la variable, el principio común.
    if (!is.null(g) && length(g$sets) == 1 && !nzchar(s[[1]]$name) && !names(g$sets) %in% names(shiny::isolate(dataset())$vars))
      shiny::updateTextInput(session, paste0("rs_name_", s[[1]]$id), value = names(g$sets))
  })
  restructured <- shiny::reactive({
    ds <- dataset()
    if (is.null(ds) || is.null(input$rs_kind)) return(NULL)
    if (identical(input$rs_kind, "wide")) {
      if (!length(input$rs_ids) || !length(input$rs_index_vars) || !length(input$rs_values)) return(NULL)
      return(attempt(to_wide(ds, input$rs_ids, input$rs_index_vars, input$rs_values, group_by = input$rs_order %||% "variable")))
    }
    s <- Filter(function(x) length(x$vars) > 0, current_sets())
    if (!length(s) || length(s[[1]]$vars) < 2) return(NULL)
    attempt(to_long(ds, stats::setNames(lapply(s, `[[`, "vars"), vapply(s, `[[`, "", "name")), input$rs_index %||% "",
                    id = if (nzchar(input$rs_id %||% "")) input$rs_id, drop_empty = isTRUE(input$rs_drop), id_name = L("restructure.id_name")))
  })
  output$rs_preview <- shiny::renderUI(preview_ui(restructured()))
  output$rs_save <- save_as(function() shiny::isolate(restructured()))
  shiny::observeEvent(input$rs_ok, {
    r <- restructured()
    if (is.null(r)) return(shiny::showNotification(L(if (!identical(input$rs_kind, "wide")) "restructure.err_no_columns" else if (!length(input$rs_ids)) "restructure.err_no_id"
      else if (!length(input$rs_index_vars)) "restructure.err_no_index" else "restructure.err_no_values"), type = "error", duration = 6))
    finish(r)
  })

  # Combinar ------------------------------------------------------------------------------------
  open_merge <- function() {
    ds <- dataset()
    if (is.null(ds) || !ncol(ds$data)) return()
    other(NULL)
    shiny::showModal(shiny::modalDialog(
      title = title("unite-square", L("restructure.merge_title")), size = "l", easyClose = FALSE,
      htmltools::tags$div(class = "cm-tf cm-restructure",
        shiny::fileInput("mg_file", L("restructure.file"), width = "100%", buttonLabel = L("restructure.browse"), placeholder = L("restructure.no_file"),
                         accept = paste0(".", c(supported_extensions(), "comet"))),
        shiny::uiOutput("mg_options"),
        shiny::uiOutput("mg_preview"),
        change_help()),
      footer = footer("mg_ok", "mg_save")))
  }
  shiny::observeEvent(input$mg_file, {
    f <- input$mg_file
    ext <- tolower(tools::file_ext(f$name))
    r <- tryCatch({
      d <- if (ext == "comet") read_project(f$datapath)$dataset else read_data(f$datapath, name = tools::file_path_sans_ext(f$name), ext = ext)
      if (is.null(d) || !ncol(d$data)) stop(L("restructure.file_no_data"))
      d$source <- f$name
      d$name <- tools::file_path_sans_ext(f$name)
      d
    }, comet_bad_format = function(e) L("data.bad_format"), error = function(e) L("data.read_error", error = conditionMessage(e)))
    if (is.character(r)) { other(NULL); shiny::showNotification(r, type = "error", duration = 8) } else other(r)
  })
  output$mg_options <- shiny::renderUI({
    o <- other()
    ds <- shiny::isolate(dataset())
    if (is.null(o) || is.null(ds)) return(NULL)
    a <- names(ds$vars); b <- names(o$vars)
    common <- intersect(a, b)
    ids <- common[vapply(common, function(v) ds$vars[[v]]$measure == "id" || o$vars[[v]]$measure == "id" || grepl("^(id|caso|case|participant|sujeto|subject)", tolower(v)), TRUE)]
    # Con casi todas las variables iguales, lo normal es añadir casos.
    kind <- if (length(common) > max(1, length(b) / 2)) "cases" else "variables"
    htmltools::tagList(
      help(L("restructure.file_info", name = o$name, n = nrow(o$data), nvars = ncol(o$data))),
      shiny::radioButtons("mg_kind", NULL, selected = kind,
                          choices = stats::setNames(c("cases", "variables"), c(L("restructure.cases"), L("restructure.variables")))),
      shiny::conditionalPanel("input.mg_kind == 'cases'",
        help(L("restructure.cases_help")),
        shiny::checkboxInput("mg_source", L("restructure.source"), TRUE, width = "100%"),
        shiny::checkboxInput("mg_common", L("restructure.only_common"), FALSE, width = "100%")),
      shiny::conditionalPanel("input.mg_kind == 'variables'",
        help(L("restructure.variables_help")),
        shiny::radioButtons("mg_match", L("restructure.match"), width = "100%", inline = TRUE,
                            choices = stats::setNames(c("id", "order"), c(L("restructure.match_id"), L("restructure.match_order")))),
        shiny::conditionalPanel("input.mg_match == 'id'",
          htmltools::tags$div(class = "cm-tf-row",
            multi("mg_by", L("restructure.by"), a, utils::head(ids, 1)),
            multi("mg_by_other", L("restructure.by_other"), b, utils::head(ids, 1))),
          shiny::radioButtons("mg_keep", L("restructure.keep"), width = "100%", inline = TRUE,
                              choices = stats::setNames(c("first", "both", "all"), c(L("restructure.keep_first"), L("restructure.keep_both"), L("restructure.keep_all"))))),
        shiny::radioButtons("mg_repeated", L("restructure.repeated"), width = "100%", inline = TRUE,
                            choices = stats::setNames(c("suffix", "skip"), c(L("restructure.repeated_suffix"), L("restructure.repeated_skip"))))))
  })
  merged <- shiny::reactive({
    ds <- dataset(); o <- other()
    if (is.null(ds) || is.null(o) || is.null(input$mg_kind)) return(NULL)
    if (identical(input$mg_kind, "cases")) {
      src <- NULL
      if (isTRUE(input$mg_source)) {
        src <- L("restructure.source_name")
        i <- 2
        while (src %in% c(names(ds$vars), names(o$vars))) { src <- paste0(L("restructure.source_name"), i); i <- i + 1 }
      }
      return(attempt(merge_cases(ds, o, source = src, only_common = isTRUE(input$mg_common))))
    }
    by <- if (identical(input$mg_match, "order")) NULL else input$mg_by
    if (!identical(input$mg_match, "order") && (!length(by) || !length(input$mg_by_other))) return(attempt(bad_restructure("err_choose_by")))
    attempt(merge_variables(ds, o, by = by, by_other = if (length(by)) input$mg_by_other, keep = input$mg_keep %||% "first", repeated = input$mg_repeated %||% "suffix"))
  })
  output$mg_preview <- shiny::renderUI(preview_ui(merged()))
  output$mg_save <- save_as(function() shiny::isolate(merged()))
  shiny::observeEvent(input$mg_ok, {
    r <- merged()
    if (is.null(r)) return(shiny::showNotification(L("restructure.no_file"), type = "error", duration = 5))
    finish(r)
  })

  # Segmentar -----------------------------------------------------------------------------------
  open_split <- function() {
    ds <- dataset()
    if (is.null(ds)) return()
    v <- variables_by_measure(ds, c("nominal", "ordinal"))
    s <- ds$split
    shiny::showModal(shiny::modalDialog(
      title = title("square-split-vertical", L("cases.split_title")), size = "m", easyClose = FALSE,
      htmltools::tags$div(class = "cm-tf",
        help(L("cases.split_help")),
        if (!length(v)) box(FALSE, L("cases.split_none")) else htmltools::tagList(
          multi("sp_vars", L("cases.split_vars"), v, s$vars),
          shiny::radioButtons("sp_layout", L("cases.split_layout"), width = "100%", selected = s$layout %||% "groups",
                              choices = stats::setNames(c("groups", "compare"), c(L("cases.layout_groups"), L("cases.layout_compare")))),
          shiny::uiOutput("sp_preview"),
          shiny::checkboxInput("sp_active", L("cases.split_active"), is.null(s) || isTRUE(s$active)))),
      footer = htmltools::tagList(
        if (!is.null(s)) shiny::actionButton("sp_remove", L("cases.split_remove"), class = "btn-outline-danger me-auto"),
        shiny::modalButton(L("common.cancel")),
        if (length(v)) shiny::actionButton("sp_ok", L("transform.accept"), class = "btn-primary"))))
  }
  output$sp_preview <- shiny::renderUI({
    ds <- dataset()
    if (is.null(ds) || !length(input$sp_vars) || !all(input$sp_vars %in% names(ds$vars))) return(NULL)
    g <- attempt({
      d <- set_split(ds, input$sp_vars)
      split_groups(d, which(tryCatch(filter_rows(ds), error = function(e) rep(TRUE, nrow(ds$data)))))
    })
    if (inherits(g, "error")) return(box(FALSE, ptext(g)))
    n <- lengths(lapply(g, `[[`, "rows"))
    txt <- paste0(vapply(g, `[[`, "", "short"), ": ", n)
    if (length(txt) > 12) txt <- c(utils::head(txt, 12), "\u2026")
    box(TRUE, paste(c(txt, if (attr(g, "lost") > 0) tr("results.split_lost", lang(), n = attr(g, "lost"))), collapse = " \u00b7 "))
  })
  shiny::observeEvent(input$sp_ok, {
    ds <- dataset()
    shiny::req(ds)
    r <- attempt(set_split(ds, input$sp_vars, layout = input$sp_layout %||% "groups", active = isTRUE(input$sp_active)))
    if (inherits(r, "error")) return(shiny::showNotification(ptext(r), type = "error", duration = 6))
    shiny::removeModal()
    apply_ds(r)
  })
  shiny::observeEvent(input$sp_remove, { shiny::removeModal(); apply_ds(set_split(dataset(), NULL)) })

  # Ponderar ------------------------------------------------------------------------------------
  open_weight <- function() {
    ds <- dataset()
    if (is.null(ds)) return()
    v <- names(ds$vars)[vapply(ds$vars, function(x) x$type == "numeric" && x$measure != "id", TRUE)]
    w <- ds$weight
    shiny::showModal(shiny::modalDialog(
      title = title("barbell", L("cases.weight_title")), size = "m", easyClose = FALSE,
      htmltools::tags$div(class = "cm-tf",
        help(L("cases.weight_help")),
        shiny::selectizeInput("wt_var", L("cases.weight_var"), choices = c("", v), selected = w$var %||% "", width = "100%"),
        shiny::uiOutput("wt_preview"),
        shiny::checkboxInput("wt_active", L("cases.weight_active"), is.null(w) || isTRUE(w$active))),
      footer = htmltools::tagList(
        if (!is.null(w)) shiny::actionButton("wt_remove", L("cases.weight_remove"), class = "btn-outline-danger me-auto"),
        shiny::modalButton(L("common.cancel")),
        shiny::actionButton("wt_ok", L("transform.accept"), class = "btn-primary"))))
  }
  output$wt_preview <- shiny::renderUI({
    ds <- dataset()
    v <- input$wt_var
    if (is.null(ds) || is.null(v) || !nzchar(v) || !v %in% names(ds$vars)) return(NULL)
    w <- attempt(case_weights(set_weight(ds, v)))
    if (inherits(w, "error")) return(box(FALSE, ptext(w)))
    box(TRUE, paste(c(L("cases.weight_preview", rows = sum(w > 0), n = sum(w)), if (any(w == 0)) L("cases.weight_unused", n = sum(w == 0))), collapse = " "))
  })
  shiny::observeEvent(input$wt_ok, {
    ds <- dataset()
    shiny::req(ds)
    r <- attempt(set_weight(ds, input$wt_var, active = isTRUE(input$wt_active)))
    if (inherits(r, "error")) return(shiny::showNotification(ptext(r), type = "error", duration = 8))
    shiny::removeModal()
    apply_ds(r)
  })
  shiny::observeEvent(input$wt_remove, { shiny::removeModal(); apply_ds(set_weight(dataset(), NULL)) })

  list(restructure = open_restructure, merge = open_merge, split = open_split, weight = open_weight)
}
