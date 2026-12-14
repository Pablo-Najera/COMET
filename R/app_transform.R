# Aplicación: Calcular, Transformar y Filtrar --------------------------------------------------
#
# Ventanas de la pestaña Datos. Se llaman desde app_server() con las piezas
# de estado que necesitan:
#   dataset()       conjunto de datos activo
#   apply_ds(ds)    guarda los cambios (commit estructural)
#   L(key, ...)     texto traducido
#   select(var)     selecciona una variable en el editor
#   lang()          idioma de la interfaz

transform_server <- function(input, output, session, dataset, apply_ds, L, select, lang) {
  tf <- new.env(parent = emptyenv())
  tf$edit <- NULL          # variable derivada que se edita (o NULL si es nueva)
  rules_rev <- shiny::reactiveVal(0)
  tf$rules <- list()       # filas de reglas de recodificación: list(id, old, new)
  tf$next_rule <- 0L

  vars_of <- function(ds, measures = measure_types()) variables_by_measure(ds, measures)
  numeric_vars <- function(ds) names(ds$vars)[vapply(ds$vars, function(v) v$type == "numeric" && v$measure != "id", logical(1))]

  # Botones que escriben en el cuadro de la fórmula o de la condición.
  insert_buttons <- function(target, items, class = "") {
    htmltools::tags$div(class = paste("cm-insert-list", class), lapply(names(items), function(lbl)
      htmltools::tags$button(type = "button", class = "cm-insert", `data-target` = target,
                             `data-insert` = items[[lbl]], lbl)))
  }
  # Funciones de la ventana Calcular, por grupos, con su descripción y un
  # ejemplo al pasar el ratón.
  function_buttons <- function(target) {
    cat <- formula_catalog()
    htmltools::tagList(lapply(names(cat), function(g) htmltools::tags$div(
      class = "cm-fn-group",
      htmltools::tags$div(class = "cm-fn-group-title", L(paste0("formula_fn.group_", g))),
      htmltools::tags$div(class = "cm-insert-list", lapply(cat[[g]], function(f)
        htmltools::tags$button(type = "button", class = "cm-insert", `data-target` = target, `data-insert` = f$insert,
                               `data-tip` = L(paste0("formula_fn.", f$key)),
                               `data-tip-example` = paste0(L("formula_fn.example"), ": ", f$example), f$label)))
    )))
  }
  var_buttons <- function(ds, target) {
    v <- names(ds$vars)
    insert_buttons(target, stats::setNames(as.list(vapply(v, r_name, "")), v), "cm-insert-vars")
  }
  measure_choices <- function(auto = TRUE) {
    ch <- stats::setNames(measure_types(), vapply(measure_types(), function(m) L(paste0("measures.", m)), ""))
    if (auto) c(stats::setNames("auto", L("transform.measure_auto")), ch) else ch
  }
  preview_box <- function(ok, text) htmltools::tags$div(class = paste("cm-tf-preview", if (!ok) "is-error"), text)
  fmt_values <- function(x) {
    x <- utils::head(x, 8)
    paste(vapply(x, function(v) if (is.na(v)) "NA" else if (is.numeric(v)) format(signif(v, 5)) else as.character(v), ""),
          collapse = ", ")
  }
  counts_text <- function(x, labels = NULL) {
    tab <- table(x, useNA = "no")
    nm <- names(tab)
    if (!is.null(labels) && nrow(labels)) nm <- ifelse(nm %in% labels$value, paste0(nm, " (", labels$label[match(nm, labels$value)], ")"), nm)
    parts <- paste0(nm, ": ", as.integer(tab))
    if (length(parts) > 12) parts <- c(utils::head(parts, 12), "\u2026")
    paste(c(parts, paste0(L("transform.missing_count"), ": ", sum(is.na(x)))), collapse = " \u00b7 ")
  }
  notify_error <- function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 6)
  name_error <- function(e) {
    taken <- e$data$names
    shiny::showNotification(if (length(taken)) L("transform.names_taken", names = paste(taken, collapse = ", "))
                            else L("variable.name_error"), type = "error", duration = 6)
  }

  # Calcular ------------------------------------------------------------------------------------
  open_compute <- function(edit = NULL) {
    ds <- dataset()
    if (is.null(ds)) return()
    tf$edit <- edit
    v <- if (!is.null(edit)) ds$vars[[edit]]
    shiny::showModal(shiny::modalDialog(
      title = htmltools::tagList(htmltools::tags$i(class = "bi bi-calculator"), " ",
                                 if (is.null(edit)) L("transform.compute_title") else L("transform.compute_edit", var = edit)),
      size = "l", easyClose = FALSE,
      htmltools::tags$div(
        class = "cm-tf",
        htmltools::tags$div(class = "cm-tf-row",
          shiny::textInput("tf_name", L("transform.name"), value = if (is.null(edit)) "" else edit, width = "100%"),
          shiny::textInput("tf_label", L("variable.label"), value = if (is.null(v)) "" else v$label, width = "100%"),
          shiny::selectInput("tf_measure", L("variable.measure"), choices = measure_choices(),
                             selected = if (is.null(v)) "auto" else v$measure, width = "100%")),
        shiny::textAreaInput("tf_formula", L("transform.formula"), rows = 3, width = "100%",
                             value = if (is.null(v)) "" else v$derive$formula,
                             placeholder = "row_mean(ans1, ans2, ans3, min = 2)"),
        htmltools::tags$div(class = "cm-help", L("transform.formula_help")),
        shiny::uiOutput("tf_preview"),
        htmltools::tags$details(class = "cm-tf-section", open = NA,
          htmltools::tags$summary(L("transform.variables")), var_buttons(ds, "tf_formula")),
        htmltools::tags$details(class = "cm-tf-section",
          htmltools::tags$summary(L("transform.functions")), function_buttons("tf_formula"),
          htmltools::tags$div(class = "cm-help", L("transform.functions_help"))),
        htmltools::tags$details(class = "cm-tf-section",
          htmltools::tags$summary(L("transform.scale_title")),
          htmltools::tags$div(class = "cm-tf-row",
            shiny::selectizeInput("tf_items", L("transform.items"), choices = numeric_vars(ds), multiple = TRUE, width = "100%",
                                  options = list(hideSelected = FALSE)),
            shiny::radioButtons("tf_stat", L("transform.scale_stat"), inline = TRUE,
                                choices = stats::setNames(c("mean", "sum"), c(L("transform.mean"), L("transform.sum")))),
            shiny::numericInput("tf_min_valid", L("transform.min_valid"), value = NA, min = 1, step = 1, width = "100%")),
          htmltools::tags$div(class = "cm-help", L("transform.scale_help")),
          shiny::actionButton("tf_scale_write", L("transform.scale_write"), class = "btn-sm btn-outline-secondary"))
      ),
      footer = htmltools::tagList(shiny::modalButton(L("common.cancel")),
                                  shiny::actionButton("tf_compute_ok", L("transform.accept"), class = "btn-primary"))
    ))
  }

  shiny::observeEvent(input$tf_scale_write, {
    items <- input$tf_items
    if (!length(items)) return()
    k <- input$tf_min_valid
    fn <- if (identical(input$tf_stat, "sum")) "row_sum" else "row_mean"
    f <- paste0(fn, "(", paste(vapply(items, r_name, ""), collapse = ", "),
                if (!is.null(k) && !is.na(k)) paste0(", min = ", as.integer(k)), ")")
    shiny::updateTextAreaInput(session, "tf_formula", value = f)
  })

  output$tf_preview <- shiny::renderUI({
    ds <- dataset()
    f <- input$tf_formula
    if (is.null(ds) || is.null(f) || !nzchar(trimws(f))) return(NULL)
    r <- tryCatch(evaluate_formula(ds, f), error = function(e) e)
    if (inherits(r, "error")) return(preview_box(FALSE, conditionMessage(r)))
    preview_box(TRUE, L("transform.preview", values = fmt_values(r), n = sum(!is.na(r)), total = length(r)))
  })

  shiny::observeEvent(input$tf_compute_ok, {
    ds <- dataset()
    shiny::req(ds)
    measure <- if (identical(input$tf_measure, "auto")) NULL else input$tf_measure
    new <- tryCatch(
      if (is.null(tf$edit)) compute_variable(ds, input$tf_name, input$tf_formula, measure = measure, label = input$tf_label)
      else define_derived(ds, tf$edit, list(type = "compute", formula = paste(trimws(input$tf_formula), collapse = " ")),
                          measure = measure, label = input$tf_label),
      comet_bad_name = name_error, comet_bad_formula = notify_error)
    if (!inherits(new, "comet_dataset")) return()
    shiny::removeModal()
    apply_ds(new)
    select(if (is.null(tf$edit)) trimws(input$tf_name) else tf$edit)
  })

  # Transformar ------------------------------------------------------------------------------------
  set_rules <- function(rules) {
    tf$rules <- lapply(seq_along(rules), function(i) { tf$next_rule <- tf$next_rule + 1L
      list(id = tf$next_rule, old = names(rules)[i], new = unname(rules[[i]])) })
    rules_rev(rules_rev() + 1)
  }
  current_rules <- function() {
    old <- vapply(tf$rules, function(r) trimws(input[[paste0("tf_old_", r$id)]] %||% r$old), "")
    new <- vapply(tf$rules, function(r) trimws(input[[paste0("tf_new_", r$id)]] %||% r$new), "")
    keep <- nzchar(old)
    stats::setNames(new[keep], old[keep])
  }
  sync_rules <- function() {
    tf$rules <- lapply(tf$rules, function(r) {
      r$old <- input[[paste0("tf_old_", r$id)]] %||% r$old
      r$new <- input[[paste0("tf_new_", r$id)]] %||% r$new
      r
    })
  }

  # Con una variable de origen, el nombre de la nueva; con varias, un sufijo
  # común (pro1_r, pro2_r...).
  name_or_suffix <- function(source, name_id, suffix_id, suffix) {
    many <- sprintf("input.%s && input.%s.length > 1", source, source)
    htmltools::tags$div(
      shiny::conditionalPanel(sprintf("!(%s)", many), shiny::textInput(name_id, L("transform.name"), width = "100%")),
      shiny::conditionalPanel(many, shiny::textInput(suffix_id, L("transform.suffix"), value = suffix, width = "100%")))
  }
  # Nombre o sufijo, según cuántas variables de origen haya.
  target_args <- function(sources, name_id, suffix_id) {
    if (length(sources) > 1) list(suffix = input[[suffix_id]] %||% "") else list(name = input[[name_id]] %||% "")
  }

  open_transform <- function(kind = "recode", edit = NULL) {
    ds <- dataset()
    if (is.null(ds)) return()
    tf$edit <- edit
    s <- if (!is.null(edit)) ds$vars[[edit]]$derive
    v <- if (!is.null(edit)) ds$vars[[edit]]
    if (!is.null(s)) kind <- s$type
    set_rules(if (identical(kind, "recode") && !is.null(s)) s$rules else stats::setNames(c("", ""), c("", "")))
    all_vars <- setdiff(names(ds$vars), edit)
    nums <- setdiff(numeric_vars(ds), edit)
    otherwise <- if (is.null(s$otherwise)) "copy" else if (s$otherwise %in% c("copy", "NA")) s$otherwise else "value"
    kinds <- stats::setNames(c("recode", "reverse", "cut"),
                             c(L("transform.recode"), L("transform.reverse"), L("transform.cut")))
    if (!is.null(edit)) kinds <- kinds[kinds == kind]
    shiny::showModal(shiny::modalDialog(
      title = htmltools::tagList(htmltools::tags$i(class = "bi bi-arrow-left-right"), " ",
                                 if (is.null(edit)) L("transform.title") else L("transform.edit", var = edit)),
      size = "l", easyClose = FALSE,
      htmltools::tags$div(
        class = "cm-tf",
        shiny::radioButtons("tf_kind", NULL, choices = kinds, selected = kind, inline = TRUE),
        # Recodificar
        shiny::conditionalPanel(
          "input.tf_kind == 'recode'",
          htmltools::tags$div(class = "cm-tf-row",
            shiny::selectizeInput("tf_source", L("transform.sources"), choices = all_vars, multiple = is.null(edit),
                                  selected = s$source %||% character(0), width = "100%", options = list(hideSelected = FALSE))),
          htmltools::tags$label(class = "control-label", L("transform.rules")),
          shiny::uiOutput("tf_rules"),
          shiny::actionButton("tf_add_rule", htmltools::tagList(htmltools::tags$i(class = "bi bi-plus-lg"), " ", L("transform.add_rule")),
                              class = "btn-sm btn-outline-secondary"),
          htmltools::tags$div(class = "cm-help", L("transform.rules_help")),
          htmltools::tags$div(class = "cm-tf-row",
            shiny::radioButtons("tf_otherwise", L("transform.otherwise"), selected = otherwise,
                                choices = stats::setNames(c("copy", "NA", "value"),
                                                          c(L("transform.otherwise_copy"), L("transform.otherwise_na"), L("transform.otherwise_value")))),
            shiny::conditionalPanel("input.tf_otherwise == 'value'",
              shiny::textInput("tf_otherwise_value", L("transform.new_value"),
                               value = if (identical(otherwise, "value")) s$otherwise else ""))),
          if (is.null(edit)) shiny::radioButtons("tf_dest", L("transform.destination"), inline = TRUE,
            choices = stats::setNames(c("new", "same"), c(L("transform.dest_new"), L("transform.dest_same")))),
          shiny::conditionalPanel("input.tf_dest != 'same'",
            htmltools::tags$div(class = "cm-tf-row",
              if (is.null(edit)) name_or_suffix("tf_source", "tf_recode_name", "tf_recode_suffix", "_r"),
              shiny::selectInput("tf_recode_measure", L("variable.measure"), choices = measure_choices(),
                                 selected = if (is.null(v)) "auto" else v$measure, width = "100%"))),
          shiny::uiOutput("tf_recode_preview")
        ),
        # Invertir ítems
        shiny::conditionalPanel(
          "input.tf_kind == 'reverse'",
          shiny::selectizeInput("tf_rev_items", L("transform.items"), choices = nums, multiple = is.null(edit),
                                selected = s$source %||% character(0), width = "100%", options = list(hideSelected = FALSE)),
          htmltools::tags$div(class = "cm-tf-row",
            shiny::numericInput("tf_rev_min", L("transform.scale_min"), value = s$min %||% NA, width = "100%"),
            shiny::numericInput("tf_rev_max", L("transform.scale_max"), value = s$max %||% NA, width = "100%")),
          htmltools::tags$div(class = "cm-help", L("transform.reverse_help")),
          if (is.null(edit)) htmltools::tagList(
            shiny::radioButtons("tf_rev_dest", L("transform.destination"), inline = TRUE,
              choices = stats::setNames(c("new", "same"), c(L("transform.dest_new_items"), L("transform.dest_same_items")))),
            shiny::conditionalPanel("input.tf_rev_dest != 'same'",
              shiny::textInput("tf_rev_suffix", L("transform.suffix"), value = "_inv"))),
          shiny::uiOutput("tf_reverse_preview")
        ),
        # Agrupar en intervalos
        shiny::conditionalPanel(
          "input.tf_kind == 'cut'",
          htmltools::tags$div(class = "cm-tf-row",
            shiny::selectizeInput("tf_cut_source", L("transform.sources"), choices = nums, multiple = is.null(edit),
                                  selected = s$source %||% character(0), width = "100%", options = list(hideSelected = FALSE)),
            if (is.null(edit)) name_or_suffix("tf_cut_source", "tf_cut_name", "tf_cut_suffix", "_g")),
          shiny::radioButtons("tf_cut_method", L("transform.cut_method"), inline = TRUE,
                              selected = if (!is.null(s$groups)) "groups" else "breaks",
                              choices = stats::setNames(c("breaks", "groups"), c(L("transform.cut_breaks"), L("transform.cut_groups")))),
          shiny::conditionalPanel("input.tf_cut_method == 'breaks'",
            shiny::textInput("tf_breaks", L("transform.breaks"), value = if (!is.null(s$breaks)) paste(s$breaks, collapse = "; ") else "",
                             placeholder = "10; 20")),
          shiny::conditionalPanel("input.tf_cut_method == 'groups'",
            shiny::numericInput("tf_groups", L("transform.groups"), value = s$groups %||% 3, min = 2, step = 1)),
          htmltools::tags$div(class = "cm-help", L("transform.cut_help")),
          shiny::uiOutput("tf_cut_preview")
        )
      ),
      footer = htmltools::tagList(shiny::modalButton(L("common.cancel")),
                                  shiny::actionButton("tf_transform_ok", L("transform.accept"), class = "btn-primary"))
    ))
  }

  output$tf_rules <- shiny::renderUI({
    rules_rev()
    htmltools::tags$table(
      class = "cm-tf-rules",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(L("transform.old_value")), htmltools::tags$th(),
                                               htmltools::tags$th(L("transform.new_value")), htmltools::tags$th())),
      htmltools::tags$tbody(lapply(tf$rules, function(r) htmltools::tags$tr(
        htmltools::tags$td(shiny::textInput(paste0("tf_old_", r$id), NULL, value = r$old, placeholder = "1:3")),
        htmltools::tags$td(class = "cm-tf-arrow", "\u2192"),
        htmltools::tags$td(shiny::textInput(paste0("tf_new_", r$id), NULL, value = r$new)),
        htmltools::tags$td(htmltools::tags$button(type = "button", class = "cm-mini cm-tf-remove-rule", `data-rule` = r$id,
                                                  title = L("variable.remove"), htmltools::tags$i(class = "bi bi-x-lg")))
      )))
    )
  })
  shiny::observeEvent(input$tf_add_rule, {
    sync_rules()
    tf$next_rule <- tf$next_rule + 1L
    tf$rules[[length(tf$rules) + 1]] <- list(id = tf$next_rule, old = "", new = "")
    rules_rev(rules_rev() + 1)
  })
  shiny::observeEvent(input$tf_remove_rule, {
    sync_rules()
    id <- as.integer(input$tf_remove_rule$id)
    tf$rules <- Filter(function(r) r$id != id, tf$rules)
    rules_rev(rules_rev() + 1)
  })

  otherwise_value <- function() switch(input$tf_otherwise %||% "copy", value = input$tf_otherwise_value %||% "", input$tf_otherwise %||% "copy")

  output$tf_recode_preview <- shiny::renderUI({
    ds <- dataset()
    rules_rev()
    src <- input$tf_source
    if (is.null(ds) || !length(src) || !all(src %in% names(ds$vars))) return(NULL)
    # Dependencias de las reglas (los cuadros de cada fila).
    for (r in tf$rules) { input[[paste0("tf_old_", r$id)]]; input[[paste0("tf_new_", r$id)]] }
    rules <- current_rules()
    r <- tryCatch(recode_values(ds, src[1], rules, otherwise_value()), error = function(e) e)
    if (inherits(r, "error")) return(preview_box(FALSE, conditionMessage(r)))
    preview_box(TRUE, paste0(L("transform.result"), if (length(src) > 1) paste0(" (", src[1], ")"), ": ", counts_text(r)))
  })

  shiny::observeEvent(input$tf_rev_items, {
    ds <- dataset()
    items <- input$tf_rev_items
    if (is.null(ds) || !length(items) || !is.null(tf$edit)) return()
    r <- items_range(ds, items)
    shiny::updateNumericInput(session, "tf_rev_min", value = r[1])
    shiny::updateNumericInput(session, "tf_rev_max", value = r[2])
  })
  output$tf_reverse_preview <- shiny::renderUI({
    lo <- input$tf_rev_min; hi <- input$tf_rev_max
    if (is.null(lo) || is.null(hi) || is.na(lo) || is.na(hi)) return(NULL)
    if (lo >= hi) return(preview_box(FALSE, L("transform.range_error")))
    vals <- if (hi - lo <= 10 && lo == round(lo) && hi == round(hi)) seq(lo, hi) else c(lo, hi)
    preview_box(TRUE, paste(paste0(vals, " \u2192 ", lo + hi - vals), collapse = " \u00b7 "))
  })

  cut_args <- function() {
    if (identical(input$tf_cut_method, "groups")) list(groups = input$tf_groups)
    else {
      b <- parse_numbers(strsplit(input$tf_breaks %||% "", "[;[:space:]]+")[[1]])
      list(breaks = b[!is.na(b)])
    }
  }
  output$tf_cut_preview <- shiny::renderUI({
    ds <- dataset()
    src <- input$tf_cut_source
    if (is.null(ds) || !length(src) || !all(src %in% names(ds$vars))) return(NULL)
    a <- cut_args()
    if (!is.null(a$breaks) && !length(a$breaks)) return(NULL)
    r <- tryCatch(cut_values(ds, src[1], a$breaks, a$groups, lang = shiny::isolate(lang())), error = function(e) e)
    if (inherits(r, "error")) return(preview_box(FALSE, conditionMessage(r)))
    preview_box(TRUE, paste0(L("transform.result"), if (length(src) > 1) paste0(" (", src[1], ")"), ": ",
                             counts_text(r$values, r$labels)))
  })

  shiny::observeEvent(input$tf_transform_ok, {
    ds <- dataset()
    shiny::req(ds)
    kind <- input$tf_kind
    edit <- tf$edit
    lang <- lang()
    new <- tryCatch(switch(kind,
      recode = {
        rules <- current_rules()
        if (!length(rules)) bad_formula(L("transform.no_rules"))
        measure <- if (identical(input$tf_recode_measure, "auto")) NULL else input$tf_recode_measure
        if (!is.null(edit)) {
          define_derived(ds, edit, list(type = "recode", source = input$tf_source, rules = rules, otherwise = otherwise_value()),
                         measure = measure)
        } else if (identical(input$tf_dest, "same")) {
          recode_variable(ds, input$tf_source, rules, otherwise_value())
        } else {
          do.call(recode_variable, c(list(ds = ds, variable = input$tf_source, rules = rules, otherwise = otherwise_value(),
                                          measure = measure), target_args(input$tf_source, "tf_recode_name", "tf_recode_suffix")))
        }
      },
      reverse = {
        items <- input$tf_rev_items
        if (!length(items)) bad_formula(L("transform.no_items"))
        if (!is.null(edit)) {
          lo <- input$tf_rev_min; hi <- input$tf_rev_max
          if (is.na(lo) || is.na(hi) || lo >= hi) bad_formula(L("transform.range_error"))
          define_derived(ds, edit, list(type = "reverse", source = items[1], min = lo, max = hi))
        } else {
          reverse_items(ds, items, min = input$tf_rev_min, max = input$tf_rev_max,
                        suffix = input$tf_rev_suffix %||% "_inv", replace = identical(input$tf_rev_dest, "same"))
        }
      },
      cut = {
        a <- cut_args()
        if (!is.null(edit)) {
          define_derived(ds, edit, c(list(type = "cut", source = input$tf_cut_source), a, list(lang = lang)), measure = "ordinal")
        } else {
          do.call(cut_variable, c(list(ds = ds, variable = input$tf_cut_source, lang = lang), a,
                                  target_args(input$tf_cut_source, "tf_cut_name", "tf_cut_suffix")))
        }
      }),
      comet_bad_name = name_error, comet_bad_formula = notify_error, comet_no_variable = notify_error)
    if (!inherits(new, "comet_dataset")) return()
    shiny::removeModal()
    added <- setdiff(names(new$vars), names(ds$vars))
    apply_ds(new)
    if (!is.null(edit)) select(edit) else if (length(added)) select(added[1])
  })

  # Filtrar ---------------------------------------------------------------------------------------
  # Filas del filtro: list(id, conn, var, op, value).
  frows_rev <- shiny::reactiveVal(0)
  tf$frows <- list()
  new_frow <- function(r = list()) {
    tf$next_rule <- tf$next_rule + 1L
    list(id = tf$next_rule, conn = r$conn %||% "and", var = r$var %||% "", op = r$op %||% "==", value = r$value %||% "")
  }
  sync_frows <- function() {
    tf$frows <- lapply(tf$frows, function(r) {
      for (f in c("conn", "var", "op", "value")) {
        x <- input[[paste0("tf_f", f, "_", r$id)]]
        if (!is.null(x)) r[[f]] <- x
      }
      r
    })
  }
  current_frows <- function() {
    sync_frows()
    lapply(tf$frows, function(r) r[c("conn", "var", "op", "value")])
  }
  filter_ops <- function() stats::setNames(c("==", "!=", ">", ">=", "<", "<=", "in", "na", "not_na"),
    vapply(c("eq", "ne", "gt", "ge", "lt", "le", "in", "na", "not_na"), function(k) L(paste0("filter.op_", k)), ""))
  # Etiquetas de valores de cada variable, para la ayuda bajo cada fila.
  value_hints <- function(ds) {
    h <- lapply(ds$vars, function(v) if (nrow(v$values)) paste(paste(v$values$value, "=", v$values$label), collapse = " \u00b7 ") else "")
    jsonlite::toJSON(h[nzchar(unlist(h))], auto_unbox = TRUE)
  }

  open_filter <- function() {
    ds <- dataset()
    if (is.null(ds)) return()
    f <- ds$filter
    ops <- list("==" = " == ", "!=" = " != ", ">" = " > ", ">=" = " >= ", "<" = " < ", "<=" = " <= ",
                "&" = " & ", "|" = " | ", "!" = "!", "%in% c( )" = " %in% c(", "is.na( )" = "is.na(", "( )" = "(")
    mode <- if (!is.null(f) && is.null(f$rows)) "text" else "builder"
    tf$frows <- if (!is.null(f$rows)) lapply(f$rows, new_frow) else list(new_frow())
    frows_rev(frows_rev() + 1)
    shiny::showModal(shiny::modalDialog(
      title = htmltools::tagList(htmltools::tags$i(class = "bi bi-funnel"), " ", L("filter.title")),
      size = "l", easyClose = FALSE,
      htmltools::tags$div(
        class = "cm-tf", `data-hints` = value_hints(ds),
        shiny::radioButtons("tf_filter_mode", NULL, inline = TRUE, selected = mode,
                            choices = stats::setNames(c("builder", "text"), c(L("filter.mode_builder"), L("filter.mode_text")))),
        shiny::conditionalPanel("input.tf_filter_mode == 'builder'",
          shiny::uiOutput("tf_frows"),
          shiny::actionButton("tf_add_frow", htmltools::tagList(htmltools::tags$i(class = "bi bi-plus-lg"), " ", L("filter.add_row")),
                              class = "btn-sm btn-outline-secondary"),
          htmltools::tags$div(class = "cm-help", L("filter.builder_help"))),
        shiny::conditionalPanel("input.tf_filter_mode == 'text'",
          shiny::textAreaInput("tf_condition", L("filter.condition"), rows = 2, width = "100%",
                               value = if (is.null(f)) "" else f$condition, placeholder = "edad >= 18 & sexo == 1"),
          htmltools::tags$div(class = "cm-help", L("filter.help")),
          htmltools::tags$details(class = "cm-tf-section", open = NA,
            htmltools::tags$summary(L("transform.variables")), var_buttons(ds, "tf_condition")),
          htmltools::tags$details(class = "cm-tf-section", open = NA,
            htmltools::tags$summary(L("filter.operators")), insert_buttons("tf_condition", ops))),
        shiny::uiOutput("tf_filter_preview"),
        shiny::checkboxInput("tf_filter_active", L("filter.active"), value = is.null(f) || isTRUE(f$active))
      ),
      footer = htmltools::tagList(
        if (!is.null(f)) shiny::actionButton("tf_filter_remove", L("filter.remove"), class = "btn-outline-danger me-auto"),
        shiny::modalButton(L("common.cancel")),
        shiny::actionButton("tf_filter_ok", L("filter.apply"), class = "btn-primary"))
    ))
  }
  output$tf_frows <- shiny::renderUI({
    frows_rev()
    ds <- shiny::isolate(dataset())
    if (is.null(ds)) return(NULL)
    vars <- c(stats::setNames("", L("filter.choose_var")), stats::setNames(names(ds$vars), names(ds$vars)))
    conns <- stats::setNames(c("and", "or", "not"), c("AND", "OR", "NOT"))
    htmltools::tags$div(class = "cm-frows", lapply(seq_along(tf$frows), function(i) {
      r <- tf$frows[[i]]
      id <- function(f) paste0("tf_f", f, "_", r$id)
      sel <- function(f, choices, value, cls) htmltools::tags$select(
        id = id(f), class = paste("form-select form-select-sm", cls),
        lapply(seq_along(choices), function(j) htmltools::tags$option(value = choices[[j]], selected = if (identical(choices[[j]], value)) NA,
                                                                       names(choices)[j])))
      htmltools::tags$div(
        class = "cm-frow", `data-row` = r$id,
        if (i == 1) htmltools::tags$span(class = "cm-frow-conn cm-frow-first", "") else sel("conn", conns, r$conn, "cm-frow-conn"),
        sel("var", vars, r$var, "cm-frow-var"),
        sel("op", filter_ops(), r$op, "cm-frow-op"),
        htmltools::tags$input(id = id("value"), type = "text", class = "form-control form-control-sm cm-frow-value",
                              value = r$value, placeholder = L("filter.value")),
        htmltools::tags$button(type = "button", class = "cm-mini cm-frow-remove", `data-row` = r$id, title = L("variable.remove"),
                               htmltools::tags$i(class = "bi bi-x-lg")),
        htmltools::tags$div(class = "cm-frow-hint", `data-row` = r$id)
      )
    }))
  })
  shiny::observeEvent(input$tf_add_frow, {
    sync_frows()
    tf$frows[[length(tf$frows) + 1]] <- new_frow()
    frows_rev(frows_rev() + 1)
  })
  shiny::observeEvent(input$tf_remove_frow, {
    sync_frows()
    id <- as.integer(input$tf_remove_frow$id)
    tf$frows <- Filter(function(r) r$id != id, tf$frows)
    if (!length(tf$frows)) tf$frows <- list(new_frow())
    frows_rev(frows_rev() + 1)
  })
  # Condición de la ventana: la de las filas o la escrita.
  filter_input <- function(ds) {
    if (identical(input$tf_filter_mode, "text")) list(condition = input$tf_condition)
    else list(rows = current_frows())
  }
  output$tf_filter_preview <- shiny::renderUI({
    ds <- dataset()
    frows_rev()
    for (r in tf$frows) for (f in c("conn", "var", "op", "value")) input[[paste0("tf_f", f, "_", r$id)]]
    input$tf_condition; input$tf_filter_mode
    if (is.null(ds)) return(NULL)
    a <- filter_input(ds)
    if (!is.null(a$rows) && !any(vapply(a$rows, function(r) nzchar(r$var %||% ""), TRUE))) return(NULL)
    if (is.null(a$rows) && (is.null(a$condition) || !nzchar(trimws(a$condition)))) return(NULL)
    f <- tryCatch(do.call(set_filter, c(list(ds = ds), a)), error = function(e) e)
    if (inherits(f, "error")) return(preview_box(FALSE, conditionMessage(f)))
    r <- tryCatch(filter_rows(f), error = function(e) e)
    if (inherits(r, "error")) return(preview_box(FALSE, conditionMessage(r)))
    htmltools::tagList(
      if (!is.null(a$rows)) htmltools::tags$div(class = "cm-filter-code", htmltools::tags$code(f$filter$condition)),
      preview_box(TRUE, L("filter.preview", n = sum(r), total = length(r))))
  })
  shiny::observeEvent(input$tf_filter_ok, {
    ds <- dataset()
    shiny::req(ds)
    new <- tryCatch(do.call(set_filter, c(list(ds = ds, active = isTRUE(input$tf_filter_active)), filter_input(ds))),
                    comet_bad_formula = notify_error, comet_no_variable = notify_error)
    if (!inherits(new, "comet_dataset")) return()
    shiny::removeModal()
    apply_ds(new)
  })
  shiny::observeEvent(input$tf_filter_remove, {
    ds <- dataset()
    shiny::req(ds)
    shiny::removeModal()
    apply_ds(set_filter(ds, NULL))
  })

  list(
    state = tf,
    compute = function(edit = NULL) open_compute(edit),
    transform = function(kind = "recode", edit = NULL) open_transform(kind, edit),
    filter = open_filter,
    edit = function(var) {
      ds <- dataset()
      s <- ds$vars[[var]]$derive
      if (is.null(s)) return()
      if (identical(s$type, "compute")) open_compute(var) else open_transform(s$type, var)
    }
  )
}

# Descripción de una variable derivada para el editor de variables.
derive_description <- function(ds, var, lang) {
  s <- ds$vars[[var]]$derive
  switch(s$type,
    compute = s$formula,
    recode = paste0(tr("transform.recode", lang), " ", s$source, ": ",
                    paste(paste0(names(s$rules), " \u2192 ", ifelse(nzchar(s$rules), s$rules, "NA")), collapse = "; "),
                    "; ", tr("transform.otherwise", lang), ": ",
                    switch(s$otherwise, copy = tr("transform.otherwise_copy", lang), "NA" = tr("transform.otherwise_na", lang), s$otherwise)),
    reverse = paste0(s$min + s$max, " - ", r_name(s$source)),
    cut = paste0(tr("transform.cut", lang), " ", s$source, ": ",
                 if (!is.null(s$groups)) paste(s$groups, tr("transform.groups", lang)) else paste(s$breaks, collapse = "; "))
  )
}
