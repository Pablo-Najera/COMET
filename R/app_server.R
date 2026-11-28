# Servidor de la aplicación ----------------------------------------------------
#
# Estado:
#   dataset()   conjunto de datos activo (comet_dataset) o NULL
#   settings()  idioma, decimales y otras preferencias
#   ids()       identificadores de los análisis abiertos, en orden
#   active()    análisis cuyas opciones se muestran
#   st$inst     definición y opciones de cada análisis abierto
#   st$res      resultado de cada análisis (un reactiveVal por análisis)

app_server <- function(input, output, session, initial = NULL, lang = "es") {
  settings <- shiny::reactiveVal(utils::modifyList(default_settings(), list(lang = lang, show_syntax = FALSE)))
  dataset <- shiny::reactiveVal(initial)
  ids <- shiny::reactiveVal(character(0))
  active <- shiny::reactiveVal(NULL)
  st <- new.env(parent = emptyenv())
  st$inst <- list(); st$res <- list(); st$observers <- list(); st$counter <- 0L
  st$pending <- NULL

  L <- function(key, ...) tr(key, settings()$lang, ...)

  # Ejecución de análisis ----------------------------------------------------
  compute <- function(id) {
    inst <- st$inst[[id]]
    s <- shiny::isolate(settings())
    ds <- shiny::isolate(dataset())
    res <- if (is.null(ds)) {
      results(note(tr("results.no_data", s$lang)))
    } else {
      run_analysis(inst$analysis, ds, inst$options, lang = s$lang, settings = s)
    }
    st$res[[id]](res)
  }
  rerun_all <- function() for (id in shiny::isolate(ids())) compute(id)

  add_analysis <- function(analysis_id) {
    st$counter <- st$counter + 1L
    id <- paste0("a", st$counter)
    a <- get_analysis(analysis_id)
    st$inst[[id]] <- list(id = id, analysis = analysis_id, options = default_options(a))
    st$res[[id]] <- shiny::reactiveVal(NULL)
    local({
      iid <- id
      output[[paste0("res_", iid)]] <- shiny::renderUI({
        r <- st$res[[iid]]()
        shiny::req(r)
        s <- settings()
        syntax <- if (isTRUE(s$show_syntax) && !is.null(r$options)) {
          ds <- shiny::isolate(dataset())
          code <- paste(c(if (!is.null(ds)) dataset_code(ds),
                          analysis_syntax(st$inst[[iid]]$analysis, r$options)), collapse = "\n")
          htmltools::tags$div(
            class = "cm-syntax",
            htmltools::tags$div(class = "cm-syntax-head", tr("analysis.syntax", s$lang),
                                htmltools::tags$button(class = "cm-copy", type = "button",
                                                       `data-done` = tr("analysis.copied", s$lang),
                                                       tr("analysis.copy", s$lang))),
            htmltools::tags$pre(htmltools::HTML(paste0("<code>", htmltools::htmlEscape(code), "</code>")))
          )
        }
        htmltools::tagList(syntax, render_results(r, s))
      })
    })
    compute(id)
    ids(c(ids(), id))
    active(id)
    shiny::updateTabsetPanel(session, "view", "analyses")
  }

  remove_analysis <- function(id) {
    if (!id %in% ids()) return()
    st$inst[[id]] <- NULL; st$res[[id]] <- NULL
    ids(setdiff(ids(), id))
    if (identical(active(), id)) active(if (length(ids())) utils::tail(ids(), 1) else NULL)
  }

  # Datos ---------------------------------------------------------------------
  load_dataset <- function(ds) {
    for (id in ids()) remove_analysis(id)
    dataset(ds)
    shiny::showNotification(L("data.loaded", name = ds$name, n = nrow(ds$data), nvars = ncol(ds$data)),
                            type = "message", duration = 4)
  }
  request_dataset <- function(ds) {
    if (length(ids())) {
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
  shiny::observeEvent(input$load_example, request_dataset(example_dataset()))

  shiny::observeEvent(input$set_measure, {
    ds <- dataset(); req_var <- input$set_measure$var; m <- input$set_measure$measure
    shiny::req(ds, req_var %in% names(ds$data), m %in% measure_types())
    new <- tryCatch(set_measure(ds, req_var, m), comet_not_numeric = function(e) NULL)
    if (is.null(new)) {
      shiny::showNotification(L("data.measure_error", var = req_var), type = "error")
      dataset(NULL); dataset(ds)  # vuelve a dibujar el selector con el valor anterior
      return()
    }
    dataset(new)
    # Las opciones pueden contener variables que ya no son del tipo admitido.
    for (id in ids()) {
      a <- get_analysis(st$inst[[id]]$analysis)
      st$inst[[id]]$options <- resolve_options(a, st$inst[[id]]$options, new)
    }
    rerun_all()
  })

  # Análisis: alta, selección y opciones --------------------------------------
  shiny::observeEvent(input$new_analysis, add_analysis(input$new_analysis))
  shiny::observeEvent(input$select_instance, {
    if (input$select_instance %in% ids()) active(input$select_instance)
  })
  shiny::observeEvent(input$remove_instance, remove_analysis(input$remove_instance))
  shiny::observeEvent(input$view_switch, shiny::updateTabsetPanel(session, "view", input$view_switch))

  shiny::observe({
    session$sendCustomMessage("comet-active", list(id = active(), view = input$view))
  })

  # Un observador por opción del análisis activo. Se crean al cambiar de
  # análisis activo y se destruyen al cambiar otra vez.
  shiny::observeEvent(list(active(), dataset(), settings()$lang), ignoreNULL = FALSE, {
    for (o in st$observers) o$destroy()
    st$observers <- list()
    id <- active()
    if (is.null(id) || is.null(st$inst[[id]])) return()
    a <- get_analysis(st$inst[[id]]$analysis)
    for (option in flatten_options(a$options)) local({
      opt <- option
      oid <- opt$id
      iid <- option_input_id(id, oid)
      st$observers[[length(st$observers) + 1]] <- shiny::observeEvent(
        input[[iid]], ignoreInit = TRUE, ignoreNULL = FALSE, {
          if (is.null(st$inst[[id]])) return()
          value <- input[[iid]]
          if (opt$type == "variables" && is.null(value)) value <- character(0)
          if (opt$type == "variables") value <- value[nzchar(value)]
          current <- st$inst[[id]]$options
          updated <- current
          updated[[oid]] <- value
          updated <- resolve_options(a, updated, dataset())
          if (!identical(updated, current)) {
            st$inst[[id]]$options <- updated
            compute(id)
          }
        }
      )
    })
  })

  shiny::observeEvent(settings()$lang, ignoreInit = TRUE, rerun_all())

  # Ajustes -------------------------------------------------------------------
  shiny::observeEvent(input$open_settings, {
    s <- settings()
    shiny::showModal(shiny::modalDialog(
      title = L("settings.title"), easyClose = TRUE,
      shiny::radioButtons("set_lang", L("settings.language"),
                          choiceNames = c("Espa\u00f1ol", "English"), choiceValues = c("es", "en"),
                          selected = s$lang, inline = TRUE),
      shiny::numericInput("set_decimals", L("settings.decimals"), s$decimals, min = 0, max = 6, step = 1),
      shiny::numericInput("set_p_decimals", L("settings.p_decimals"), s$p_decimals, min = 2, max = 6, step = 1),
      shiny::checkboxInput("set_syntax", L("settings.show_syntax"), isTRUE(s$show_syntax)),
      footer = htmltools::tagList(
        shiny::modalButton(L("common.cancel")),
        shiny::actionButton("apply_settings", L("settings.apply"), class = "btn-primary")
      )
    ))
  })
  shiny::observeEvent(input$apply_settings, {
    clamp <- function(x, lo, hi, def) { x <- suppressWarnings(as.integer(x)); if (is.na(x)) def else min(max(x, lo), hi) }
    s <- settings()
    settings(utils::modifyList(s, list(
      lang = if (input$set_lang %in% comet_languages()) input$set_lang else s$lang,
      decimals = clamp(input$set_decimals, 0, 6, s$decimals),
      p_decimals = clamp(input$set_p_decimals, 2, 6, s$p_decimals),
      show_syntax = isTRUE(input$set_syntax)
    )))
    shiny::removeModal()
  })

  # Salidas -------------------------------------------------------------------
  output$subtitle <- shiny::renderUI(L("app.subtitle"))

  output$header_tabs <- shiny::renderUI({
    view <- if (is.null(input$view)) "data" else input$view
    lapply(c("data", "analyses"), function(v) {
      htmltools::tags$button(
        type = "button", class = paste("cm-tab", if (view == v) "is-active"),
        `data-view` = v, L(paste0("tabs.", v))
      )
    })
  })

  output$header_actions <- shiny::renderUI({
    shiny::actionButton("open_settings", L("toolbar.settings"), icon = NULL, class = "cm-btn cm-btn-ghost")
  })

  output$data_toolbar <- shiny::renderUI({
    soon <- function(key) htmltools::tags$button(type = "button", class = "cm-btn", disabled = NA,
                                                 title = L("toolbar.soon"), L(key))
    htmltools::tagList(
      htmltools::tags$div(
        class = "cm-file",
        shiny::fileInput("file", NULL, accept = paste0(".", supported_extensions()),
                         buttonLabel = L("toolbar.open"), placeholder = L("toolbar.open_placeholder"))
      ),
      shiny::actionButton("load_example", L("toolbar.example"), class = "cm-btn"),
      htmltools::tags$span(class = "cm-sep"),
      soon("toolbar.compute"), soon("toolbar.recode"), soon("toolbar.filter")
    )
  })

  output$analysis_toolbar <- shiny::renderUI({
    lang <- settings()$lang
    all <- list_analyses()
    groups <- unique(c(menu_groups(), vapply(all, `[[`, "", "menu")))
    lapply(groups, function(g) {
      members <- Filter(function(a) a$menu == g, all)
      title <- if (g %in% menu_groups()) tr(paste0("menu.", g), lang)
        else localize(members[[1]]$menu_title %||% g, lang)
      htmltools::tags$div(
        class = "dropdown cm-menu",
        htmltools::tags$button(
          type = "button", class = "cm-btn dropdown-toggle", `data-bs-toggle` = "dropdown",
          `aria-expanded` = "false", title
        ),
        htmltools::tags$ul(
          class = "dropdown-menu",
          if (length(members)) lapply(members, function(a) htmltools::tags$li(
            htmltools::tags$button(type = "button", class = "dropdown-item cm-new-analysis",
                                   `data-analysis` = a$id, localize(a$title, lang))
          )) else htmltools::tags$li(htmltools::tags$span(class = "dropdown-item disabled", tr("menu.empty", lang)))
        )
      )
    })
  })

  output$data_grid <- shiny::renderUI({
    ds <- dataset()
    if (is.null(ds)) {
      return(htmltools::tags$div(
        class = "cm-welcome",
        htmltools::tags$img(src = "comet-www/favicon.png", alt = ""),
        htmltools::tags$h2(L("app.welcome_title")),
        htmltools::tags$p(L("app.welcome_text"))
      ))
    }
    htmltools::tagList(
      htmltools::tags$div(class = "cm-data-title", htmltools::tags$strong(ds$name),
                          htmltools::tags$span(L("data.cases", n = nrow(ds$data)))),
      DT::DTOutput("data_table")
    )
  })

  output$data_table <- DT::renderDT({
    ds <- dataset()
    shiny::req(ds)
    lang <- settings()$lang
    DT::datatable(
      ds$data, rownames = TRUE, selection = "none", class = "compact cell-border",
      options = list(
        pageLength = 50, lengthChange = FALSE, scrollX = TRUE, searching = FALSE, ordering = FALSE,
        language = if (lang == "es") list(
          info = "Casos _START_ a _END_ de _TOTAL_",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        ) else list()
      )
    )
  }, server = TRUE)

  output$variables_panel <- shiny::renderUI({
    ds <- dataset()
    lang <- settings()$lang
    if (is.null(ds)) return(htmltools::tags$p(class = "cm-muted", tr("data.no_data", lang)))
    htmltools::tagList(
      htmltools::tags$h2(tr("data.variables_title", lang)),
      htmltools::tags$table(
        class = "cm-var-table",
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th(tr("data.variable", lang)), htmltools::tags$th(tr("data.measure", lang))
        )),
        htmltools::tags$tbody(lapply(seq_len(nrow(ds$variables)), function(i) {
          v <- ds$variables[i, ]
          htmltools::tags$tr(
            htmltools::tags$td(
              htmltools::tags$span(class = paste0("cm-measure cm-measure-", v$measure)),
              htmltools::tags$span(class = "cm-var-name", title = v$label, v$name)
            ),
            htmltools::tags$td(htmltools::tags$select(
              class = "form-select form-select-sm cm-measure-select", `data-var` = v$name,
              lapply(measure_types(), function(m) htmltools::tags$option(
                value = m, selected = if (m == v$measure) NA else NULL, tr(paste0("measures.", m), lang)
              ))
            ))
          )
        }))
      )
    )
  })

  output$options_panel <- shiny::renderUI({
    id <- active()
    lang <- settings()$lang
    ds <- dataset()
    if (is.null(id) || is.null(st$inst[[id]])) {
      return(htmltools::tags$p(class = "cm-muted cm-options-empty", tr("analysis.no_active", lang)))
    }
    inst <- st$inst[[id]]
    a <- get_analysis(inst$analysis)
    htmltools::tagList(
      htmltools::tags$div(class = "cm-options-title", htmltools::tags$span(tr("analysis.options", lang)),
                          htmltools::tags$h2(localize(a$title, lang))),
      lapply(a$options, build_option_ui, instance = id, values = inst$options, dataset = ds, lang = lang)
    )
  })

  output$results_panel <- shiny::renderUI({
    lang <- settings()$lang
    current <- ids()
    if (!length(current)) return(htmltools::tags$div(class = "cm-results-empty", tr("results.empty", lang)))
    lapply(current, function(id) {
      a <- get_analysis(st$inst[[id]]$analysis)
      htmltools::tags$article(
        class = paste("cm-result", if (identical(shiny::isolate(active()), id)) "is-active"),
        `data-id` = id,
        htmltools::tags$header(
          htmltools::tags$h2(localize(a$title, lang)),
          htmltools::tags$button(type = "button", class = "cm-remove", `data-id` = id,
                                 title = tr("analysis.remove", lang), `aria-label` = tr("analysis.remove", lang),
                                 htmltools::HTML("&times;"))
        ),
        shiny::uiOutput(paste0("res_", id))
      )
    })
  })
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Código de R para cargar los datos, para la sintaxis que se muestra.
dataset_code <- function(ds) {
  if (identical(ds$name, "ejemplo") && is.null(ds$source)) return("datos <- comet::example_dataset()")
  file <- if (is.null(ds$source)) paste0(ds$name, ".csv") else ds$source
  paste0("datos <- comet::read_data(\"", file, "\")")
}
