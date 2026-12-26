# Preferencias -----------------------------------------------------------------
#
# Panel lateral de la rueda dentada. Lo usan las dos ventanas, COMET y QUALIA:
# `settings` es la función reactiva con los ajustes y `set` los cambia. En
# QUALIA, `set` los envía a la ventana de COMET, que los aplica y los recuerda.
# Devuelve la función que vuelve a dibujar el panel.

settings_server <- function(input, output, session, settings, set, L, ui_lang) {
  # Preferencias: opciones generales del programa, en un panel lateral que se
  # abre con la rueda dentada de la barra superior. (Las opciones de cada
  # análisis están en el panel de opciones; véase el glosario del manual.)
  # Se dibuja de nuevo solo al cambiar el idioma del programa o al leer los
  # ajustes recordados (drawer_rev): los demás cambios ya están en los propios
  # controles, y redibujar el panel lo devolvería arriba.
  drawer_rev <- shiny::reactiveVal(0)
  output$drawer_panel <- shiny::renderUI({
    ui_lang(); drawer_rev()
    s <- shiny::isolate(settings())
    heading <- function(icon, key) htmltools::tags$h6(class = "cm-settings-heading", cm_icon(icon), " ", L(key))
    htmltools::tagList(
      htmltools::tags$div(class = "offcanvas-header",
        htmltools::tags$h5(class = "offcanvas-title", id = "cm-drawer-title", cm_icon("gear-six"), " ", L("settings.title")),
        htmltools::tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "offcanvas", `aria-label` = L("settings.close"))),
      htmltools::tags$div(class = "offcanvas-body",
        heading("translate", "settings.group_language"),
        htmltools::tags$div(class = "cm-settings-grid",
          shiny::radioButtons("set_lang", L("settings.language"),
                              choiceNames = c("Espa\u00f1ol", "English"), choiceValues = c("es", "en"),
                              selected = s$lang, inline = TRUE),
          shiny::radioButtons("set_results_lang", L("settings.results_language"),
                              choiceNames = c("Espa\u00f1ol", "English"), choiceValues = c("es", "en"),
                              selected = if (is.null(s$results_lang)) s$lang else s$results_lang, inline = TRUE)),
        heading("quotes", "settings.group_style"),
        shiny::radioButtons("set_pub_style", L("settings.pub_style"),
                            choiceNames = c("APA 7", "AMA 11", "Chicago"), choiceValues = c("apa", "ama", "chicago"),
                            selected = s$pub_style %||% "apa", inline = TRUE),
        htmltools::tags$p(class = "cm-settings-help", L("settings.pub_style_help")),
        heading("hash", "settings.group_numbers"),
        htmltools::tags$div(class = "cm-settings-grid",
          shiny::radioButtons("set_decimal", L("settings.decimal_mark"),
                              choiceNames = c(L("settings.decimal_point"), L("settings.decimal_comma")), choiceValues = c(".", ","),
                              selected = if (is.null(s$decimal)) "." else s$decimal, inline = TRUE)),
        htmltools::tags$div(class = "cm-settings-grid",
          shiny::numericInput("set_decimals", L("settings.decimals"), s$decimals, min = 0, max = 6, step = 1),
          shiny::numericInput("set_p_decimals", L("settings.p_decimals"), s$p_decimals, min = 2, max = 6, step = 1)),
        heading("text-aa", "settings.group_appearance"),
        shiny::radioButtons("set_ui_theme", L("settings.ui_theme"),
                            choiceNames = c(L("settings.theme_light"), L("settings.theme_dark")), choiceValues = c("light", "dark"),
                            selected = s$ui_theme %||% "light", inline = TRUE),
        htmltools::tags$div(class = "cm-settings-grid",
          font_select("set_ui_font", L("settings.ui_font"), ui_font_choices(), s$ui_font %||% "plex", s$lang),
          font_select("set_st_font", L("settings.results_font"), plot_style_choices()$font,
                      clean_plot_style(s$plot_style)$font, s$lang),
          # Zoom de toda la interfaz: lo aplica el navegador al momento (comet.js).
          htmltools::tags$div(
            class = "form-group cm-zoom",
            htmltools::tags$label(class = "control-label", L("settings.zoom")),
            htmltools::tags$div(
              class = "cm-zoom-control",
              htmltools::tags$button(type = "button", class = "cm-zoom-step", `data-step` = "-10", title = L("settings.zoom_out"),
                                     htmltools::tags$i(class = "bi bi-dash-lg")),
              htmltools::tags$span(class = "cm-zoom-value", "100\u00a0%"),
              htmltools::tags$button(type = "button", class = "cm-zoom-step", `data-step` = "10", title = L("settings.zoom_in"),
                                     htmltools::tags$i(class = "bi bi-plus-lg"))))),
        heading("calculator", "settings.group_results"),
        shiny::checkboxInput("set_syntax", L("settings.show_syntax"), isTRUE(s$show_syntax)),
        shiny::checkboxInput("set_auto_update", htmltools::tagList(L("settings.auto_update"),
          htmltools::tags$span(class = "cm-help-tip", tabindex = "0", `data-tip` = L("settings.auto_update_help"),
                               htmltools::tags$i(class = "bi bi-question-circle"))), !isFALSE(s$auto_update)),
        plot_style_controls(clean_plot_style(s$plot_style), s$lang),
        htmltools::tags$p(class = "cm-muted cm-small cm-drawer-live", htmltools::tags$i(class = "bi bi-lightning-charge"), " ",
                          L("settings.applied_live")))
    )
  })
  shiny::outputOptions(output, "drawer_panel", suspendWhenHidden = FALSE)
  # Los ajustes se aplican al momento (sin botón "Aplicar"). Solo cuenta lo que
  # cambia en un control respecto a su valor anterior: el primer valor que llega
  # de cada control (al dibujarse el panel) no cambia nada, para no deshacer los
  # ajustes recordados al iniciar.
  last_seen <- new.env(parent = emptyenv())
  settings_ids <- c("set_lang", "set_results_lang", "set_pub_style", "set_decimal", "set_decimals", "set_p_decimals", "set_ui_font", "set_ui_theme", "set_syntax",
                    "set_auto_update", paste0("set_st_", c("font", "size", "theme", "grid", "legend", "palette", "fill", "accent")))
  settings_inputs <- shiny::reactive(lapply(settings_ids, function(i) input[[i]]))
  settings_debounced <- shiny::debounce(settings_inputs, 400)
  shiny::observeEvent(settings_debounced(), ignoreInit = TRUE, apply_settings_now())
  apply_settings_now <- function() {
    s <- shiny::isolate(settings())
    changed <- list()
    for (i in settings_ids) {
      v <- input[[i]]; prev <- last_seen[[i]]
      if (!is.null(v)) assign(i, v, envir = last_seen)
      if (!is.null(v) && !is.null(prev) && !identical(as.character(v), as.character(prev))) changed[[i]] <- v
    }
    if (!length(changed)) return(invisible())
    pick <- function(id, field, ok = function(v) TRUE) {
      v <- changed[[id]]
      if (!is.null(v) && ok(v)) v else s[[field]]
    }
    clamp <- function(x, lo, hi, def) { x <- suppressWarnings(as.integer(x)); if (length(x) != 1 || is.na(x)) def else min(max(x, lo), hi) }
    st <- clean_plot_style(s$plot_style)
    for (k in c("font", "theme", "grid", "legend", "palette", "fill", "accent", "size")) {
      v <- changed[[paste0("set_st_", k)]]
      if (!is.null(v)) st[[k]] <- v
    }
    new <- utils::modifyList(s, list(
      lang = pick("set_lang", "lang", function(v) v %in% comet_languages()),
      results_lang = pick("set_results_lang", "results_lang", function(v) v %in% comet_languages()),
      decimal = pick("set_decimal", "decimal", function(v) v %in% c(".", ",")),
      pub_style = pick("set_pub_style", "pub_style", function(v) v %in% c("apa", "ama", "chicago")),
      ui_font = pick("set_ui_font", "ui_font", function(v) v %in% names(ui_font_choices())),
      ui_theme = pick("set_ui_theme", "ui_theme", function(v) v %in% c("light", "dark")),
      decimals = clamp(pick("set_decimals", "decimals"), 0, 6, s$decimals),
      p_decimals = clamp(pick("set_p_decimals", "p_decimals"), 2, 6, s$p_decimals),
      show_syntax = isTRUE(as.logical(pick("set_syntax", "show_syntax"))),
      auto_update = !isFALSE(as.logical(pick("set_auto_update", "auto_update"))),
      plot_style = clean_plot_style(st)))
    if (!identical(new, s)) { mine <<- new; set(new) }
  }
  # Vista previa del estilo de los gráficos (antes de aplicarlo).
  output$style_preview <- shiny::renderUI({
    st <- style_from_inputs(input, shiny::isolate(settings())$plot_style)
    it <- tryCatch(style_preview_plot(st, results_settings(settings())$lang), error = function(e) NULL)
    if (is.null(it)) return(NULL)
    htmltools::tags$img(src = it$src, class = "cm-style-preview-img", alt = "")
  })
  shiny::observeEvent(input$style_reset, {
    d <- plot_style_defaults()
    for (k in c("font", "theme", "grid", "legend", "palette", "fill", "accent"))
      shiny::updateSelectInput(session, paste0("set_st_", k), selected = d[[k]])
    shiny::updateNumericInput(session, "set_st_size", value = d$size)
  })

  # Cambiados en la otra ventana: los controles de esta toman los valores nuevos.
  mine <- NULL
  shiny::observeEvent(settings(), ignoreInit = TRUE,
                      if (!identical(settings(), mine)) drawer_rev(shiny::isolate(drawer_rev()) + 1))
  function() drawer_rev(shiny::isolate(drawer_rev()) + 1)
}
