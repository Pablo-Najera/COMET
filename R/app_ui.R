# Interfaz: estructura fija ---------------------------------------------------
#
# La estructura es fija; los textos se generan en el servidor (uiOutput) para
# poder cambiar de idioma sin recargar la página.

app_ui <- function(lang = "es") {
  splitter <- function(target, key, side, min = 220, max = 900) {
    htmltools::tags$div(class = "cm-splitter", `data-target` = target, `data-key` = key,
                        `data-side` = side, `data-min` = min, `data-max` = max,
                        role = "separator", `aria-orientation` = "vertical")
  }
  # Análisis y Visualización comparten el espacio de trabajo (opciones y
  # resultados); cada pestaña muestra su propia cinta de botones.
  work_area <- function() {
    shiny::tabPanelBody(
      "analyses",
      htmltools::tags$div(
        class = "cm-view cm-mode-analysis", id = "cm-work-view",
        shiny::uiOutput("ribbon_analysis", class = "cm-ribbon cm-ribbon-analysis"),
        shiny::uiOutput("ribbon_visual", class = "cm-ribbon cm-ribbon-visual"),
        htmltools::tags$div(
          class = "cm-workspace",
          htmltools::tags$aside(id = "pane-options-analysis", class = "cm-pane cm-options",
                                shiny::uiOutput("options_analysis")),
          # Clave nueva en la 0.1.5: el ancho por defecto pasa a 460 px (lista de
          # variables y cajas en dos columnas iguales); no se usa el ancho guardado antes.
          splitter("#pane-options-analysis", "options-analysis-3", "before", 260, 960),
          htmltools::tags$section(class = "cm-pane cm-results", shiny::uiOutput("results_analysis"))
        )
      )
    )
  }

  app_page(
    title = "COMET",
    head = htmltools::tagList(
      htmltools::tags$link(rel = "stylesheet", href = "comet-www/vendor/tabulator/tabulator.min.css"),
      htmltools::tags$script(src = "comet-www/vendor/tabulator/tabulator.min.js"),
      htmltools::tags$script(src = app_asset("varlist.js")),
      htmltools::tags$script(src = "comet-www/comet-grid.js")),
    htmltools::tags$div(
      class = "cm-app",
      htmltools::tags$header(
        class = "cm-appbar",
        htmltools::tags$div(class = "cm-brand",
                            htmltools::tags$img(src = "comet-www/comet-logo-white.svg", alt = "COMET")),
        shiny::uiOutput("header_file", class = "cm-filemenu"),
        shiny::uiOutput("header_tabs", class = "cm-tabs"),
        shiny::uiOutput("header_actions", class = "cm-actions")
      ),
      shiny::tabsetPanel(
        id = "view", type = "hidden",
        shiny::tabPanelBody(
          "data",
          htmltools::tags$div(
            class = "cm-view",
            shiny::uiOutput("ribbon_data", class = "cm-ribbon"),
            htmltools::tags$div(
              class = "cm-workspace",
              htmltools::tags$section(
                class = "cm-pane cm-grid-pane",
                htmltools::tags$div(id = "cm-grid"),
                shiny::uiOutput("welcome", class = "cm-welcome-layer")
              ),
              splitter("#pane-variable", "variable", "after", 260, 640),
              htmltools::tags$aside(id = "pane-variable", class = "cm-pane cm-var-pane",
                                    shiny::uiOutput("variable_panel"))
            )
          )
        ),
        work_area()
      ),
      # Barra de estado, común a las tres pestañas.
      shiny::uiOutput("status_data", class = "cm-statusbar"),
      settings_drawer_ui(),
      manual_window_ui()
    )
  )
}

# Panel lateral (a la derecha) con las preferencias (R/app_settings.R).
settings_drawer_ui <- function() {
  htmltools::tags$div(class = "offcanvas offcanvas-end cm-drawer", tabindex = "-1", id = "cm-drawer",
                      `aria-labelledby` = "cm-drawer-title",
                      shiny::uiOutput("drawer_panel", class = "cm-drawer-inner"))
}

# Botones de la derecha de la barra superior, los mismos y en el mismo orden en
# las dos ventanas: ir a la otra, Deshacer, Rehacer, Guardar, manual y
# preferencias. El de ir a QUALIA solo se ve con su ventana abierta. Los atajos
# se escriben con Ctrl; en un Mac, el navegador pone los suyos (comet.js).
header_actions_ui <- function(lang, quali = FALSE) {
  btn <- function(title, icon, ..., class = NULL) htmltools::tags$button(
    type = "button", class = paste(c("btn cm-iconbtn", class), collapse = " "), title = title, `aria-label` = title, ..., icon)
  L <- function(key) tr(key, lang)
  htmltools::tagList(
    btn(L(if (quali) "toolbar.to_comet" else "toolbar.to_quali"),
        if (quali) htmltools::tags$img(src = "comet-www/comet-o-white.svg", alt = "") else cm_icon("chat-text"),
        id = if (quali) "cq-to-comet" else "cm-to-quali", `data-cm-do` = "window", class = "cm-to-window"),
    btn(paste(L("toolbar.undo"), "(Ctrl + Z)"), cm_icon("arrow-counter-clockwise"), `data-cm-do` = "undo", disabled = NA),
    btn(paste(L("toolbar.redo"), "(Ctrl + Y)"), cm_icon("arrow-clockwise"), `data-cm-do` = "redo", disabled = NA),
    btn(L("toolbar.save_button"), cm_icon("floppy-disk"), `data-cm-do` = "save"),
    btn(L(if (quali) "quali.manual" else "settings.manual_title"), cm_icon("book-open"), `data-cm-manual` = ""),
    btn(L("toolbar.settings"), cm_icon("gear-six"), `data-cm-drawer-tab` = "options"))
}

# Dirección de un archivo de la interfaz, con una marca de su contenido. Sin
# ella, tras actualizar COMET el navegador puede seguir usando el archivo de la
# versión anterior, que tiene guardado, con la página nueva.
app_asset <- function(file) {
  path <- system.file("app", "www", file, package = "comet")
  paste0("comet-www/", file, if (nzchar(path)) paste0("?v=", substr(unname(tools::md5sum(path)), 1, 10)))
}

# Página con el tema, los iconos y las letras de COMET. La usan la ventana
# principal y la del análisis cualitativo (R/app_quali.R).
# `icon` es el nombre de los archivos del icono en www (sin tamaño ni extensión).
app_page <- function(..., title, head = NULL, icon = "favicon") {
  bslib::page_fillable(
    title = title,
    padding = 0,
    gap = 0,
    theme = bslib::bs_theme(
      version = 5,
      primary = "#2f3d4c",
      "body-color" = "#1f2328",
      "border-color" = "#d8dbe0",
      "font-size-base" = "0.875rem",
      base_font = bslib::font_collection("IBM Plex Sans", "system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
      code_font = bslib::font_collection("ui-monospace", "SFMono-Regular", "Consolas", "monospace")
    ),
    htmltools::tags$head(
      # Icono de la pestaña y de la barra de tareas de la ventana: vectorial
      # (Edge y Chrome lo dibujan al tamaño exacto, sin pixelarse); los PNG,
      # para otros navegadores.
      htmltools::tags$link(rel = "icon", type = "image/svg+xml", sizes = "any", href = paste0("comet-www/", icon, ".svg")),
      htmltools::tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = paste0("comet-www/", icon, "-32.png")),
      htmltools::tags$link(rel = "icon", type = "image/png", sizes = "192x192", href = paste0("comet-www/", icon, "-192.png")),
      htmltools::tags$link(rel = "icon", type = "image/png", sizes = "256x256", href = paste0("comet-www/", icon, ".png")),
      htmltools::tags$link(rel = "stylesheet", href = "comet-www/vendor/bootstrap-icons/bootstrap-icons.min.css"),
      htmltools::tags$link(rel = "stylesheet", href = app_asset("comet.css")),
      htmltools::tags$script(src = app_asset("comet.js")),
      head
    ),
    ...
  )
}

# Constructores de controles de opciones --------------------------------------

option_input_id <- function(instance, option) paste0("opt_", instance, "_", option)

# Cada opción, subgrupo y sección lleva su clave (data-cm-key) para que el
# navegador la muestre u oculte según las condiciones show_if (ver
# option_visibility()); `hidden` son las claves ocultas al dibujar el panel.
build_option_ui <- function(o, instance, values, dataset, lang, hidden = character(0)) {
  tag <- build_option_tag(o, instance, values, dataset, lang, hidden)
  if (is.null(o$key)) return(tag)
  tag <- htmltools::tagAppendAttributes(tag, `data-cm-key` = o$key)
  if (o$key %in% hidden) tag <- htmltools::tagAppendAttributes(tag, class = "cm-cond-hidden")
  tag
}

build_option_tag <- function(o, instance, values, dataset, lang, hidden) {
  children <- function(opts) lapply(opts, build_option_ui, instance = instance, values = values,
                                    dataset = dataset, lang = lang, hidden = hidden)
  if (identical(o$type, "section")) {
    if (identical(o$kind, "variables")) {
      has_vars <- any(vapply(flatten_options(o$options), function(x) identical(x$type, "variables"), TRUE))
      # Como en jamovi y JASP: la lista de variables a la izquierda y las cajas
      # a la derecha (en una columna), con la flecha de cada caja entre ambas.
      if (has_vars && !is.null(dataset))
        return(htmltools::tags$div(class = "cm-opt-variables-block has-varlist",
                                   variable_list_ui(dataset, lang),
                                   htmltools::tags$div(class = "cm-opt-variables-boxes", children(o$options))))
      return(htmltools::tags$div(class = "cm-opt-variables-block", children(o$options)))
    }
    return(htmltools::tags$details(
      class = paste0("cm-opt-section cm-opt-section-", o$kind), open = if (isTRUE(o$open)) NA else NULL,
      htmltools::tags$summary(localize(o$label, lang)),
      htmltools::tags$div(class = "cm-opt-section-body", children(o$options))
    ))
  }
  if (identical(o$type, "group")) {
    return(htmltools::tags$fieldset(
      class = "cm-opt-group",
      htmltools::tags$legend(markup(localize(o$label, lang))),
      htmltools::tags$div(class = "cm-opt-group-body", style = paste0("--cm-cols:", o$columns), children(o$options))
    ))
  }
  id <- option_input_id(instance, o$id)
  # La ayuda va en un icono "?" junto a la etiqueta; se lee al pasar el ratón.
  label <- htmltools::tagList(
    markup(localize(o$label, lang)),
    if (!is.null(o$help)) htmltools::tags$span(
      class = "cm-help-tip", tabindex = "0", role = "img", `aria-label` = localize(o$help, lang),
      `data-tip` = localize(o$help, lang), htmltools::tags$i(class = "bi bi-question-circle"))
  )
  value <- values[[o$id]]
  help <- NULL
  wrap <- function(class, input) htmltools::tags$div(class = paste("cm-opt", class), input, help)
  switch(o$type,
    variables = {
      vars <- if (is.null(dataset)) character(0) else variables_by_measure(dataset, o$measures)
      measure_of <- if (is.null(dataset)) character(0)
        else vapply(dataset$vars, `[[`, "", "measure")
      # Las elegidas van primero y en su orden: selectize muestra las
      # seleccionadas en el orden de las opciones (y el orden importa, p. ej.,
      # en las parejas de la prueba t relacionada).
      vars <- c(intersect(value, vars), setdiff(vars, value))
      choices <- stats::setNames(vars, vars)
      if (!o$multiple) choices <- c(stats::setNames("", ""), choices)
      htmltools::tags$div(
        class = "cm-opt cm-opt-full cm-opt-variables",
        `data-input` = id, `data-measures` = paste(o$measures, collapse = " "),
        `data-multiple` = if (o$multiple) "true" else "false",
        `data-label` = gsub("[*~]", "", localize(o$label, lang)),
        htmltools::tags$button(type = "button", class = "cm-varlist-send", tabindex = "-1",
                               title = tr("analysis.varlist_send", lang), `aria-label` = tr("analysis.varlist_send", lang),
                               htmltools::tags$i(class = "bi bi-arrow-right-short")),
        shiny::selectizeInput(
          id, label, choices = choices, selected = value, multiple = o$multiple,
          options = list(
            placeholder = tr(if (o$multiple) "analysis.select_placeholder" else "analysis.select_one_placeholder", lang),
            plugins = if (o$multiple) list("remove_button") else NULL,
            # Las elegidas siguen en la lista (marcadas), para que no se
            # descoloque al ir añadiendo variables (comet.js).
            hideSelected = if (o$multiple) FALSE else NULL,
            render = I(sprintf(
              "{option: function(d, esc) { return CometUI.renderVariable(d, esc, %s, 'option'); }, item: function(d, esc) { return CometUI.renderVariable(d, esc, %s, 'item'); }}",
              jsonlite_lite(as.list(measure_of)), jsonlite_lite(as.list(measure_of))
            ))
          )
        ),
        htmltools::tags$div(
          class = "cm-opt-measures",
          lapply(o$measures, function(m) htmltools::tags$span(class = paste0("cm-measure cm-measure-", m),
                                                              title = tr(paste0("measures.", m), lang)))
        ),
        help
      )
    },
    levels = {
      of <- values[[o$of]]
      lv <- if (!is.null(dataset) && length(of) == 1 && of %in% names(dataset$vars)) variable_levels(dataset, of) else character(0)
      wrap(paste("cm-opt-full cm-opt-levels", if (identical(as.numeric(o$max), 1)) "cm-opt-one"), shiny::selectizeInput(
        id, label, choices = lv, selected = value, multiple = TRUE,
        options = list(maxItems = o$max, plugins = list("remove_button"), hideSelected = FALSE,
                       placeholder = tr("analysis.select_levels_placeholder", lang))
      ))
    },
    pick = {
      ch <- o$choices(values)
      ch <- c(intersect(value, ch), setdiff(ch, value))
      wrap(paste("cm-opt-full cm-opt-pick", if (!length(ch)) "is-empty", if (identical(as.numeric(o$max), 1)) "cm-opt-one"), shiny::selectizeInput(
        id, label, choices = ch, selected = value, multiple = TRUE,
        options = list(maxItems = if (is.finite(o$max)) o$max else NULL, plugins = list("remove_button"), hideSelected = FALSE,
                       placeholder = if (is.null(o$placeholder)) tr("analysis.select_pick_placeholder", lang)
                                     else localize(o$placeholder, lang))
      ))
    },
    # Subescalas: filas con nombre y elementos; las maneja comet.js y envían
    # su valor como JSON.
    subscales = {
      avail <- subscale_choices(o, values)
      htmltools::tags$div(
        class = "cm-opt cm-opt-full cm-opt-subscales",
        htmltools::tags$label(class = "control-label", label),
        htmltools::tags$div(
          class = "cm-subscales", `data-input` = id,
          `data-choices` = subscale_json(avail),
          `data-value` = subscale_json(lapply(if (is.null(value)) list() else value, function(s) list(name = s$name, items = I(s$items)))),
          `data-name-ph` = tr("analysis.subscale_name", lang),
          `data-items-ph` = tr("analysis.subscale_items", lang),
          `data-remove` = tr("analysis.subscale_remove", lang),
          `data-texts` = as.character(jsonlite::toJSON(list(
            pool = tr("analysis.subscale_pool", lang), none = tr("analysis.subscale_pool_none", lang),
            drop = tr("analysis.subscale_drop", lang), group = tr("analysis.subscale_group", lang),
            group_none = tr("analysis.subscale_group_none", lang), send = tr("analysis.subscale_send", lang)), auto_unbox = TRUE)),
          htmltools::tags$div(class = "cm-subscale-rows"),
          htmltools::tags$button(type = "button", class = "cm-subscale-add",
                                 htmltools::tags$i(class = "bi bi-plus-lg"), " ", if (is.null(o$add_label)) tr("analysis.subscale_add", lang) else localize(o$add_label, lang))
        )
      )
    },
    # Modelos mixtos: tarjetas de los niveles (R/mixed_cards.R).
    mixed = htmltools::tags$div(
      class = "cm-opt cm-opt-full cm-opt-mixed",
      htmltools::tags$div(class = "cm-mixed", `data-input` = id, `data-value` = mixed_json(value), mixed_cards_ui(dataset, values, lang))
    ),
    # Efectos de SEM: los maneja comet.js (orígenes, destinos, lista).
    paths = {
      roles <- sem_roles(values)
      txt <- function(es, en) if (lang == "es") es else en
      htmltools::tags$div(
        class = "cm-opt cm-opt-full cm-opt-paths",
        htmltools::tags$label(class = "control-label", label),
        htmltools::tags$div(
          class = "cm-paths", `data-input` = id,
          `data-value` = paths_json(value),
          `data-roles` = as.character(jsonlite::toJSON(lapply(roles, function(x) I(as.character(x))), auto_unbox = TRUE)),
          `data-multigroup` = if (length(values$group)) "true" else "false",
          `data-texts` = as.character(jsonlite::toJSON(list(
            reg = txt("Efecto \u2192", "Effect \u2192"), cov = txt("Covarianza \u2194", "Covariance \u2194"),
            int = txt("Interacci\u00f3n \u00d7", "Interaction \u00d7"), mod = txt("Moderadora\u2026", "Moderator\u2026"),
            from = txt("Desde\u2026", "From\u2026"), to = txt("Hacia\u2026", "To\u2026"), with = txt("Con\u2026", "With\u2026"),
            add = txt("A\u00f1adir", "Add"), search = txt("Buscar en los efectos\u2026", "Search the effects\u2026"),
            empty = txt("Todav\u00eda no hay efectos.", "No effects yet."),
            equal = txt("Igualar", "Equal"), unequal = txt("Liberar", "Free"), remove = txt("Quitar", "Remove"),
            geq = txt("Igual en los grupos", "Equal across groups"), geqbadge = txt("igual en los grupos", "equal across groups"),
            none = txt("Ninguno con ese texto.", "None with that text."),
            byDefault = txt("por defecto", "by default"),
            exoAll = txt("Covarianzas entre las ex\u00f3genas:", "Covariances among the exogenous variables:"), of = txt("de", "of"),
            exoOff = txt("Quitar todas", "Remove all"), exoOn = txt("Poner todas", "Add all"),
            exoOffTip = txt("Fijarlas en 0 supone que esas variables no se relacionan en la poblaci\u00f3n. Para aligerar el dibujo, usa \u00abCovarianzas tenues\u00bb en el diagrama.",
                            "Fixing them at 0 assumes that those variables are unrelated in the population. To lighten the drawing, use \"Faint covariances\" in the diagram."),
            needroles = txt("Da un papel a las variables (arriba) para poder a\u00f1adir efectos.",
                            "Give the variables a role (above) to add effects.")), auto_unbox = TRUE)))
      )
    },
    # Igualdades de SEM: lista de parámetros con filtros (comet.js).
    eqs = {
      txt <- function(es, en) if (lang == "es") es else en
      htmltools::tags$div(
        class = "cm-opt cm-opt-full cm-opt-eqs",
        htmltools::tags$label(class = "control-label", label),
        htmltools::tags$div(
          class = "cm-eqs", `data-input` = id,
          `data-value` = eqs_json(value),
          `data-params` = sem_params_json(values, dataset),
          `data-texts` = as.character(jsonlite::toJSON(list(
            types = list(reg = txt("Efectos", "Effects"), load = txt("Cargas", "Loadings"), cov = txt("Covarianzas", "Covariances"),
                         err = txt("Errores correlacionados", "Correlated errors"), var = txt("Varianzas", "Variances"),
                         int = txt("Intersecciones y medias", "Intercepts and means"), thr = txt("Umbrales", "Thresholds")),
            all = txt("Todos", "All"), search = txt("Buscar\u2026", "Search\u2026"),
            equal = txt("Igualar", "Equal"), unequal = txt("Liberar", "Free"),
            mixed = txt("Solo se igualan par\u00e1metros del mismo tipo.", "Only parameters of the same type can be equal."),
            empty = txt("Todav\u00eda no hay par\u00e1metros.", "No parameters yet."),
            none = txt("Ninguno con ese texto.", "None with that text.")), auto_unbox = TRUE)))
      )
    },
    # Importar el modelo de medida (SEM): el servidor abre la ventana.
    import = htmltools::tags$div(
      class = "cm-opt cm-opt-full cm-opt-import",
      htmltools::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm cm-sem-import",
                             `data-instance` = sub(paste0("_", o$id, "$"), "", sub("^opt_", "", id)),
                             htmltools::tags$i(class = "bi bi-box-arrow-in-down"), " ", label)),
    # Botón de una acción del servidor (comet.js envía option_action).
    action = htmltools::tags$div(
      class = "cm-opt cm-opt-full cm-opt-action",
      htmltools::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm cm-option-action",
                             `data-instance` = sub(paste0("_", o$id, "$"), "", sub("^opt_", "", id)), `data-action` = o$action,
                             label)),
    # Botón de estimar (SEM); comet.js envía sem_estimate con el análisis.
    estimate = htmltools::tags$div(
      class = "cm-opt cm-opt-full cm-opt-estimate",
      htmltools::tags$button(type = "button", class = "btn btn-primary cm-estimate",
                             `data-instance` = sub(paste0("_", o$id, "$"), "", sub("^opt_", "", id)),
                             htmltools::tags$i(class = "bi bi-play-fill"), " ", label),
      htmltools::tags$span(class = "cm-estimate-hint", if (lang == "es") "Ctrl + Intro" else "Ctrl + Enter")),
    checkbox = wrap("cm-opt-half cm-opt-check", shiny::checkboxInput(id, label, value = isTRUE(value))),
    choice = wrap(
      "cm-opt-full cm-opt-choice",
      if (length(o$choices) > 3) {
        shiny::selectInput(id, label, selected = value,
                           choices = stats::setNames(names(o$choices), gsub("[*~]", "", vapply(o$choices, localize, "", lang = lang))))
      } else {
        shiny::radioButtons(id, label, selected = value,
                            choiceNames = unname(lapply(o$choices, function(ch) markup(localize(ch, lang)))),
                            choiceValues = names(o$choices))
      }
    ),
    # El texto se aplica al pulsar Intro o al salir del cuadro (no en cada
    # tecla), para no recalcular ni redibujar el panel mientras se escribe.
    text = wrap("cm-opt-full cm-opt-text", htmltools::tags$div(
      class = "form-group shiny-input-container",
      htmltools::tags$label(class = "control-label", `for` = id, label),
      if (is.null(o$rows)) {
        htmltools::tags$input(id = paste0(id, "__box"), type = "text", class = "form-control cm-deferred-text",
                              `data-input` = id, value = if (is.null(value)) "" else value,
                              placeholder = if (is.null(o$placeholder)) NULL else localize(o$placeholder, lang),
                              autocomplete = "off", spellcheck = "false")
      } else {
        # Varias líneas: Intro escribe una línea nueva; se aplica al salir o
        # con Ctrl/Cmd + Intro.
        htmltools::tags$textarea(id = paste0(id, "__box"), class = "form-control cm-deferred-text cm-code", rows = o$rows,
                                 `data-input` = id, placeholder = if (is.null(o$placeholder)) NULL else localize(o$placeholder, lang),
                                 autocomplete = "off", spellcheck = "false", if (is.null(value)) "" else value)
      }
    )),
    number = wrap("cm-opt-half cm-opt-number", {
      ni <- shiny::numericInput(
        id, label, value = value,
        min = if (is.finite(o$min)) o$min else NA,
        max = if (is.finite(o$max)) o$max else NA,
        step = o$step
      )
      # Valor automático (si la caja se deja vacía), visible en la caja.
      if (is.function(o$auto)) {
        ni <- htmltools::tagQuery(ni)$find("input")$addAttrs(
          placeholder = option_auto_text(o, values, dataset, lang), `data-auto` = "1")$allTags()
      }
      ni
    }),
    # Deslizador con los nombres de los extremos debajo.
    slider = wrap("cm-opt-full cm-opt-slider", htmltools::tagList(
      shiny::sliderInput(id, label, min = o$min, max = o$max, value = value, step = o$step, ticks = FALSE, width = "100%"),
      if (!is.null(o$left) || !is.null(o$right)) htmltools::tags$div(
        class = "cm-slider-ends",
        htmltools::tags$span(if (!is.null(o$left)) localize(o$left, lang)),
        htmltools::tags$span(if (!is.null(o$right)) localize(o$right, lang)))
    ))
  )
}


# Lista de variables de la sección Variables: se seleccionan varias (Ctrl,
# Mayús) y se arrastran a las cajas o se envían con la flecha de cada caja
# (varlist.js). Solo rellena las cajas: el servidor no cambia. Siempre
# visible, a la izquierda de las cajas; solo muestra los nombres (la
# descripción, al pasar el ratón).
variable_list_ui <- function(dataset, lang) {
  vars <- names(dataset$vars)
  htmltools::tagList(htmltools::tags$div(
    class = "cm-varlist",
    `data-msg-measure` = tr("analysis.varlist_rejected_measure", lang),
    `data-msg-single` = tr("analysis.varlist_rejected_single", lang),
    `data-msg-none` = tr("analysis.varlist_no_box", lang),
    htmltools::tags$div(class = "cm-varlist-head",
      htmltools::tags$i(class = "bi bi-search"),
      htmltools::tags$input(type = "search", class = "cm-varlist-search", autocomplete = "off", spellcheck = "false",
                            placeholder = tr("analysis.varlist_search", lang), `aria-label` = tr("analysis.varlist_search", lang)),
      htmltools::tags$span(class = "cm-help-tip", tabindex = "0", role = "img", `data-tip` = tr("analysis.varlist_help", lang),
                           `aria-label` = tr("analysis.varlist_help", lang), htmltools::tags$i(class = "bi bi-question-circle"))),
    htmltools::tags$ul(class = "cm-varlist-items", role = "listbox", `aria-multiselectable` = "true", tabindex = "0",
      lapply(vars, function(v) {
        info <- dataset$vars[[v]]
        lab <- info$label %||% ""
        htmltools::tags$li(class = "cm-varlist-item", role = "option", `data-var` = v,
                           `data-measure` = info$measure %||% "continuous",
                           title = if (nzchar(lab)) paste0(v, " \u2014 ", lab) else v,
                           htmltools::tags$span(class = paste0("cm-measure cm-measure-", info$measure %||% "continuous")),
                           htmltools::tags$span(class = "cm-varlist-name", v))
      })),
    htmltools::tags$div(class = "cm-varlist-msg", role = "status", `aria-live` = "polite")
  ))
}

# JSON de las subescalas y de los ítems disponibles para el navegador.
paths_json <- function(x) {
  if (!length(x)) return("[]")
  as.character(jsonlite::toJSON(lapply(x, function(p) list(from = I(as.character(p$from)), to = p$to, type = p$type, eq = p$eq, geq = isTRUE(p$geq))),
                                auto_unbox = TRUE))
}

eqs_json <- function(x) {
  e <- sem_eqs(x)
  if (!length(e)) return("[]")
  as.character(jsonlite::toJSON(unname(lapply(names(e), function(k) list(key = k, eq = e[[k]]))), auto_unbox = TRUE))
}
sem_params_json <- function(values, dataset = NULL) {
  data <- if (!is.null(dataset)) tryCatch(analysis_data(dataset), error = function(e) NULL)
  pl <- tryCatch(sem_param_list(values, data), error = function(e) list())
  if (!length(pl)) return("[]")
  as.character(jsonlite::toJSON(pl, auto_unbox = TRUE))
}

subscale_json <- function(x) {
  if (!length(x)) return("[]")
  as.character(jsonlite::toJSON(if (is.list(x)) x else as.list(x), auto_unbox = TRUE))
}

# JSON mínimo para pasar un objeto {nombre: medida} al navegador (evita una
# dependencia solo para esto).
jsonlite_lite <- function(x) {
  if (!length(x)) return("{}")
  esc <- function(s) gsub("\"", "\\\\\"", gsub("\\\\", "\\\\\\\\", s))
  paste0("{", paste0("\"", esc(names(x)), "\":\"", esc(unlist(x)), "\"", collapse = ","), "}")
}
