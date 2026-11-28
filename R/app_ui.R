# Interfaz: estructura fija ---------------------------------------------------
#
# La estructura es fija; los textos se generan en el servidor (uiOutput) para
# poder cambiar de idioma sin recargar la página.

app_ui <- function(lang = "es") {
  bslib::page_fillable(
    title = "COMET",
    padding = 0,
    gap = 0,
    theme = bslib::bs_theme(
      version = 5,
      primary = "#ffb81c",
      "body-color" = "#181a1d",
      "font-size-base" = "0.9375rem",
      base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif")
    ),
    htmltools::tags$head(
      htmltools::tags$link(rel = "icon", type = "image/png", href = "comet-www/favicon.png"),
      htmltools::tags$link(rel = "stylesheet", href = "comet-www/comet.css"),
      htmltools::tags$script(src = "comet-www/comet.js")
    ),
    htmltools::tags$div(
      class = "cm-app",
      htmltools::tags$header(
        class = "cm-header",
        htmltools::tags$div(
          class = "cm-brand",
          htmltools::tags$img(src = "comet-www/comet-logo.png", alt = "COMET"),
          shiny::uiOutput("subtitle", inline = TRUE, class = "cm-subtitle")
        ),
        shiny::uiOutput("header_tabs", class = "cm-tabs"),
        shiny::uiOutput("header_actions", class = "cm-actions")
      ),
      shiny::tabsetPanel(
        id = "view", type = "hidden",
        shiny::tabPanelBody(
          "data",
          htmltools::tags$div(
            class = "cm-view",
            shiny::uiOutput("data_toolbar", class = "cm-toolbar"),
            htmltools::tags$div(
              class = "cm-data-layout",
              htmltools::tags$section(class = "cm-data-grid", shiny::uiOutput("data_grid")),
              htmltools::tags$aside(class = "cm-variables", shiny::uiOutput("variables_panel"))
            )
          )
        ),
        shiny::tabPanelBody(
          "analyses",
          htmltools::tags$div(
            class = "cm-view",
            shiny::uiOutput("analysis_toolbar", class = "cm-toolbar"),
            htmltools::tags$div(
              class = "cm-analysis-layout",
              htmltools::tags$aside(class = "cm-options", shiny::uiOutput("options_panel")),
              htmltools::tags$section(class = "cm-results", shiny::uiOutput("results_panel"))
            )
          )
        )
      )
    )
  )
}

# Constructores de controles de opciones --------------------------------------

option_input_id <- function(instance, option) paste0("opt_", instance, "_", option)

build_option_ui <- function(o, instance, values, dataset, lang) {
  if (identical(o$type, "section")) {
    return(htmltools::tags$details(
      class = "cm-opt-section", open = if (isTRUE(o$open)) NA else NULL,
      htmltools::tags$summary(localize(o$label, lang)),
      htmltools::tags$div(
        class = "cm-opt-section-body",
        lapply(o$options, build_option_ui, instance = instance, values = values,
               dataset = dataset, lang = lang)
      )
    ))
  }
  id <- option_input_id(instance, o$id)
  label <- localize(o$label, lang)
  value <- values[[o$id]]
  switch(o$type,
    variables = {
      vars <- if (is.null(dataset)) character(0) else variables_by_measure(dataset, o$measures)
      measure_of <- if (is.null(dataset)) character(0)
        else stats::setNames(dataset$variables$measure, dataset$variables$name)
      choices <- stats::setNames(vars, vars)
      if (!o$multiple) choices <- c(stats::setNames("", ""), choices)
      htmltools::tags$div(
        class = "cm-opt cm-opt-variables",
        shiny::selectizeInput(
          id, label, choices = choices, selected = value, multiple = o$multiple,
          options = list(
            placeholder = tr(if (o$multiple) "analysis.select_placeholder" else "analysis.select_one_placeholder", lang),
            plugins = if (o$multiple) list("remove_button") else NULL,
            render = I(sprintf(
              "{option: function(d, esc) { return CometUI.renderVariable(d, esc, %s); }, item: function(d, esc) { return CometUI.renderVariable(d, esc, %s); }}",
              jsonlite_lite(as.list(measure_of)), jsonlite_lite(as.list(measure_of))
            ))
          )
        ),
        htmltools::tags$div(
          class = "cm-opt-measures",
          lapply(o$measures, function(m) htmltools::tags$span(class = paste0("cm-measure cm-measure-", m),
                                                              title = tr(paste0("measures.", m), lang)))
        )
      )
    },
    checkbox = htmltools::tags$div(class = "cm-opt cm-opt-check", shiny::checkboxInput(id, label, value = isTRUE(value))),
    choice = htmltools::tags$div(
      class = "cm-opt",
      shiny::radioButtons(id, label, selected = value,
                          choiceNames = unname(lapply(o$choices, localize, lang = lang)),
                          choiceValues = names(o$choices))
    ),
    number = htmltools::tags$div(
      class = "cm-opt cm-opt-number",
      shiny::numericInput(id, label, value = value,
                          min = if (is.finite(o$min)) o$min else NA,
                          max = if (is.finite(o$max)) o$max else NA,
                          step = o$step)
    )
  )
}

# JSON mínimo para pasar un objeto {nombre: medida} al navegador (evita una
# dependencia solo para esto).
jsonlite_lite <- function(x) {
  if (!length(x)) return("{}")
  esc <- function(s) gsub("\"", "\\\\\"", gsub("\\\\", "\\\\\\\\", s))
  paste0("{", paste0("\"", esc(names(x)), "\":\"", esc(unlist(x)), "\"", collapse = ","), "}")
}
