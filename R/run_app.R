#' Abre COMET
#'
#' @param data Opcional: data.frame, conjunto de datos de COMET o ruta de un
#'   archivo para abrir al arrancar.
#' @param lang Idioma inicial ("es" o "en").
#' @param launch.browser Si se abre el navegador automáticamente.
#' @param ... Otros argumentos para [shiny::runApp()], como `port`.
#' @examples
#' if (interactive()) {
#'   run_app()
#'   run_app(example_dataset(), lang = "en")
#' }
#' @export
run_app <- function(data = NULL, lang = "es", launch.browser = TRUE, ...) {
  app <- comet_app(data = data, lang = lang)
  shiny::runApp(app, launch.browser = launch.browser, ...)
}

#' Objeto de aplicación Shiny de COMET
#'
#' Útil para desplegar COMET en un servidor o para pruebas automáticas.
#' @inheritParams run_app
#' @export
comet_app <- function(data = NULL, lang = "es") {
  stopifnot(lang %in% comet_languages())
  load_external_modules()
  initial <- NULL
  if (!is.null(data)) {
    initial <- if (inherits(data, "comet_dataset")) data
      else if (is.character(data)) read_data(data)
      else comet_dataset(data, "datos")
  }
  # Importar datos y abrir proyectos se hace subiendo el archivo a Shiny, que
  # por defecto no admite más de 5 MB: un archivo mayor (p. ej., un proyecto
  # con decenas de miles de casos) no se abría, sin ningún aviso. Se respeta
  # el límite si quien llama ya ha fijado otro.
  if (is.null(getOption("shiny.maxRequestSize"))) options(shiny.maxRequestSize = 2 * 1024^3)
  shiny::addResourcePath("comet-www", system.file("app", "www", package = "comet"))
  shiny::addResourcePath("comet-manual", system.file("manual", package = "comet"))
  shiny::shinyApp(
    ui = app_ui(lang),
    server = function(input, output, session) app_server(input, output, session, initial, lang)
  )
}
