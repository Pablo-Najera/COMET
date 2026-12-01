# Proyectos de COMET (.comet) ---------------------------------------------------------------
#
# Un proyecto guarda en un solo archivo los datos (valores y metadatos de las
# variables) y los análisis (tipo, opciones, nombre, orden y resultados ya
# calculados), como los archivos de JASP o jamovi. Es un objeto de R
# serializado y comprimido (saveRDS), sin dependencias externas.
#
# Al abrirlo, los resultados guardados se usan tal cual si el proyecto se
# guardó con la misma versión de COMET; si no, los análisis se recalculan.

project_format <- "comet-project"
project_format_version <- 1L

#' Guarda un proyecto de COMET
#'
#' @param path Archivo de destino (extensión .comet).
#' @param dataset Datos ([comet_dataset()]) o `NULL`.
#' @param analyses Lista de análisis, cada uno con `analysis` (identificador),
#'   `options`, `title` (opcional), `collapsed` (opcional) y `result`
#'   (opcional; el objeto de [results()] ya calculado).
#' @return `path`, invisible.
#' @export
save_project <- function(path, dataset, analyses = list()) {
  keep <- c("analysis", "options", "title", "collapsed", "result")
  proj <- list(
    format = project_format, format_version = project_format_version,
    comet_version = as.character(utils::packageVersion("comet")),
    saved = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    dataset = dataset,
    analyses = lapply(analyses, function(a) a[intersect(keep, names(a))])
  )
  saveRDS(proj, path, compress = "xz")
  invisible(path)
}

#' Lee un proyecto de COMET
#'
#' @param path Archivo .comet.
#' @return Lista con `dataset`, `analyses` (los de análisis que existen en
#'   esta instalación), `unknown` (identificadores de análisis que no existen),
#'   `same_version` (si se guardó con esta versión de COMET) y los datos del
#'   archivo (`comet_version`, `saved`).
#' @export
read_project <- function(path) {
  proj <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(proj) || !identical(proj$format, project_format))
    rlang::abort("No es un proyecto de COMET.", class = "comet_bad_project")
  if (!is.null(proj$dataset) && !inherits(proj$dataset, "comet_dataset"))
    rlang::abort("El proyecto no tiene datos v\u00e1lidos.", class = "comet_bad_project")
  known <- vapply(proj$analyses, function(a) is.character(a$analysis) && length(a$analysis) == 1 &&
                    exists(a$analysis, envir = .registry, inherits = FALSE), TRUE)
  same <- identical(proj$comet_version, as.character(utils::packageVersion("comet")))
  analyses <- lapply(proj$analyses[known], function(a) {
    if (!same || !inherits(a$result, "comet_results")) a$result <- NULL
    a$options <- if (is.list(a$options)) a$options else list()
    a
  })
  list(dataset = proj$dataset, analyses = analyses,
       unknown = unique(vapply(proj$analyses[!known], function(a) as.character(a$analysis)[1], "")),
       same_version = same, comet_version = proj$comet_version, saved = proj$saved)
}

# Resultados de todos los análisis en una página HTML independiente (con los
# estilos de COMET), para exportarlos.
export_results_html <- function(items, settings, title = "COMET") {
  css <- tryCatch(paste(readLines(system.file("app", "www", "comet.css", package = "comet"), warn = FALSE), collapse = "\n"),
                  error = function(e) "")
  body <- lapply(items, function(x) htmltools::tags$section(
    class = "cm-export-analysis",
    htmltools::tags$h2(x$title),
    render_results(x$result, settings)))
  page <- htmltools::tags$html(
    lang = settings$lang,
    htmltools::tags$head(htmltools::tags$meta(charset = "utf-8"), htmltools::tags$title(title),
                         htmltools::tags$style(htmltools::HTML(css)),
                         htmltools::tags$style(htmltools::HTML(paste(
                           "body { font-family: system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif; max-width: 960px; margin: 24px auto; padding: 0 16px; color: #1f2328; }",
                           ".cm-export-analysis { margin-bottom: 40px; } .cm-copy-obj { display: none !important; }")))),
    htmltools::tags$body(body))
  paste0("<!DOCTYPE html>\n", as.character(page))
}
