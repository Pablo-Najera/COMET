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
#' @param quali Proyecto cualitativo ([quali_project()]) o `NULL`.
#' @return `path`, invisible.
#' @export
save_project <- function(path, dataset, analyses = list(), quali = NULL) {
  keep <- c("analysis", "options", "title", "collapsed", "result")
  proj <- list(
    format = project_format, format_version = project_format_version,
    comet_version = as.character(utils::packageVersion("comet")),
    saved = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    dataset = dataset,
    analyses = lapply(analyses, function(a) a[intersect(keep, names(a))])
  )
  if (!quali_is_empty(quali)) proj$quali <- quali
  # xz con el nivel de compresión 1: con 50 000 casos y 300 variables tarda
  # unos 6 s (60 s con el nivel por defecto) y el archivo ocupa un 15 % más.
  # readRDS() lee los dos igual.
  con <- xzfile(path, "wb", compression = 1)
  on.exit(close(con))
  saveRDS(proj, con)
  invisible(path)
}

#' Lee un proyecto de COMET
#'
#' @param path Archivo .comet.
#' @return Lista con `dataset`, `analyses` (los de análisis que existen en
#'   esta instalación), `unknown` (identificadores de análisis que no existen),
#'   `same_version` (si se guardó con esta versión de COMET), `quali` (el
#'   proyecto cualitativo o `NULL`) y los datos del
#'   archivo (`comet_version`, `saved`).
#' @export
read_project <- function(path) {
  proj <- tryCatch(readRDS(path), error = function(e) NULL)
  # Un proyecto solo contiene datos: listas, vectores y sus atributos. R
  # también guarda funciones, entornos y expresiones, que al usarse ejecutan
  # código; un archivo ajeno que los lleve no se abre.
  if (!is.list(proj) || !project_plain_data(proj))
    rlang::abort("No es un proyecto de COMET.", class = "comet_bad_project")
  if (!identical(proj$format, project_format))
    rlang::abort("No es un proyecto de COMET.", class = "comet_bad_project")
  if (!is.null(proj$dataset) && !valid_project_dataset(proj$dataset))
    rlang::abort("El proyecto no tiene datos v\u00e1lidos.", class = "comet_bad_project")
  if (!is.list(proj$analyses)) proj$analyses <- list()
  proj$analyses <- Filter(is.list, proj$analyses)
  known <- vapply(proj$analyses, function(a) is.character(a$analysis) && length(a$analysis) == 1 &&
                    exists(a$analysis, envir = .registry, inherits = FALSE), TRUE)
  same <- identical(proj$comet_version, as.character(utils::packageVersion("comet")))
  analyses <- lapply(proj$analyses[known], function(a) {
    if (!same || !inherits(a$result, "comet_results") || !valid_project_result(a$result)) a$result <- NULL
    a$options <- if (is.list(a$options)) a$options else list()
    a
  })
  list(dataset = proj$dataset, analyses = analyses,
       unknown = unique(vapply(proj$analyses[!known], function(a) as.character(a$analysis)[1], "")),
       same_version = same, quali = quali_validate(proj$quali), comet_version = proj$comet_version, saved = proj$saved)
}

# ¿Solo datos? Vectores atómicos, listas y NULL, con atributos que también lo
# sean. Se rechazan funciones, entornos (y sus enlaces activos), expresiones,
# símbolos, promesas, punteros externos y objetos S4.
project_plain_data <- function(x, depth = 0L) {
  if (depth > 100L) return(FALSE)
  ok_type <- typeof(x) %in% c("NULL", "logical", "integer", "double", "complex", "character", "raw", "list")
  if (!ok_type || isS4(x)) return(FALSE)
  at <- attributes(x)
  for (a in at) if (!project_plain_data(a, depth + 1L)) return(FALSE)
  if (is.list(x)) for (el in x) if (!project_plain_data(el, depth + 1L)) return(FALSE)
  TRUE
}

# Datos de un proyecto: la estructura mínima que espera COMET (una tabla de
# columnas numéricas o de texto y la descripción de cada variable).
valid_project_dataset <- function(ds) {
  inherits(ds, "comet_dataset") && is.data.frame(ds$data) && is.list(ds$vars) &&
    all(vapply(ds$data, function(x) is.numeric(x) || is.character(x), TRUE)) &&
    identical(names(ds$vars), names(ds$data)) &&
    all(vapply(ds$vars, is.list, TRUE))
}

# Resultados guardados: los gráficos solo pueden ser imágenes incrustadas (no
# direcciones externas, que el navegador cargaría al abrir el proyecto).
valid_project_result <- function(res) {
  if (!is.list(res$items)) return(FALSE)
  all(vapply(res$items, function(it) {
    if (!is.list(it) || !is.character(it$type) || length(it$type) != 1) return(FALSE)
    if (identical(it$type, "plot")) return(is.character(it$src) && length(it$src) == 1 && startsWith(it$src, "data:image/png;base64,"))
    TRUE
  }, TRUE))
}
