# Registro de análisis y módulos ---------------------------------------------
#
# Todos los análisis, incluidos los básicos, se dan de alta con
# register_analysis(). Los análisis básicos forman el módulo "base".
#
# Un módulo externo es un paquete de R que contiene el archivo
# inst/comet/module.yaml, por ejemplo:
#
#   name: irt
#   title: {es: "Teoría de respuesta al ítem", en: "Item response theory"}
#   version: 0.1.0
#   register: comet_analyses     # función exportada que devuelve
#                                # una lista de comet_analysis()
#
# Al arrancar, COMET busca los paquetes instalados con ese archivo y añade
# sus análisis a los menús. Detalles en dev-docs/modulos.md.

.registry <- new.env(parent = emptyenv())

#' Define un análisis
#'
#' @param id Identificador único (letras, números y guion bajo).
#' @param title Título (por idioma o clave de traducción).
#' @param menu Grupo del menú en el que aparece. Los grupos básicos son
#'   "explore", "ttests", "anova", "regression", "frequencies", "factor" y
#'   "reliability". Un módulo puede crear grupos nuevos.
#' @param options Lista de opciones creadas con `opt_*()`.
#' @param run Función `function(data, options, ctx)` que devuelve un objeto
#'   creado con [results()]. `data` es el data.frame, `options` las opciones
#'   completas y `ctx` una lista con `dataset`, `lang` y `settings`.
#' @param menu_title Título del grupo del menú si es un grupo nuevo.
#' @param order Orden dentro del grupo.
#' @param module Nombre del módulo al que pertenece.
#' @export
comet_analysis <- function(id, title, menu, options, run,
                           menu_title = NULL, order = 100, module = "base") {
  stopifnot(grepl("^[A-Za-z][A-Za-z0-9_]*$", id), is.function(run))
  ids <- vapply(flatten_options(options), `[[`, "", "id")
  if (anyDuplicated(ids)) stop("Opciones repetidas en el an\u00e1lisis ", id, call. = FALSE)
  structure(
    list(id = id, title = title, menu = menu, menu_title = menu_title,
         options = options, run = run, order = order, module = module),
    class = "comet_analysis"
  )
}

#' Da de alta un análisis en el registro
#' @param analysis Objeto creado con [comet_analysis()].
#' @export
register_analysis <- function(analysis) {
  stopifnot(inherits(analysis, "comet_analysis"))
  assign(analysis$id, analysis, envir = .registry)
  invisible(analysis)
}

#' Obtiene un análisis registrado
#' @param id Identificador del análisis.
#' @export
get_analysis <- function(id) {
  if (!exists(id, envir = .registry, inherits = FALSE)) {
    stop("No existe el an\u00e1lisis '", id, "'", call. = FALSE)
  }
  get(id, envir = .registry, inherits = FALSE)
}

#' Análisis registrados
#' @return Lista de análisis, ordenados por grupo y orden.
#' @export
list_analyses <- function() {
  all <- mget(ls(.registry), envir = .registry)
  if (!length(all)) return(list())
  groups <- match(vapply(all, `[[`, "", "menu"), menu_groups())
  groups[is.na(groups)] <- length(menu_groups()) + 1
  all[order(groups, vapply(all, `[[`, 0, "order"))]
}

#' Grupos básicos del menú de análisis, en orden
#' @export
menu_groups <- function() {
  c("explore", "ttests", "anova", "regression", "frequencies", "factor", "reliability")
}

#' Carga los módulos externos instalados
#'
#' @param lib.loc Bibliotecas donde buscar; por defecto, todas.
#' @return Invisiblemente, un data.frame con los módulos cargados y si hubo
#'   errores.
#' @export
load_external_modules <- function(lib.loc = NULL) {
  pkgs <- rownames(utils::installed.packages(lib.loc = lib.loc, noCache = TRUE))
  found <- list()
  for (p in setdiff(pkgs, "comet")) {
    manifest <- system.file("comet", "module.yaml", package = p, lib.loc = lib.loc)
    if (!nzchar(manifest)) next
    status <- tryCatch({
      info <- yaml::read_yaml(manifest)
      fun <- getExportedValue(p, info$register)
      for (a in fun()) {
        a$module <- if (is.null(info$name)) p else info$name
        register_analysis(a)
      }
      "ok"
    }, error = function(e) conditionMessage(e))
    found[[p]] <- data.frame(package = p, status = status, stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, found)
  if (is.null(out)) out <- data.frame(package = character(0), status = character(0))
  invisible(out)
}

#' Ejecuta un análisis
#'
#' Es la misma función que usa la interfaz; permite reproducir cualquier
#' resultado desde la consola de R.
#'
#' @param analysis Identificador del análisis.
#' @param data data.frame o conjunto de datos de COMET.
#' @param options Lista de opciones; las que falten toman su valor por
#'   defecto.
#' @param lang Idioma de los resultados.
#' @param settings Ajustes (decimales, etc.).
#' @examples
#' ds <- example_dataset()
#' run_analysis("descriptives", ds, list(vars = c("edad", "ansiedad_pre")))
#' @export
run_analysis <- function(analysis, data, options = list(), lang = "es",
                         settings = default_settings()) {
  a <- get_analysis(analysis)
  ds <- if (inherits(data, "comet_dataset")) data else comet_dataset(data)
  settings$lang <- lang
  opts <- resolve_options(a, options, ds)
  miss <- missing_required(a, opts, lang)
  if (length(miss)) {
    return(results(note(tr("results.missing_required", lang, options = paste(miss, collapse = ", ")))))
  }
  ctx <- list(dataset = ds, lang = lang, settings = settings)
  out <- tryCatch(
    a$run(ds$data, opts, ctx),
    error = function(e) results(error_message(conditionMessage(e)))
  )
  out$analysis <- a$id
  out$options <- opts
  out
}

#' Sintaxis de R equivalente a un análisis
#' @param analysis Identificador del análisis.
#' @param options Opciones completas (las de un resultado, `r$options`).
#' @param data_name Nombre del objeto de datos en el código.
#' @export
analysis_syntax <- function(analysis, options, data_name = "datos") {
  a <- get_analysis(analysis)
  defaults <- default_options(a)
  changed <- options[!mapply(identical, options[names(defaults)], defaults)]
  args <- if (length(changed)) {
    paste0("list(", paste(names(changed), "=", vapply(changed, deparse_value, ""), collapse = ", "), ")")
  } else "list()"
  paste0("comet::run_analysis(\"", a$id, "\", ", data_name, ", ", args, ")")
}

deparse_value <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")
