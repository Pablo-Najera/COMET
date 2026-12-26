# Registro de análisis, módulos y extensiones --------------------------------
#
# Todos los análisis, incluidos los básicos, se dan de alta con
# register_analysis(). Los de COMET llevan la extensión "base".
#
# Un módulo (comet_module()) es otra cosa: una parte de COMET con su propia
# ventana y su propio manual, como QUALIA. No es un análisis: no tiene opciones
# ni función de cálculo.
#
# Una extensión es un paquete de R que añade análisis. Contiene el archivo
# inst/comet/extension.yaml, por ejemplo:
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
#' @param menu Grupo del menú en el que aparece (ver [menu_groups()]). Una
#'   extensión puede crear grupos nuevos.
#' @param options Lista de opciones creadas con `opt_*()`.
#' @param run Función `function(data, options, ctx)` que devuelve un objeto
#'   creado con [results()]. `data` es el data.frame preparado con
#'   [analysis_data()], `options` las opciones completas y `ctx` una lista con
#'   `dataset`, `lang` y `settings`.
#' @param keywords Términos para el buscador: lista por idioma de vectores de
#'   texto, p. ej. `list(es = c("riesgo relativo"), en = c("relative risk"))`.
#' @param area "analysis" (pestaña Análisis) o "visual" (pestaña
#'   Visualización).
#' @param menu_title Título del grupo del menú si es un grupo nuevo.
#' @param order Orden dentro del grupo.
#' @param extension Extensión a la que pertenece (`"base"`: los de COMET).
#' @param status "available" o "planned" (aparece en el menú y en el buscador
#'   como "Próximamente").
#' @param conditions Condiciones para mostrar opciones, como alternativa a
#'   escribir `show_if` en cada una: lista con nombres (identificadores de
#'   las opciones) de funciones `function(v)` (ver [option_visibility()]).
#' @export
comet_analysis <- function(id, title, menu, options = list(), run = NULL,
                           keywords = NULL, area = "analysis",
                           menu_title = NULL, order = 100, extension = "base",
                           status = "available", conditions = NULL) {
  stopifnot(grepl("^[A-Za-z][A-Za-z0-9_]*$", id), area %in% c("analysis", "visual"),
            status %in% c("available", "planned"))
  if (status == "available") stopifnot(is.function(run))
  ids <- vapply(flatten_options(options), `[[`, "", "id")
  if (anyDuplicated(ids)) stop("Opciones repetidas en el an\u00e1lisis ", id, call. = FALSE)
  if (length(conditions)) {
    unknown <- setdiff(names(conditions), ids)
    if (length(unknown)) stop("Condiciones de opciones que no existen en ", id, ": ", paste(unknown, collapse = ", "), call. = FALSE)
    set_cond <- function(opts) lapply(opts, function(o) {
      if (o$type %in% c("section", "group")) o$options <- set_cond(o$options)
      else if (!is.null(conditions[[o$id]])) o$show_if <- conditions[[o$id]]
      o
    })
    options <- set_cond(options)
  }
  structure(
    list(id = id, title = title, menu = menu, menu_title = menu_title,
         options = annotate_option_keys(options), run = run, keywords = keywords, area = area,
         order = order, extension = extension, status = status),
    class = "comet_analysis"
  )
}

# Análisis previsto que aún no está programado: aparece en los menús y en el
# buscador como "Próximamente".
planned <- function(id, title, menu, keywords = NULL, order = 100, area = "analysis") {
  comet_analysis(id, title, menu, keywords = keywords, area = area, order = order, status = "planned")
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
#' @param area "analysis", "visual" o `NULL` (todos).
#' @param available_only Si se devuelven solo los análisis disponibles.
#' @return Lista de análisis, ordenados por grupo y orden.
#' @export
list_analyses <- function(area = NULL, available_only = FALSE) {
  all <- mget(ls(.registry), envir = .registry)
  if (!is.null(area)) all <- Filter(function(a) a$area == area, all)
  if (available_only) all <- Filter(function(a) a$status == "available", all)
  if (!length(all)) return(list())
  groups <- match(vapply(all, `[[`, "", "menu"), names(menu_groups()))
  groups[is.na(groups)] <- length(menu_groups()) + 1
  all[order(groups, vapply(all, `[[`, 0, "order"))]
}

#' Grupos del menú, en orden
#'
#' @return Vector con nombres: el nombre es el identificador del grupo y el
#'   valor, el área a la que pertenece ("analysis" o "visual").
#' @export
menu_groups <- function() {
  c(descriptives = "analysis", ttests = "analysis", anova = "analysis",
    regression = "analysis", frequencies = "analysis", psychometrics = "analysis", sem = "analysis",
    # Previstos: en el desplegable «Próximamente», en este orden.
    mixed = "analysis", clustering = "analysis", classification = "analysis", irt = "analysis", cdm = "analysis",
    single_case = "analysis", state_space = "analysis", meta = "analysis",
    distribution = "visual", relation = "visual", comparison = "visual",
    composition = "visual", evolution = "visual")
}

# Icono de cada grupo del men\u00fa (R/icons.R, inst/app/icons/).
menu_icon <- function(group) {
  icons <- c(descriptives = "table", ttests = "scales", anova = "boxplots",
             regression = "regression", frequencies = "grid-four", psychometrics = "ruler", sem = "sem", irt = "irt-curve", cdm = "cdm-bars",
             clustering = "circles-three", classification = "tree-structure", single_case = "user-focus",
             mixed = "stack", state_space = "wave-sine", meta = "arrows-merge",
             distribution = "chart-bar", relation = "chart-scatter", comparison = "chart-bar-horizontal",
             composition = "chart-pie-slice", evolution = "chart-line")
  if (group %in% names(icons)) icons[[group]] else "puzzle-piece"
}

# Módulos ---------------------------------------------------------------------

#' Define un módulo de COMET
#'
#' Un módulo es una parte del programa con su propia ventana y su propio
#' manual, como QUALIA. Su botón va al final de la cinta de Análisis, separado
#' de los análisis, y también sale en el buscador.
#' @param id Identificador.
#' @param title Nombre, el mismo en todos los idiomas.
#' @param description Qué es, por idioma.
#' @param icon Icono (R/icons.R).
#' @param keywords Palabras clave del buscador, por idioma.
#' @export
comet_module <- function(id, title, description, icon, keywords = NULL) {
  structure(list(id = id, title = title, description = description, icon = icon, keywords = keywords), class = "comet_module")
}

#' Módulos de COMET
#' @return Lista de objetos [comet_module()].
#' @export
list_modules <- function() {
  kw <- function(es, en) list(es = es, en = en)
  list(comet_module(
    "quali", "QUALIA", list(es = "an\u00e1lisis cualitativo", en = "qualitative analysis"), "chat-text",
    kw(c("quali", "cualitativo", "entrevistas", "codificar", "codigos", "categorias", "libro de codigos", "analisis tematico",
       "analisis de contenido", "teoria fundamentada", "grupos focales", "transcripciones", "memos", "nube de palabras",
       "coocurrencias", "atlas.ti", "nvivo", "maxqda"),
       c("quali", "qualitative", "interviews", "coding", "codes", "categories", "codebook", "thematic analysis", "content analysis",
       "grounded theory", "focus groups", "transcripts", "memos", "word cloud", "co-occurrence", "atlas.ti", "nvivo",
       "maxqda"))))
}

#' Carga las extensiones instaladas
#'
#' Una extensión es un paquete de R que añade análisis a COMET.
#' @param lib.loc Bibliotecas donde buscar; por defecto, todas.
#' @return Invisiblemente, un data.frame con las extensiones cargadas y si hubo
#'   errores.
#' @export
load_extensions <- function(lib.loc = NULL) {
  pkgs <- rownames(utils::installed.packages(lib.loc = lib.loc, noCache = TRUE))
  found <- list()
  for (p in setdiff(pkgs, "comet")) {
    manifest <- system.file("comet", "extension.yaml", package = p, lib.loc = lib.loc)
    if (!nzchar(manifest)) next
    status <- tryCatch({
      info <- yaml::read_yaml(manifest)
      fun <- getExportedValue(p, info$register)
      for (a in fun()) {
        a$extension <- if (is.null(info$name)) p else info$name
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
  if (a$status != "available") {
    return(results(note(tr("results.planned", lang))))
  }
  ds <- if (inherits(data, "comet_dataset")) data else comet_dataset(data)
  settings$lang <- lang
  opts <- resolve_options(a, options, ds)
  miss <- missing_required(a, opts, lang)
  # Lo que no se ve (show_if) no se aplica: vuelve a su valor por defecto.
  opts <- apply_visibility(a, opts)
  if (length(miss)) {
    return(results(note(tr("results.missing_required", lang, options = paste(miss, collapse = ", ")))))
  }
  # Filtro: los análisis usan solo los casos que lo cumplen; se indica en una
  # nota al principio de los resultados.
  kept <- NULL
  if (filter_active(ds)) {
    kept <- tryCatch(filter_rows(ds), error = function(e) e)
    if (inherits(kept, "error"))
      return(results(error_message(tr("results.filter_error", lang, error = conditionMessage(kept)))))
    ds$data <- ds$data[kept, , drop = FALSE]
    rownames(ds$data) <- NULL
  }
  # Los análisis se ejecutan sobre una vista en la que las variables se llaman
  # con su nombre para los resultados, de modo que este aparece siempre en las
  # tablas, figuras e informes; en las opciones se sigue usando el nombre.
  old <- with_style(settings)
  on.exit(options(old), add = TRUE)
  # Estilo de los gráficos: tema y paletas de todos los gráficos del análisis.
  style <- clean_plot_style(settings$plot_style)
  old_style <- options(comet.plot_style = style,
    ggplot2.discrete.colour = function(...) palette_scale("colour", style$palette, ...),
    ggplot2.discrete.fill = function(...) palette_scale("fill", style$palette, ...))
  on.exit(options(old_style), add = TRUE)
  restore_text <- set_text_defaults(style)
  on.exit(restore_text(), add = TRUE)
  view <- display_view(ds)
  vopts <- display_options(a, opts, view$map)
  # raw_options: las opciones sin traducir a los nombres para los resultados
  # (p. ej., para comparar la clave de lo estimado en SEM).
  ctx <- list(dataset = view$ds, lang = lang, settings = settings, raw_options = opts)
  # Tamaños de los gráficos elegidos arrastrando la esquina (ver result_plot()).
  pc <- new.env(parent = emptyenv()); pc$n <- 0L; pc$sizes <- options[[".plot_sizes"]] %||% list()
  old_pc <- base::options(comet.plot_ctx = pc)
  on.exit(base::options(old_pc), add = TRUE)
  shapiro_state$large <- FALSE
  out <- tryCatch(
    a$run(analysis_data(view$ds), vopts, ctx),
    # Con options(comet.debug = TRUE), el mensaje incluye la llamada que falló.
    error = function(e) results(error_message(paste0(conditionMessage(e), if (isTRUE(getOption("comet.debug")))
      paste0(" [", paste(utils::head(deparse(conditionCall(e)), 3), collapse = " "), "]"))))
  )
  # Las variables que se guardan en los datos llevan el nombre (no el de los
  # resultados): prefijo + nombre de la variable de origen.
  if (length(out$save)) {
    back <- stats::setNames(names(view$map), view$map)
    names(out$save) <- vapply(names(out$save), function(nm) {
      sv <- out$save[[nm]]
      if (!is.null(sv$source) && sv$source %in% names(back)) paste0(sv$prefix, back[[sv$source]]) else nm
    }, "")
  }
  # El informe APA es opcional en todos los análisis y, si se pide, se reúne
  # al final de todos los resultados.
  texts <- unlist(lapply(out$items, function(it) {
    if (it$type == "report") localize(it$text, lang)
    else if (it$type == "table" && !is.null(it$report)) localize(it$report$text, lang)
  }))
  out$items <- Filter(function(it) it$type != "report", out$items)
  out$items <- lapply(out$items, function(it) { if (it$type == "table") it$report <- NULL; it })
  if (isTRUE(shapiro_state$large)) {
    out$items <- c(out$items, list(note(tr("results.shapiro_large", lang))))
    out$refs <- c(out$refs, "royston1995")
  }
  if (isTRUE(opts$apa_report) && length(texts)) out$items <- c(out$items, list(apa_report(texts)))
  # Con el informe APA, sus referencias (procedimientos y paquetes), al final.
  ok <- !any(vapply(out$items, `[[`, "", "type") == "error")
  if (isTRUE(opts$apa_report) && ok)
    out$items <- c(out$items, list(references_item(a$id, opts, out$refs, lang)))
  # Los paquetes de R usados, siempre al final, en su recuadro (Pablo, 17-12).
  if (ok && length(out$items)) out$items <- c(out$items, list(credits_item(a$id, opts, out$pkgs, lang)))
  out$items <- lapply(out$items, singular_notes)
  if (!is.null(kept)) {
    out$items <- c(list(note(tr("results.filter_note", lang, condition = gsub("*", "\\*", ds$filter$condition, fixed = TRUE),
                                n = sum(kept), total = length(kept)))), out$items)
    # Las variables que se guardan tienen un valor por caso de la base
    # completa (los excluidos por el filtro, sin valor).
    out$save <- lapply(out$save, function(sv) {
      if (length(sv$values) == sum(kept)) {
        full <- if (is.numeric(sv$values)) rep(NA_real_, length(kept)) else rep(NA_character_, length(kept))
        full[kept] <- sv$values
        sv$values <- full
      }
      sv
    })
  }
  out$analysis <- a$id
  out$options <- opts
  out
}

# Concordancia en singular de las notas de casos excluidos ("Se excluyen 1
# casos" -> "Se excluye 1 caso"; "1 cases ... are excluded" -> "1 case ... is
# excluded").
singular_text <- function(x) {
  if (!is.character(x)) return(x)
  x <- gsub("Se excluyen 1 casos que no pertenecen a los grupos comparados o tienen", "Se excluye 1 caso que no pertenece a los grupos comparados o tiene", x, fixed = TRUE)
  x <- gsub("Se excluyen 1 casos", "Se excluye 1 caso", x, fixed = TRUE)
  gsub("(^|[^0-9.,])1 cases([^.]*?) are excluded", "\\11 case\\2 is excluded", x, perl = TRUE)
}
singular_notes <- function(it) {
  if (!is.null(it$notes)) it$notes <- lapply(it$notes, function(n) if (is.list(n)) lapply(n, singular_text) else singular_text(n))
  if (it$type == "note" && !is.null(it$text)) it$text <- if (is.list(it$text)) lapply(it$text, singular_text) else singular_text(it$text)
  it
}

# Traduce a nombres para los resultados los valores de las opciones que son
# variables (de tipo variables o pick).
display_options <- function(a, opts, map) {
  if (all(names(map) == map)) return(opts)
  for (o in flatten_options(a$options)) {
    if (o$type %in% c("variables", "pick") && length(opts[[o$id]])) {
      # También los componentes de las interacciones ("a \u00d7 b") y de las
      # parejas de variables ("a \u2013 b").
      opts[[o$id]] <- vapply(as.character(opts[[o$id]]), function(x) {
        pairs <- strsplit(x, " \u2013 ", fixed = TRUE)[[1]]
        pairs <- vapply(pairs, function(y) {
          parts <- strsplit(y, " \u00d7 ", fixed = TRUE)[[1]]
          hit <- parts %in% names(map)
          parts[hit] <- map[parts[hit]]
          paste(parts, collapse = " \u00d7 ")
        }, "", USE.NAMES = FALSE)
        paste(pairs, collapse = " \u2013 ")
      }, "", USE.NAMES = FALSE)
    } else if (o$type == "paths" && length(opts[[o$id]])) {
      tr_name <- function(x) ifelse(x %in% names(map), map[x], x)
      opts[[o$id]] <- lapply(opts[[o$id]], function(p) { p$from <- unname(tr_name(p$from)); p$to <- unname(tr_name(p$to)); p })
    } else if (o$type == "subscales" && length(opts[[o$id]])) {
      opts[[o$id]] <- lapply(opts[[o$id]], function(s) {
        hit <- s$items %in% names(map)
        s$items[hit] <- map[s$items[hit]]
        s
      })
    }
  }
  opts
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
