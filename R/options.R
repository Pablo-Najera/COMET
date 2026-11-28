# Especificación de opciones de los análisis --------------------------------
#
# Cada análisis declara sus opciones con estas funciones. A partir de la
# declaración, COMET construye el panel de opciones, calcula los valores por
# defecto y comprueba que las opciones obligatorias estén completas. Así, un
# análisis nuevo no necesita programar su propia interfaz.
#
# Los textos (`label`) pueden ser una lista por idioma
# (list(es = "...", en = "...")) o una clave de traducción.

new_option <- function(type, id, label, ...) {
  stopifnot(is.character(id), length(id) == 1, grepl("^[A-Za-z][A-Za-z0-9_]*$", id))
  structure(list(type = type, id = id, label = label, ...), class = "comet_option")
}

#' Selector de variables
#'
#' @param measures Tipos de medida admitidos.
#' @param multiple Si se pueden elegir varias variables.
#' @param required Si el análisis necesita al menos una variable aquí.
#' @param id Identificador de la opción (letras, números y guion bajo).
#' @param label Etiqueta (por idioma o clave de traducción).
#' @export
opt_variables <- function(id, label, measures = c("continuous", "ordinal", "nominal"),
                          multiple = TRUE, required = TRUE) {
  stopifnot(all(measures %in% measure_types()))
  new_option("variables", id, label, measures = measures,
             multiple = multiple, required = required,
             default = character(0))
}

#' Casilla de verificación
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @export
opt_checkbox <- function(id, label, default = FALSE) {
  new_option("checkbox", id, label, default = isTRUE(default))
}

#' Elección entre varias alternativas
#'
#' @param choices Lista con nombres: el nombre es el valor interno y el
#'   contenido, la etiqueta (por idioma o clave de traducción).
#' @inheritParams opt_variables
#' @param default Valor por defecto (uno de los nombres de `choices`).
#' @export
opt_choice <- function(id, label, choices, default = names(choices)[1]) {
  stopifnot(!is.null(names(choices)), default %in% names(choices))
  new_option("choice", id, label, choices = choices, default = default)
}

#' Valor numérico
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @param min,max Límites admitidos.
#' @param step Incremento de las flechas del control.
#' @export
opt_number <- function(id, label, default, min = -Inf, max = Inf, step = NA) {
  new_option("number", id, label, default = default, min = min, max = max, step = step)
}

#' Grupo de opciones plegable
#'
#' @param open Si el grupo aparece desplegado al abrir el análisis.
#' @param label Título del grupo.
#' @param ... Opciones del grupo.
#' @export
opt_section <- function(label, ..., open = FALSE) {
  structure(list(type = "section", label = label, options = list(...), open = open),
            class = "comet_option")
}

# Lista plana de opciones (sin secciones).
flatten_options <- function(options) {
  out <- list()
  for (o in options) {
    if (identical(o$type, "section")) out <- c(out, flatten_options(o$options))
    else out[[length(out) + 1]] <- o
  }
  out
}

#' Valores por defecto de las opciones de un análisis
#' @param analysis Análisis (objeto o identificador).
#' @export
default_options <- function(analysis) {
  if (is.character(analysis)) analysis <- get_analysis(analysis)
  opts <- flatten_options(analysis$options)
  stats::setNames(lapply(opts, `[[`, "default"), vapply(opts, `[[`, "", "id"))
}

# Completa las opciones con los valores por defecto y limpia los selectores
# de variables (quita variables que ya no existen o tienen otra medida).
resolve_options <- function(analysis, values, dataset = NULL) {
  out <- default_options(analysis)
  for (o in flatten_options(analysis$options)) {
    v <- values[[o$id]]
    if (is.null(v)) next
    if (o$type == "variables") {
      v <- as.character(v)
      if (!is.null(dataset)) v <- intersect(v, variables_by_measure(dataset, o$measures))
      if (!o$multiple) v <- utils::head(v, 1)
    } else if (o$type == "checkbox") {
      v <- isTRUE(v)
    } else if (o$type == "number") {
      v <- suppressWarnings(as.numeric(v))
      if (length(v) != 1 || is.na(v)) v <- o$default
      v <- min(max(v, o$min), o$max)
    } else if (o$type == "choice") {
      if (!v %in% names(o$choices)) v <- o$default
    }
    out[[o$id]] <- v
  }
  out
}

# Opciones obligatorias sin completar (devuelve sus etiquetas).
missing_required <- function(analysis, values, lang = "es") {
  opts <- flatten_options(analysis$options)
  miss <- vapply(opts, function(o) {
    identical(o$type, "variables") && isTRUE(o$required) && length(values[[o$id]]) == 0
  }, logical(1))
  vapply(opts[miss], function(o) localize(o$label, lang), character(1))
}
