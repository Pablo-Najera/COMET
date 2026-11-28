# Conjuntos de datos y tipos de medida ---------------------------------------
#
# Un "comet_dataset" guarda los datos y, aparte, una tabla con la información
# de cada variable (nombre, etiqueta y tipo de medida). Se guarda aparte
# porque los atributos de las columnas se pierden con facilidad al filtrar o
# transformar los datos.
#
# Tipos de medida:
#   continuous  numérica (intervalo o razón)
#   ordinal     categorías ordenadas (factor ordenado)
#   nominal     categorías sin orden (factor)
#   id          identificador; no se usa en los análisis

#' Tipos de medida disponibles
#' @export
measure_types <- function() c("continuous", "ordinal", "nominal", "id")

#' Crea un conjunto de datos de COMET
#'
#' @param data data.frame.
#' @param name Nombre que se mostrará en la interfaz.
#' @param measures Vector con nombres opcional para fijar el tipo de medida
#'   de algunas variables; el resto se deduce.
#' @param labels Vector con nombres opcional con las etiquetas de las
#'   variables.
#' @export
comet_dataset <- function(data, name = "datos", measures = NULL, labels = NULL) {
  data <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  vars <- names(data)
  guessed <- vapply(data, guess_measure, character(1))
  if (!is.null(measures)) guessed[names(measures)] <- measures
  var_labels <- stats::setNames(rep("", length(vars)), vars)
  if (!is.null(labels)) var_labels[names(labels)] <- labels

  ds <- structure(
    list(
      data = data,
      variables = data.frame(
        name = vars, label = unname(var_labels), measure = unname(guessed),
        stringsAsFactors = FALSE
      ),
      name = name
    ),
    class = "comet_dataset"
  )
  for (v in vars) ds$data[[v]] <- coerce_to_measure(ds$data[[v]], guessed[[v]])
  ds
}

#' @export
print.comet_dataset <- function(x, ...) {
  cat("<comet_dataset> ", x$name, ": ", nrow(x$data), " casos, ",
      ncol(x$data), " variables\n", sep = "")
  print(x$variables, row.names = FALSE)
  invisible(x)
}

#' Deduce el tipo de medida de una columna
#' @keywords internal
guess_measure <- function(x) {
  if (is.ordered(x)) return("ordinal")
  if (is.factor(x) || is.logical(x)) return("nominal")
  if (is.numeric(x)) return("continuous")
  if (is.character(x)) {
    values <- x[!is.na(x) & x != ""]
    if (length(values) > 0 && !anyDuplicated(values) && length(values) > 20) {
      return("id")
    }
    return("nominal")
  }
  "nominal"
}

# Convierte una columna a la representación que corresponde a su medida:
# numérica para "continuous", factor para "nominal", factor ordenado para
# "ordinal" y texto para "id".
coerce_to_measure <- function(x, measure) {
  switch(measure,
    continuous = {
      if (is.numeric(x)) return(as.numeric(x))
      values <- as.character(x)
      num <- suppressWarnings(as.numeric(chartr(",", ".", values)))
      bad <- !is.na(values) & values != "" & is.na(num)
      if (any(bad)) {
        stop(errorCondition(
          paste0("Valores no num\u00e9ricos: ", paste(utils::head(unique(values[bad]), 3), collapse = ", ")),
          class = "comet_not_numeric"
        ))
      }
      num
    },
    nominal = {
      if (is.factor(x)) return(factor(x, levels = levels(x), ordered = FALSE))
      factor(x, levels = sort_levels(x))
    },
    ordinal = {
      if (is.factor(x)) return(factor(x, levels = levels(x), ordered = TRUE))
      factor(x, levels = sort_levels(x), ordered = TRUE)
    },
    id = as.character(x),
    stop("Tipo de medida desconocido: ", measure, call. = FALSE)
  )
}

sort_levels <- function(x) {
  values <- unique(x[!is.na(x)])
  if (is.character(values)) values <- values[values != ""]
  as.character(sort(values))
}

#' Cambia el tipo de medida de una variable
#'
#' @param ds Conjunto de datos de COMET.
#' @param variable Nombre de la variable.
#' @param measure Nuevo tipo de medida.
#' @return El conjunto de datos modificado. Si la variable no puede
#'   convertirse (p. ej., texto a continua), se produce un error con la
#'   clase "comet_not_numeric".
#' @export
set_measure <- function(ds, variable, measure) {
  stopifnot(variable %in% names(ds$data), measure %in% measure_types())
  ds$data[[variable]] <- coerce_to_measure(ds$data[[variable]], measure)
  ds$variables$measure[ds$variables$name == variable] <- measure
  ds
}

#' Variables de un tipo de medida
#' @param ds Conjunto de datos de COMET.
#' @param measures Tipos de medida que se buscan.
#' @export
variables_by_measure <- function(ds, measures = measure_types()) {
  ds$variables$name[ds$variables$measure %in% measures]
}
