# Conjuntos de datos -----------------------------------------------------------
#
# Un "comet_dataset" guarda los datos tal como se introducen (los códigos) y,
# aparte, la información de cada variable, como en SPSS:
#
#   name     nombre
#   label    descripción
#   measure  nivel de medida: continuous, ordinal, nominal o id
#   type     tipo de los valores guardados: "numeric" o "text"
#   values   etiquetas de valores: data.frame(value, label). Su orden es
#            también el orden de las categorías.
#   missing  valores definidos como perdidos (p. ej., 99 o -9)
#   decimals decimales con que se muestra en la hoja (NA: tal como está). Solo
#            cambia la presentación: el valor se guarda completo.
#
# Los análisis no usan los códigos directamente, sino analysis_data(), que
# convierte los perdidos en NA y las variables categóricas en factores con
# sus etiquetas. Así, cambiar el nivel de medida o las etiquetas nunca altera
# los datos introducidos.

#' Niveles de medida disponibles
#' @export
measure_types <- function() c("continuous", "ordinal", "nominal", "id")

new_variable <- function(name, type = "numeric", measure = "continuous", label = "",
                         values = NULL, missing = character(0), display = "", decimals = NA_integer_) {
  if (is.null(values)) values <- data.frame(value = character(0), label = character(0))
  list(name = name, label = label, measure = measure, type = type,
       values = values, missing = as.character(missing), display = display, decimals = decimals)
}

# Decimales observados en unos valores (como mucho, `max`).
observed_decimals <- function(x, max = 6L) {
  x <- x[is.finite(x)]
  if (!length(x)) return(0L)
  for (d in 0:max) if (all(abs(round(x, d) - x) < 1e-9 * pmax(1, abs(x)))) return(as.integer(d))
  as.integer(max)
}

#' Decimales con que se muestra una variable en la hoja
#'
#' Solo cambia la presentación en la hoja de datos: el valor se guarda y se
#' analiza completo.
#' @inheritParams set_measure
#' @param decimals Número de decimales (0 a 10); `NA`, tal como está guardado.
#' @export
set_decimals <- function(ds, variable, decimals) {
  check_var(ds, variable)
  d <- suppressWarnings(as.integer(decimals))
  if (length(d) != 1 || (!is.na(d) && (d < 0 || d > 10)))
    stop(errorCondition("Decimales entre 0 y 10", class = "comet_bad_decimals"))
  ds$vars[[variable]]$decimals <- d
  ds
}

#' Nombre de una variable para los resultados
#'
#' Cada variable tiene un nombre (el que se usa en las opciones de los
#' análisis), un nombre para los resultados (el que aparece en tablas,
#' figuras e informes; por defecto, el nombre) y una descripción.
#' @inheritParams set_measure
#' @param variables Nombres de las variables.
#' @return Vector con el nombre para los resultados de cada variable.
#' @export
display_name <- function(ds, variables) {
  vapply(variables, function(v) {
    d <- ds$vars[[v]]$display
    if (is.null(d) || !nzchar(trimws(d))) v else trimws(d)
  }, "", USE.NAMES = FALSE)
}

#' Cambia el nombre para los resultados de una variable
#'
#' @inheritParams set_measure
#' @param display Nombre para los resultados; vacío vuelve al nombre.
#' @export
set_display_name <- function(ds, variable, display) {
  check_var(ds, variable)
  display <- trimws(as.character(display))
  ds$vars[[variable]]$display <- if (identical(display, variable)) "" else display
  ds
}

# Copia del conjunto de datos con las variables renombradas con su nombre para
# los resultados (sin repetir nombres). Devuelve también la correspondencia.
display_view <- function(ds) {
  orig <- names(ds$vars)
  disp <- make.unique(display_name(ds, orig), sep = " ")
  if (identical(disp, orig)) return(list(ds = ds, map = stats::setNames(orig, orig)))
  names(ds$data) <- disp
  names(ds$vars) <- disp
  for (i in seq_along(disp)) ds$vars[[i]]$name <- disp[i]
  list(ds = ds, map = stats::setNames(disp, orig))
}

#' Crea un conjunto de datos de COMET
#'
#' Los factores se guardan como texto, con sus niveles como etiquetas de
#' valores (que conservan el orden de las categorías).
#'
#' @param data data.frame.
#' @param name Nombre que se mostrará en la interfaz.
#' @param measures Vector con nombres opcional para fijar el nivel de medida
#'   de algunas variables; el resto se deduce.
#' @param labels Vector con nombres opcional con las descripciones de las
#'   variables.
#' @export
comet_dataset <- function(data, name = "datos", measures = NULL, labels = NULL) {
  data <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  names(data) <- make_unique_names(names(data))
  vars <- list()
  for (v in names(data)) {
    x <- data[[v]]
    measure <- guess_measure(x)
    values <- NULL
    if (is.factor(x)) {
      values <- data.frame(value = levels(x), label = levels(x))
      x <- as.character(x)
    } else if (is.logical(x)) {
      x <- as.character(x)
    } else if (inherits(x, c("Date", "POSIXt"))) {
      x <- format(x)
    }
    if (is.numeric(x)) x <- as.numeric(x) else x <- as.character(x)
    data[[v]] <- x
    vars[[v]] <- new_variable(v, if (is.numeric(x)) "numeric" else "text", measure, values = values,
                              decimals = if (is.numeric(x)) observed_decimals(x) else NA_integer_)
  }
  ds <- structure(list(data = data, vars = vars, name = name), class = "comet_dataset")
  for (v in names(measures)) ds <- set_measure(ds, v, measures[[v]])
  for (v in names(labels)) ds$vars[[v]]$label <- as.character(labels[[v]])
  ds
}

make_unique_names <- function(x) {
  x[is.na(x) | !nzchar(trimws(x))] <- "V"
  make.unique(trimws(x), sep = "_")
}

#' @export
print.comet_dataset <- function(x, ...) {
  cat("<comet_dataset> ", x$name, ": ", nrow(x$data), " casos, ",
      ncol(x$data), " variables\n", sep = "")
  print(variables_table(x), row.names = FALSE)
  invisible(x)
}

#' Tabla resumen de las variables
#' @param ds Conjunto de datos de COMET.
#' @export
variables_table <- function(ds) {
  data.frame(
    name = names(ds$vars),
    label = vapply(ds$vars, `[[`, "", "label"),
    measure = vapply(ds$vars, `[[`, "", "measure"),
    type = vapply(ds$vars, `[[`, "", "type"),
    n_labels = vapply(ds$vars, function(v) nrow(v$values), 0L),
    missing = vapply(ds$vars, function(v) paste(v$missing, collapse = ", "), ""),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

guess_measure <- function(x) {
  if (is.ordered(x)) return("ordinal")
  if (is.factor(x) || is.logical(x)) return("nominal")
  if (is.numeric(x)) return("continuous")
  values <- x[!is.na(x) & x != ""]
  if (length(values) > 20 && !anyDuplicated(values)) return("id")
  "nominal"
}

#' Variables de uno o varios niveles de medida
#' @param ds Conjunto de datos de COMET.
#' @param measures Niveles de medida que se buscan.
#' @export
variables_by_measure <- function(ds, measures = measure_types()) {
  names(ds$vars)[vapply(ds$vars, function(v) v$measure %in% measures, logical(1))]
}

# Valores de una variable listos para analizar.
variable_for_analysis <- function(x, v) {
  # Las conversiones a texto se hacen sobre los valores distintos (pocos), no
  # sobre cada caso: con 50 000 casos, as.character() de cada variable
  # categórica tardaba ~40 ms y el análisis entero varios segundos.
  if (length(v$missing)) {
    ux <- unique(x)
    x[x %in% ux[as.character(ux) %in% v$missing]] <- NA
  }
  if (is.character(x)) x[!is.na(x) & !nzchar(trimws(x))] <- NA
  switch(v$measure,
    continuous = as.numeric(x),
    id = as.character(x),
    {
      ux <- unique(x)
      ucodes <- as.character(ux)
      present <- ucodes[!is.na(ucodes)]
      extra <- setdiff(present, v$values$value)
      extra <- if (v$type == "numeric") extra[order(as.numeric(extra))] else sort(extra)
      labelled <- v$values[!v$values$value %in% v$missing, , drop = FALSE]
      levels_code <- c(labelled$value, extra)
      levels_label <- c(labelled$label, extra)
      # Si varias etiquetas coinciden, se conservan como una sola categoría.
      f <- factor(levels_label[match(ucodes, levels_code)][match(x, ux)], levels = unique(levels_label))
      if (v$measure == "ordinal") factor(f, levels = levels(f), ordered = TRUE) else f
    }
  )
}

#' Datos preparados para los análisis
#'
#' Convierte los valores perdidos definidos por el usuario en `NA`, las
#' variables continuas en numéricas y las categóricas en factores con sus
#' etiquetas.
#' @param ds Conjunto de datos de COMET.
#' @export
analysis_data <- function(ds) {
  out <- ds$data
  for (v in names(ds$vars)) out[[v]] <- variable_for_analysis(ds$data[[v]], ds$vars[[v]])
  out
}

# Edición de variables ---------------------------------------------------------

check_var <- function(ds, variable) {
  if (!variable %in% names(ds$vars)) {
    stop(errorCondition(paste0("No existe la variable '", variable, "'"), class = "comet_no_variable"))
  }
}

# Convierte texto en números aceptando coma decimal. Devuelve NA en los
# valores que no son números (y en los vacíos).
parse_numbers <- function(x) {
  x <- trimws(as.character(x))
  suppressWarnings(as.numeric(chartr(",", ".", x)))
}

#' Cambia el nivel de medida de una variable
#'
#' Los datos no se modifican. Para que una variable sea continua, sus valores
#' tienen que ser números; si están guardados como texto pero todos son
#' números, se convierten.
#'
#' @param ds Conjunto de datos de COMET.
#' @param variable Nombre de la variable.
#' @param measure Nuevo nivel de medida.
#' @return El conjunto de datos modificado. Si la variable contiene valores
#'   que no son números y se pide "continuous", error de clase
#'   "comet_not_numeric".
#' @export
set_measure <- function(ds, variable, measure) {
  check_var(ds, variable)
  stopifnot(measure %in% measure_types())
  v <- ds$vars[[variable]]
  if (measure == "continuous" && v$type == "text") {
    x <- ds$data[[variable]]
    num <- parse_numbers(x)
    filled <- !is.na(x) & nzchar(trimws(x)) & !(x %in% v$missing)
    bad <- filled & is.na(num)
    if (any(bad)) {
      stop(errorCondition(
        paste0("Valores no num\u00e9ricos: ", paste(utils::head(unique(x[bad]), 3), collapse = ", ")),
        class = "comet_not_numeric"
      ))
    }
    keep_missing <- !is.na(x) & x %in% v$missing
    num[keep_missing] <- parse_numbers(x[keep_missing])
    ds$data[[variable]] <- num
    ds$vars[[variable]]$type <- "numeric"
  }
  ds$vars[[variable]]$measure <- measure
  ds
}

#' Cambia el nombre de una variable
#' @inheritParams set_measure
#' @param new_name Nuevo nombre (no vacío y no repetido).
#' @export
rename_variable <- function(ds, variable, new_name) {
  check_var(ds, variable)
  new_name <- trimws(new_name)
  if (!nzchar(new_name)) stop(errorCondition("Nombre vac\u00edo", class = "comet_bad_name"))
  if (new_name != variable && new_name %in% names(ds$vars)) {
    stop(errorCondition("Nombre repetido", class = "comet_bad_name"))
  }
  i <- match(variable, names(ds$vars))
  names(ds$data)[i] <- new_name
  names(ds$vars)[i] <- new_name
  ds$vars[[i]]$name <- new_name
  # Las variables calculadas y el filtro que la usan pasan a usar el nombre
  # nuevo.
  for (v in names(ds$vars)) {
    d <- ds$vars[[v]]$derive
    if (is.null(d)) next
    if (identical(d$type, "compute")) d$formula <- rename_in_formula(d$formula, variable, new_name)
    else if (identical(d$source, variable)) d$source <- new_name
    ds$vars[[v]]$derive <- d
  }
  if (!is.null(ds$filter)) {
    ds$filter$condition <- rename_in_formula(ds$filter$condition, variable, new_name)
    ds$filter$rows <- lapply(ds$filter$rows, function(r) { if (identical(r$var, variable)) r$var <- new_name; r })
  }
  if (identical(ds$weight$var, variable)) ds$weight$var <- new_name
  if (!is.null(ds$split)) ds$split$vars[ds$split$vars == variable] <- new_name
  ds
}

#' Cambia la descripción, las etiquetas de valores o los valores perdidos
#'
#' @inheritParams set_measure
#' @param label Descripción de la variable.
#' @param values data.frame con columnas `value` y `label`; su orden define el
#'   orden de las categorías. Se ignoran las filas sin valor.
#' @param missing Valores que se tratan como perdidos.
#' @export
set_variable_info <- function(ds, variable, label = NULL, values = NULL, missing = NULL) {
  check_var(ds, variable)
  if (!is.null(label)) ds$vars[[variable]]$label <- as.character(label)
  if (!is.null(values)) {
    values <- data.frame(value = trimws(as.character(values$value)),
                         label = as.character(values$label), stringsAsFactors = FALSE)
    values <- values[nzchar(values$value), , drop = FALSE]
    values <- values[!duplicated(values$value), , drop = FALSE]
    if (ds$vars[[variable]]$type == "numeric") {
      num <- parse_numbers(values$value)
      if (anyNA(num)) {
        stop(errorCondition("Los valores de esta variable son num\u00e9ricos", class = "comet_not_numeric"))
      }
      values$value <- as.character(num)
    }
    values$label[is.na(values$label) | !nzchar(values$label)] <- values$value[is.na(values$label) | !nzchar(values$label)]
    rownames(values) <- NULL
    ds$vars[[variable]]$values <- values
  }
  if (!is.null(missing)) {
    missing <- trimws(as.character(missing))
    missing <- unique(missing[nzchar(missing)])
    if (ds$vars[[variable]]$type == "numeric") {
      num <- parse_numbers(missing)
      if (anyNA(num)) {
        stop(errorCondition("Los valores de esta variable son num\u00e9ricos", class = "comet_not_numeric"))
      }
      missing <- as.character(num)
    }
    ds$vars[[variable]]$missing <- missing
  }
  ds
}

#' Añade una variable vacía
#' @inheritParams set_measure
#' @param name Nombre; si es `NULL`, se genera uno ("V1", "V2"...).
#' @param after Posición tras la que se inserta (por defecto, al final).
#' @export
add_variable <- function(ds, name = NULL, measure = "continuous", after = length(ds$vars)) {
  if (is.null(name)) {
    i <- length(ds$vars) + 1
    repeat { name <- paste0("V", i); if (!name %in% names(ds$vars)) break; i <- i + 1 }
  }
  if (name %in% names(ds$vars)) stop(errorCondition("Nombre repetido", class = "comet_bad_name"))
  type <- if (measure == "continuous") "numeric" else "text"
  col <- if (type == "numeric") rep(NA_real_, nrow(ds$data)) else rep(NA_character_, nrow(ds$data))
  new_data <- ds$data
  new_data[[name]] <- col
  order <- append(names(ds$data), name, after = after)
  ds$data <- new_data[order]
  ds$vars[[name]] <- new_variable(name, type, measure)
  ds$vars <- ds$vars[order]
  ds
}

#' Elimina variables
#' @inheritParams set_measure
#' @param variables Nombres de las variables.
#' @export
remove_variables <- function(ds, variables) {
  keep <- setdiff(names(ds$vars), variables)
  ds$data <- ds$data[keep]
  ds$vars <- ds$vars[keep]
  # La ponderación o la segmentación que las usaba deja de aplicarse.
  if (!is.null(ds$weight) && !ds$weight$var %in% keep) ds$weight <- NULL
  if (!is.null(ds$split) && !all(ds$split$vars %in% keep)) ds$split <- NULL
  ds
}

#' Añade casos vacíos al final
#' @inheritParams set_measure
#' @param n Número de casos.
#' @export
add_rows <- function(ds, n = 1) {
  if (n < 1) return(ds)
  empty <- ds$data[rep(NA_integer_, n), , drop = FALSE]
  rownames(empty) <- NULL
  ds$data <- rbind(ds$data, empty)
  rownames(ds$data) <- NULL
  ds
}

#' Inserta casos vacíos
#' @inheritParams set_measure
#' @param at Posición en la que se insertan (los casos desde `at` bajan).
#' @param n Número de casos.
#' @export
insert_rows <- function(ds, at, n = 1) {
  at <- max(1, min(at, nrow(ds$data) + 1))
  idx <- c(seq_len(at - 1), rep(NA_integer_, n), if (at <= nrow(ds$data)) at:nrow(ds$data))
  ds$data <- ds$data[idx, , drop = FALSE]
  rownames(ds$data) <- NULL
  ds
}

#' Elimina casos
#' @inheritParams set_measure
#' @param rows Números de fila.
#' @export
remove_rows <- function(ds, rows) {
  rows <- rows[rows >= 1 & rows <= nrow(ds$data)]
  if (length(rows)) ds$data <- ds$data[-rows, , drop = FALSE]
  rownames(ds$data) <- NULL
  ds
}

#' Cambia el valor de una celda
#'
#' El texto se interpreta según el tipo de la variable: en las numéricas se
#' admite coma decimal. Si se escribe texto en una variable numérica que no
#' es continua, la variable pasa a guardarse como texto; si es continua, se
#' produce un error de clase "comet_not_numeric"; en una variable calculada,
#' de clase "comet_derived_variable". Una fila mayor que el
#' número de casos añade los casos necesarios.
#'
#' @inheritParams set_measure
#' @param row Número de fila.
#' @param value Texto introducido; vacío para dejar la celda sin valor.
#' @export
set_cell <- function(ds, row, variable, value) {
  check_var(ds, variable)
  if (!is.null(ds$vars[[variable]]$derive))
    stop(errorCondition(paste0("La variable '", variable, "' se calcula: no se puede editar"), class = "comet_derived_variable"))
  if (row > nrow(ds$data)) ds <- add_rows(ds, row - nrow(ds$data))
  v <- ds$vars[[variable]]
  value <- if (is.null(value) || is.na(value)) "" else trimws(as.character(value))
  if (v$type == "numeric") {
    if (!nzchar(value)) {
      ds$data[[variable]][row] <- NA_real_
      return(ds)
    }
    num <- parse_numbers(value)
    if (!is.na(num)) {
      ds$data[[variable]][row] <- num
      return(ds)
    }
    if (v$measure == "continuous") {
      stop(errorCondition(paste0("Valor no num\u00e9rico: ", value), class = "comet_not_numeric"))
    }
    ds$data[[variable]] <- as.character(ds$data[[variable]])
    ds$vars[[variable]]$type <- "text"
  }
  ds$data[[variable]][row] <- if (nzchar(value)) value else NA_character_
  ds
}

#' Categorías de una variable, tal como las ven los análisis
#' @inheritParams set_measure
#' @export
variable_levels <- function(ds, variable) {
  check_var(ds, variable)
  x <- variable_for_analysis(ds$data[[variable]], ds$vars[[variable]])
  if (is.factor(x)) levels(x) else as.character(sort(unique(x[!is.na(x)])))
}
