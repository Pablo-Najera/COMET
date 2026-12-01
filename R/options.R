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
#' @param help Texto de ayuda opcional, que se muestra bajo la opción.
#' @export
opt_variables <- function(id, label, measures = c("continuous", "ordinal", "nominal"),
                          multiple = TRUE, required = TRUE, help = NULL) {
  stopifnot(all(measures %in% measure_types()))
  new_option("variables", id, label, measures = measures,
             multiple = multiple, required = required,
             default = character(0), help = help)
}

#' Selector de categorías de otra variable
#'
#' Muestra las categorías de la variable elegida en otra opción (p. ej.,
#' elegir los dos grupos que se comparan).
#' @inheritParams opt_variables
#' @param of Identificador de la opción de variables de la que se toman las
#'   categorías.
#' @param max Número máximo de categorías que se pueden elegir.
#' @export
opt_levels <- function(id, label, of, max = 2, help = NULL) {
  new_option("levels", id, label, of = of, max = max, default = character(0), help = help)
}

#' Selector de elementos que dependen de otras opciones
#'
#' Ofrece como opciones lo que devuelve `choices(values)`, calculado a partir
#' de los valores actuales de otras opciones (p. ej., los factores elegidos en
#' un ANOVA, para el eje de un gráfico o las comparaciones post hoc).
#' @inheritParams opt_variables
#' @param of Identificadores de las opciones de las que depende.
#' @param choices Función de los valores de las opciones que devuelve un
#'   vector de texto con los elementos que se pueden elegir.
#' @param max Número máximo de elementos que se pueden elegir.
#' @param placeholder Texto cuando no hay nada elegido.
#' @export
opt_pick <- function(id, label, of, choices, max = Inf, placeholder = NULL, help = NULL) {
  new_option("pick", id, label, of = of, choices = choices, max = max, default = character(0),
             placeholder = placeholder, help = help)
}

#' Subescalas de una escala
#'
#' Permite agrupar los elementos elegidos en otra opción (p. ej., los ítems)
#' en subescalas con nombre. El valor es una lista de subescalas, cada una con
#' `name` (texto) e `items` (vector de texto). Vacía: una sola escala.
#' @inheritParams opt_variables
#' @param of Identificador de la opción de variables cuyos elementos se
#'   reparten.
#' @param add_label Texto del botón para añadir una fila (por defecto,
#'   "Añadir subescala").
#' @export
opt_subscales <- function(id, label, of, help = NULL, add_label = NULL) {
  new_option("subscales", id, label, of = of, default = list(), help = help, add_label = add_label)
}

# Normaliza el valor de unas subescalas (lista o JSON enviado por el
# navegador): lista de list(name, items), sin las filas vacías y solo con
# elementos disponibles.
normalize_subscales <- function(v, available = NULL) {
  if (is.character(v)) {
    v <- if (length(v) && nzchar(v[1])) tryCatch(jsonlite::fromJSON(v[1], simplifyVector = FALSE), error = function(e) list())
         else list()
  }
  if (!is.list(v)) return(list())
  out <- lapply(v, function(s) {
    name <- trimws(as.character(if (is.null(s$name)) "" else s$name)[1])
    items <- as.character(unlist(s$items))
    items <- items[nzchar(items)]
    if (!is.null(available)) items <- items[items %in% available]
    list(name = if (is.na(name)) "" else name, items = unique(items))
  })
  Filter(function(s) nzchar(s$name) || length(s$items), out)
}

#' Opción común: mostrar el informe APA
#'
#' Se incluye en las especificaciones iniciales de todos los análisis. Si no
#' se marca, [run_analysis()] quita los informes APA de los resultados.
#' @export
opt_report <- function() {
  opt_checkbox("apa_report", list(es = "Mostrar el informe APA", en = "Show the APA report"), FALSE)
}

#' Casilla de verificación
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @export
opt_checkbox <- function(id, label, default = FALSE, help = NULL) {
  new_option("checkbox", id, label, default = isTRUE(default), help = help)
}

#' Elección entre varias alternativas
#'
#' @param choices Lista con nombres: el nombre es el valor interno y el
#'   contenido, la etiqueta (por idioma o clave de traducción).
#' @inheritParams opt_variables
#' @param default Valor por defecto (uno de los nombres de `choices`).
#' @export
opt_choice <- function(id, label, choices, default = names(choices)[1], help = NULL) {
  stopifnot(!is.null(names(choices)), default %in% names(choices))
  new_option("choice", id, label, choices = choices, default = default, help = help)
}

#' Valor numérico
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @param min,max Límites admitidos.
#' @param step Incremento de las flechas del control.
#' @export
opt_number <- function(id, label, default, min = -Inf, max = Inf, step = NA, help = NULL) {
  new_option("number", id, label, default = default, min = min, max = max, step = step, help = help)
}

#' Campo de texto
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @param placeholder Texto de ayuda dentro del campo.
#' @param rows Si se indica, un cuadro de varias líneas con ese número de
#'   filas (p. ej., para sintaxis).
#' @export
opt_text <- function(id, label, default = "", placeholder = NULL, help = NULL, rows = NULL) {
  new_option("text", id, label, default = as.character(default), placeholder = placeholder, help = help, rows = rows)
}

#' Secciones de opciones
#'
#' Todos los análisis organizan sus opciones en secciones plegables, en este
#' orden, cuando procedan:
#'
#' 1. `variables`: variables del análisis (siempre visible).
#' 2. `initial`: especificaciones iniciales (p. ej., valores perdidos).
#' 3. `hypothesis`: hipótesis o especificación del modelo.
#' 4. `assumptions`: comprobación de supuestos y alternativas.
#' 5. `effect`: tamaños del efecto.
#' 6. `advanced`: opciones avanzadas.
#' 7. `plots`: gráficos.
#' 8. `save`: guardar resultados en los datos.
#'
#' Un análisis puede añadir secciones propias (`kind = "custom"`, con su
#' `label`), que se sitúan donde corresponda por su contenido.
#'
#' @param kind Tipo de sección (ver arriba) o "custom".
#' @param ... Opciones de la sección.
#' @param label Título; por defecto, el de la sección estándar.
#' @param open Si aparece desplegada al abrir el análisis.
#' @export
opt_section <- function(kind, ..., label = NULL, open = FALSE) {
  stopifnot(kind %in% c(section_kinds(), "custom"))
  if (is.null(label)) {
    if (kind == "custom") stop("Las secciones propias necesitan un t\u00edtulo", call. = FALSE)
    label <- paste0("sections.", kind)
  }
  structure(list(type = "section", kind = kind, label = label, options = list(...),
                 open = open || kind == "variables"),
            class = "comet_option")
}

#' Tipos de secciones estándar, en su orden
#' @export
section_kinds <- function() {
  c("variables", "initial", "hypothesis", "assumptions", "effect", "advanced", "plots", "save")
}

#' Subgrupo de opciones con título dentro de una sección
#'
#' Útil para agrupar casillas relacionadas (p. ej., "Tendencia central").
#' @param label Título del subgrupo.
#' @param ... Opciones.
#' @param columns Número de columnas en que se reparten las opciones.
#' @export
opt_group <- function(label, ..., columns = 2) {
  structure(list(type = "group", label = label, options = list(...), columns = columns),
            class = "comet_option")
}

# Lista plana de opciones (sin secciones).
flatten_options <- function(options) {
  out <- list()
  for (o in options) {
    if (o$type %in% c("section", "group")) out <- c(out, flatten_options(o$options))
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
      if (length(v) != 1 || !v %in% names(o$choices)) v <- o$default
    } else if (o$type == "text") {
      v <- if (length(v)) as.character(v[[1]]) else o$default
    } else if (o$type == "levels") {
      v <- as.character(v)
      v <- v[nzchar(v)]
      of <- out[[o$of]]
      if (!is.null(dataset)) {
        lv <- if (length(of) == 1 && of %in% names(dataset$vars)) variable_levels(dataset, of) else character(0)
        v <- intersect(v, lv)
      }
      v <- utils::head(v, o$max)
    } else if (o$type == "subscales") {
      v <- normalize_subscales(v, if (!is.null(dataset)) out[[o$of]])
    } else if (o$type == "pick") {
      v <- as.character(v)
      v <- utils::head(intersect(v[nzchar(v)], o$choices(out)), o$max)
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
