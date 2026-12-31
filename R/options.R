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
#' @param show_if Condición para mostrar la opción: función de los valores
#'   actuales de las opciones (`function(v)`) que devuelve `TRUE` o `FALSE`.
#'   Si no se cumple, la opción se oculta, pero conserva su valor. `NULL`:
#'   siempre visible. Ver [option_visibility()].
#' @export
opt_variables <- function(id, label, measures = c("continuous", "ordinal", "nominal"),
                          multiple = TRUE, required = TRUE, help = NULL, show_if = NULL) {
  stopifnot(all(measures %in% measure_types()))
  new_option("variables", id, label, measures = measures,
             multiple = multiple, required = required,
             default = character(0), help = help, show_if = show_if)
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
opt_levels <- function(id, label, of, max = 2, help = NULL, show_if = NULL) {
  new_option("levels", id, label, of = of, max = max, default = character(0), help = help, show_if = show_if)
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
opt_pick <- function(id, label, of, choices, max = Inf, placeholder = NULL, help = NULL, show_if = NULL) {
  new_option("pick", id, label, of = of, choices = choices, max = max, default = character(0),
             placeholder = placeholder, help = help, show_if = show_if)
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
#' @param choices Función opcional de los valores actuales de las opciones
#'   que devuelve los elementos que se pueden repartir (p. ej., los nombres de
#'   los factores); por defecto, los elegidos en la opción `of`.
#' @export
opt_subscales <- function(id, label, of, help = NULL, add_label = NULL, show_if = NULL, choices = NULL) {
  new_option("subscales", id, label, of = of, default = list(), help = help, add_label = add_label, show_if = show_if,
             choices = choices)
}

# Elementos disponibles de unas subescalas: los de la opción `of` o, si se
# indica `choices`, los que devuelve (p. ej., los nombres de los factores).
subscale_choices <- function(o, values) {
  if (is.function(o$choices)) as.character(o$choices(values)) else as.character(values[[o$of]])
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

#' Efectos y covarianzas de un modelo de ecuaciones estructurales
#'
#' Lista de efectos (`list(from, to, type, eq)`; ver [normalize_paths()])
#' entre las variables con papel en el modelo estructural. La maneja
#' comet.js (orígenes, destinos y lista con buscador) y envía su valor como
#' JSON.
#' @inheritParams opt_variables
#' @param of Opciones de las que dependen los orígenes y destinos posibles
#'   (los papeles).
#' @export
opt_paths <- function(id, label, of, help = NULL, show_if = NULL) {
  new_option("paths", id, label, of = of, default = list(), help = help, show_if = show_if)
}

#' Igualdades entre parámetros de un modelo de ecuaciones estructurales
#'
#' Lista de `list(key, eq)` (ver [sem_eqs()]): los parámetros con la misma
#' letra se estiman iguales. La maneja comet.js: lista de los parámetros del
#' modelo con filtros por tipo y buscador, «Igualar» y «Liberar».
#' @inheritParams opt_paths
#' @export
opt_equalities <- function(id, label, of, help = NULL, show_if = NULL) {
  new_option("eqs", id, label, of = of, default = list(), help = help, show_if = show_if)
}

#' Opción: niveles y efectos de un modelo mixto
#'
#' Tarjetas con los niveles que forman las variables de agrupación, sus
#' efectos aleatorios y los predictores de cada nivel. Su valor es la lista de
#' lo que cambia respecto a los valores por defecto (ver R/mixed_design.R).
#' @param id Identificador.
#' @param label Etiqueta.
#' @param of Opciones de las que dependen las tarjetas.
#' @param help Texto de ayuda.
#' @param show_if Condición para mostrarla.
#' @export
opt_mixed <- function(id, label, of, help = NULL, show_if = NULL) {
  new_option("mixed", id, label, of = of, default = list(), help = help, show_if = show_if)
}

#' Botón de importar el modelo de medida de otro análisis (SEM)
#'
#' Abre una ventana con los análisis factoriales del proyecto; el elegido se
#' copia en las opciones (ver el servidor, `sem_import`). No guarda valor.
#' @inheritParams opt_variables
#' @export
opt_import <- function(id, label, help = NULL) {
  new_option("import", id, label, default = "", help = help)
}

#' Botón de una acción del servidor
#'
#' Envía `option_action` con el análisis y la acción (p. ej., "sem_to_syntax").
#' No guarda valor.
#' @inheritParams opt_variables
#' @param action Nombre de la acción.
#' @export
opt_action <- function(id, label, action, help = NULL, show_if = NULL) {
  new_option("action", id, label, default = "", action = action, help = help, show_if = show_if)
}

#' Botón de estimar
#'
#' Para los análisis que no se estiman con cada cambio (SEM). El valor es la
#' clave de la especificación que se estimó por última vez; el servidor la
#' guarda al pulsar el botón (o Ctrl + Intro en las opciones).
#' @inheritParams opt_variables
#' @export
opt_estimate <- function(id, label, help = NULL) {
  new_option("estimate", id, label, default = "", help = help)
}

#' Opción común: mostrar el informe APA
#'
#' Se incluye en las especificaciones iniciales de todos los análisis. Si no
#' se marca, [run_analysis()] quita los informes APA de los resultados. Añade
#' también la casilla "Mostrar las referencias" (procedimientos y paquetes
#' de R usados; ver [references_item()]).
#' @export
opt_report <- function() {
  opt_checkbox("apa_report", list(es = "Mostrar el informe APA (con las referencias)",
                                  en = "Show the APA report (with the references)"), FALSE,
               help = list(es = "Al final de los resultados: el informe y las referencias de los procedimientos usados.",
                           en = "At the end of the results: the report and the references of the procedures used."))
}

# Une las listas de opciones (p. ej., opt_report()) con el resto.
splice_options <- function(opts) {
  unlist(lapply(opts, function(o) if (inherits(o, "comet_option_list")) unclass(o) else list(o)), recursive = FALSE)
}

#' Casilla de verificación
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @export
opt_checkbox <- function(id, label, default = FALSE, help = NULL, show_if = NULL) {
  new_option("checkbox", id, label, default = isTRUE(default), help = help, show_if = show_if)
}

#' Elección entre varias alternativas
#'
#' @param choices Lista con nombres: el nombre es el valor interno y el
#'   contenido, la etiqueta (por idioma o clave de traducción).
#' @inheritParams opt_variables
#' @param default Valor por defecto (uno de los nombres de `choices`).
#' @export
opt_choice <- function(id, label, choices, default = names(choices)[1], help = NULL, show_if = NULL) {
  stopifnot(!is.null(names(choices)), default %in% names(choices))
  new_option("choice", id, label, choices = choices, default = default, help = help, show_if = show_if)
}

#' Valor numérico
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @param min,max Límites admitidos.
#' @param step Incremento de las flechas del control.
#' @param auto Para un valor por defecto `NA` que depende de otras opciones:
#'   `function(values, dataset)` que devuelve el número que se usará si
#'   la caja se deja vacía. Se muestra en la caja (como texto de ayuda)
#'   y se actualiza al cambiar las demás opciones.
#' @export
opt_number <- function(id, label, default, min = -Inf, max = Inf, step = NA, help = NULL, show_if = NULL, auto = NULL) {
  new_option("number", id, label, default = default, min = min, max = max, step = step, help = help, show_if = show_if, auto = auto)
}

# Número automático de una opción numérica (texto para la caja), o "".
option_auto_text <- function(o, values, dataset, lang) {
  if (!is.function(o$auto)) return("")
  v <- tryCatch(o$auto(values, dataset), error = function(e) NULL)
  if (is.null(v) || length(v) != 1 || is.na(v)) "" else format_number(v, 0, lang)
}

#' Deslizador
#'
#' Un valor numérico que se elige deslizando entre dos extremos con nombre
#' (p. ej., de "AFE" a "AFC").
#' @inheritParams opt_number
#' @param left,right Etiquetas de los extremos (opcionales).
#' @export
opt_slider <- function(id, label, default, min = 0, max = 100, step = 1, left = NULL, right = NULL,
                       help = NULL, show_if = NULL) {
  new_option("slider", id, label, default = default, min = min, max = max, step = step, left = left, right = right,
             help = help, show_if = show_if)
}

#' Campo de texto
#' @inheritParams opt_variables
#' @param default Valor por defecto.
#' @param placeholder Texto de ayuda dentro del campo.
#' @param rows Si se indica, un cuadro de varias líneas con ese número de
#'   filas (p. ej., para sintaxis).
#' @export
opt_text <- function(id, label, default = "", placeholder = NULL, help = NULL, rows = NULL, show_if = NULL) {
  new_option("text", id, label, default = as.character(default), placeholder = placeholder, help = help, rows = rows,
             show_if = show_if)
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
#' @param show_if Condición para mostrar la sección (como en las opciones).
#'   Una sección cuyas opciones están todas ocultas también se oculta.
#' @export
opt_section <- function(kind, ..., label = NULL, open = FALSE, show_if = NULL) {
  stopifnot(kind %in% c(section_kinds(), "custom"))
  if (is.null(label)) {
    if (kind == "custom") stop("Las secciones propias necesitan un t\u00edtulo", call. = FALSE)
    label <- paste0("sections.", kind)
  }
  structure(list(type = "section", kind = kind, label = label, options = splice_options(list(...)),
                 open = open || kind == "variables", show_if = show_if),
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
#' @param show_if Condición para mostrar el subgrupo (como en las opciones).
#' @export
opt_group <- function(label, ..., columns = 2, show_if = NULL) {
  structure(list(type = "group", label = label, options = splice_options(list(...)), columns = columns, show_if = show_if),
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
    # SEM, proyectos anteriores a la 0.1.10: las mediadoras pasan a la caja de endógenas.
    if (o$type == "pick" && o$id == "endogenous" && length(values$mediators))
      v <- unique(c(as.character(values$mediators), as.character(v)))
    if (is.null(v)) next
    if (o$type == "variables") {
      v <- as.character(v)
      if (!is.null(dataset)) v <- intersect(v, variables_by_measure(dataset, o$measures))
      if (!o$multiple) v <- utils::head(v, 1)
    } else if (o$type == "checkbox") {
      v <- isTRUE(v)
    } else if (o$type %in% c("number", "slider")) {
      v <- suppressWarnings(as.numeric(v))
      if (length(v) != 1 || is.na(v)) v <- o$default
      # SEM, proyectos hasta la 0.2.5: el nivel de confianza se guardaba en proporción (0.95).
      if (o$id == "ci_level" && v < 1) v <- 100 * v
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
      v <- normalize_subscales(v, if (!is.null(dataset) || is.function(o$choices)) subscale_choices(o, out))
    } else if (o$type == "paths") {
      v <- normalize_paths(v, sem_roles(out, v))
      # Proyectos anteriores sin covarianzas entre las exógenas: se quitan una a una.
      if (isFALSE(values$exo_cov)) {
        ex <- sem_roles(out, v)$exo
        if (length(ex) > 1) {
          cb <- utils::combn(ex, 2)
          v <- normalize_paths(c(v, lapply(seq_len(ncol(cb)), function(j) list(from = cb[1, j], to = cb[2, j], type = "nocov"))), sem_roles(out, v))
        }
      }
    } else if (o$type == "eqs") {
      e <- sem_eqs(v)
      # Letras antiguas de los efectos (guardadas en los propios efectos).
      if (!length(e) && length(out$paths)) for (p in out$paths) if (p$type %in% c("reg", "cov") && nzchar(p$eq %||% "")) e[[sem_param_key(p)]] <- p$eq
      if (length(out$paths)) out$paths <- lapply(out$paths, function(p) { p$eq <- ""; p })
      v <- unname(lapply(names(e), function(k) list(key = k, eq = e[[k]])))
    } else if (o$type == "mixed") {
      v <- normalize_mixed(v, out)
    } else if (o$type == "estimate") {
      v <- if (length(v)) as.character(v[[1]]) else ""
      if (is.na(v)) v <- ""
    } else if (o$type == "pick") {
      v <- as.character(v)
      v <- utils::head(intersect(v[nzchar(v)], o$choices(out)), o$max)
    }
    out[[o$id]] <- v
  }
  # Datos internos del análisis que no son opciones (empiezan por un punto,
  # como los tamaños de los gráficos): se conservan.
  for (k in grep("^\\.", names(values), value = TRUE)) out[[k]] <- values[[k]]
  out
}

# Opciones obligatorias sin completar (devuelve sus etiquetas).
missing_required <- function(analysis, values, lang = "es") {
  opts <- flatten_options(analysis$options)
  hid <- option_visibility(analysis, values)
  opts <- Filter(function(o) !o$id %in% hid, opts)
  miss <- vapply(opts, function(o) {
    identical(o$type, "variables") && isTRUE(o$required) && length(values[[o$id]]) == 0
  }, logical(1))
  vapply(opts[miss], function(o) localize(o$label, lang), character(1))
}

# Claves de las opciones, subgrupos y secciones (para mostrarlas u ocultarlas
# en el navegador): las opciones usan su identificador; los subgrupos y las
# secciones, su posición ("grp1", "sec2"...).
annotate_option_keys <- function(options) {
  n <- c(group = 0, section = 0)
  walk <- function(opts) {
    lapply(opts, function(o) {
      if (o$type %in% c("section", "group")) {
        n[[o$type]] <<- n[[o$type]] + 1
        o$key <- paste0(if (o$type == "group") "grp" else "sec", n[[o$type]])
        o$options <- walk(o$options)
      } else {
        o$key <- o$id
      }
      o
    })
  }
  walk(options)
}

#' Opciones visibles según los valores actuales
#'
#' Evalúa las condiciones `show_if` de las opciones, subgrupos y secciones
#' de un análisis. Un subgrupo o una sección sin ninguna opción visible
#' también se oculta. Las opciones ocultas conservan su valor.
#' @param analysis Análisis (objeto o identificador).
#' @param values Valores de las opciones (completos, p. ej., de
#'   [default_options()]).
#' @return Vector de texto con las claves de lo que está oculto.
#' @export
option_visibility <- function(analysis, values) {
  if (is.character(analysis)) analysis <- get_analysis(analysis)
  hidden <- character(0)
  check <- function(o) {
    if (is.null(o$show_if)) return(TRUE)
    isTRUE(tryCatch(o$show_if(values), error = function(e) TRUE))
  }
  # Lo que está dentro de un subgrupo o sección oculta también cuenta como
  # oculto (p. ej., para no aplicar su valor al calcular).
  walk <- function(o, parent_visible = TRUE) {
    if (o$type %in% c("section", "group")) {
      own <- check(o)
      kids <- vapply(o$options, walk, TRUE, parent_visible = parent_visible && own)
      vis <- own && (!length(kids) || any(kids))
      if (parent_visible && own && !vis) hidden <<- c(hidden, unlist(lapply(o$options, `[[`, "key")))
    } else {
      vis <- check(o)
    }
    if ((!vis || !parent_visible) && !is.null(o$key)) hidden <<- c(hidden, o$key)
    vis
  }
  for (o in analysis$options) walk(o)
  unique(hidden)
}

# Opciones con los valores por defecto en lo que está oculto (no aplica).
apply_visibility <- function(analysis, values) {
  hid <- option_visibility(analysis, values)
  if (!length(hid)) return(values)
  defs <- default_options(analysis)
  for (k in intersect(hid, names(defs))) values[k] <- list(defs[[k]])
  values
}
