# Calcular, transformar y filtrar ------------------------------------------------------------
#
# Variables derivadas ("vivas"): se guardan con su definición en
# ds$vars[[v]]$derive y se vuelven a calcular cuando cambian los datos de los
# que dependen (update_derived()), como en jamovi. Tipos:
#
#   compute  fórmula de R:            list(type, formula)
#   recode   recodificación:          list(type, source, rules, otherwise)
#   reverse  ítem invertido:          list(type, source, min, max)
#   cut      agrupación en intervalos: list(type, source, breaks | groups, lang)
#
# Las transformaciones sobre la misma variable (recodificar o invertir "en la
# misma variable") cambian los datos una vez, como en SPSS, y quedan
# anotadas en ds$steps para la sintaxis.
#
# El filtro (ds$filter = list(condition, active)) es una condición de R; los
# casos que no la cumplen se ven atenuados en la hoja y los análisis no los
# usan (run_analysis()).
#
# Las fórmulas y condiciones solo pueden usar las variables y una lista
# cerrada de funciones (formula_functions()); así, abrir un proyecto ajeno no
# puede ejecutar código arbitrario.

# Fórmulas -------------------------------------------------------------------------------

#' Funciones que se pueden usar en las fórmulas
#'
#' Además de los operadores de R, estas funciones de R y las propias de COMET
#' para calcular por filas: `row_mean()`, `row_sum()`, `row_sd()`,
#' `row_min()`, `row_max()` y `row_n()` (número de valores válidos), con el
#' argumento `min` (mínimo de valores válidos para calcular); y `z()` y
#' `center()` para tipificar y centrar.
#' @export
formula_functions <- function() {
  c(
    # Operadores
    "+", "-", "*", "/", "^", "%%", "%/%", "==", "!=", "<", ">", "<=", ">=", "&", "|", "!", "(", "%in%",
    # Matemáticas
    "abs", "sqrt", "exp", "log", "log10", "log2", "round", "floor", "ceiling", "trunc", "sign",
    # Condiciones y valores perdidos
    "ifelse", "is.na", "c",
    # Resúmenes de columna
    "mean", "median", "sd", "var", "min", "max", "sum", "length", "rank", "pmin", "pmax",
    # Texto
    "paste", "paste0", "nchar", "substr", "toupper", "tolower", "trimws", "as.numeric", "as.character",
    # COMET
    "row_mean", "row_sum", "row_sd", "row_min", "row_max", "row_n", "z", "center"
  )
}

formula_constants <- c("TRUE", "FALSE", "T", "F", "NA", "NA_real_", "NA_character_", "pi", "Inf", "NaN")

bad_formula <- function(msg) stop(errorCondition(msg, class = "comet_bad_formula"))

# Analiza una fórmula: comprueba que solo usa variables existentes y funciones
# permitidas. Devuelve la expresión y las variables que usa.
check_formula <- function(text, variables) {
  text <- paste(trimws(as.character(text)), collapse = " ")
  if (!nzchar(text)) bad_formula("F\u00f3rmula vac\u00eda")
  expr <- tryCatch(parse(text = text, keep.source = FALSE),
                   error = function(e) bad_formula(paste0("Error de sintaxis: ", sub("^<text>:", "", conditionMessage(e)))))
  if (length(expr) != 1) bad_formula("Escribe una sola expresi\u00f3n")
  expr <- expr[[1]]
  used <- character(0)
  allowed <- formula_functions()
  walk <- function(e) {
    if (is.symbol(e)) {
      nm <- as.character(e)
      if (!nzchar(nm)) bad_formula("Falta un argumento")
      if (nm %in% variables) used <<- c(used, nm)
      else if (!nm %in% formula_constants) bad_formula(paste0("No existe la variable '", nm, "'"))
    } else if (is.call(e)) {
      fn <- e[[1]]
      if (!is.symbol(fn) || !as.character(fn) %in% allowed)
        bad_formula(paste0("Funci\u00f3n no permitida: ", paste(deparse(fn), collapse = "")))
      args <- as.list(e)[-1]
      nms <- names(args)
      for (i in seq_along(args)) {
        # Los argumentos con nombre (min = 2, na.rm = TRUE) se aceptan; su
        # valor se revisa igual.
        a <- args[[i]]
        if (identical(a, quote(expr = ))) bad_formula("Falta un argumento")
        walk(a)
      }
    } else if (!(is.atomic(e) && length(e) == 1)) {
      bad_formula("Expresi\u00f3n no permitida")
    }
  }
  walk(expr)
  list(expr = expr, vars = unique(used))
}

# Funciones propias de las fórmulas.
formula_env <- function() {
  e <- new.env(parent = baseenv())
  rows <- function(...) {
    cols <- list(...)
    n <- max(vapply(cols, length, 1L))
    m <- vapply(cols, function(x) { x <- suppressWarnings(as.numeric(x)); if (length(x) == 1) rep(x, n) else x }, numeric(n))
    if (is.null(dim(m))) m <- matrix(m, nrow = n)
    m
  }
  by_row <- function(f) function(..., min = 1) {
    m <- rows(...)
    valid <- rowSums(!is.na(m))
    out <- apply(m, 1, function(r) { r <- r[!is.na(r)]; if (length(r)) f(r) else NA_real_ })
    out[valid < min] <- NA_real_
    as.numeric(out)
  }
  e$row_mean <- by_row(base::mean)
  e$row_sum <- by_row(base::sum)
  e$row_sd <- by_row(function(r) if (length(r) > 1) stats::sd(r) else NA_real_)
  e$row_min <- by_row(base::min)
  e$row_max <- by_row(base::max)
  e$row_n <- function(...) as.numeric(rowSums(!is.na(rows(...))))
  e$z <- function(x) (x - base::mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
  e$center <- function(x) x - base::mean(x, na.rm = TRUE)
  e$sd <- stats::sd
  e$var <- stats::var
  e$median <- stats::median
  e
}

# Valores de las variables para las fórmulas: los perdidos definidos por el
# usuario y las celdas de texto vacías son NA; los códigos de las variables
# categóricas se conservan (sexo == 1).
formula_values <- function(ds, variables) {
  stats::setNames(lapply(variables, function(v) {
    x <- ds$data[[v]]
    m <- ds$vars[[v]]$missing
    if (length(m)) x[as.character(x) %in% m] <- NA
    if (is.character(x)) x[!is.na(x) & !nzchar(trimws(x))] <- NA
    x
  }), variables)
}

# Evalúa una fórmula sobre los datos; devuelve un vector de longitud n.
evaluate_formula <- function(ds, formula) {
  f <- check_formula(formula, names(ds$vars))
  n <- nrow(ds$data)
  env <- list2env(formula_values(ds, f$vars), parent = formula_env())
  res <- withCallingHandlers(
    tryCatch(eval(f$expr, env), error = function(e) bad_formula(conditionMessage(e))),
    warning = function(w) invokeRestart("muffleWarning")
  )
  if (is.factor(res)) res <- as.character(res)
  if (is.logical(res)) res <- as.numeric(res)
  if (!is.atomic(res) || !(length(res) %in% c(1L, n)))
    bad_formula(sprintf("El resultado tiene %d valores; deber\u00eda tener %d (uno por caso) o 1", length(res), n))
  if (length(res) == 1) res <- rep(res, n)
  if (is.numeric(res)) res[!is.finite(res)] <- NA_real_
  else res <- as.character(res)
  as.vector(res)
}

# Cambia el nombre de una variable dentro de una fórmula.
rename_in_formula <- function(text, old, new) {
  expr <- tryCatch(parse(text = text, keep.source = FALSE)[[1]], error = function(e) NULL)
  if (is.null(expr)) return(text)
  swap <- function(e) {
    if (is.symbol(e) && identical(as.character(e), old)) return(as.symbol(new))
    if (is.call(e)) for (i in seq_along(e)[-1]) if (!identical(e[[i]], quote(expr = ))) e[[i]] <- swap(e[[i]])
    e
  }
  paste(deparse(swap(expr), width.cutoff = 500L, backtick = TRUE), collapse = " ")
}

# Valores de una variable numérica de origen (perdidos como NA).
source_numbers <- function(ds, variable) {
  x <- formula_values(ds, variable)[[1]]
  if (is.numeric(x)) x else parse_numbers(x)
}

# Recodificación ---------------------------------------------------------------------------

# Reglas: vector con nombres; el nombre es el valor antiguo ("3"), un rango
# ("1:3", "lo:17", "18:hi") o "missing" (perdidos); el valor, el nuevo (""
# o "NA": perdido).
parse_rule <- function(old) {
  old <- trimws(old)
  if (tolower(old) %in% c("missing", "na", "perdidos")) return(list(kind = "missing"))
  if (grepl(":", old, fixed = TRUE)) {
    p <- trimws(strsplit(old, ":", fixed = TRUE)[[1]])
    if (length(p) == 2) {
      lo <- if (tolower(p[1]) %in% c("lo", "lowest", "min")) -Inf else parse_numbers(p[1])
      hi <- if (tolower(p[2]) %in% c("hi", "highest", "max")) Inf else parse_numbers(p[2])
      if (!is.na(lo) && !is.na(hi)) return(list(kind = "range", lo = lo, hi = hi))
    }
  }
  list(kind = "value", value = old)
}

recode_values <- function(ds, source, rules, otherwise = "copy") {
  check_var(ds, source)
  raw <- ds$data[[source]]
  v <- ds$vars[[source]]
  missing <- is.na(raw) | as.character(raw) %in% v$missing | (is.character(raw) & !nzchar(trimws(ifelse(is.na(raw), "", raw))))
  codes <- as.character(raw)
  num <- if (is.numeric(raw)) raw else parse_numbers(raw)
  out <- rep(NA_character_, length(raw))
  done <- rep(FALSE, length(raw))
  new_value <- function(x) { x <- trimws(as.character(x)); if (!nzchar(x) || toupper(x) == "NA") NA_character_ else x }
  for (i in seq_along(rules)) {
    r <- parse_rule(names(rules)[i])
    hit <- switch(r$kind,
      missing = missing,
      range = !missing & !is.na(num) & num >= r$lo & num <= r$hi,
      value = {
        target <- parse_numbers(r$value)
        if (!is.na(target) && v$type == "numeric") !missing & !is.na(num) & abs(num - target) < 1e-9
        else !missing & codes == r$value
      })
    hit <- hit & !done
    out[hit] <- new_value(rules[[i]])
    done <- done | hit
  }
  rest <- !done
  if (identical(otherwise, "copy")) out[rest & !missing] <- codes[rest & !missing]
  else out[rest] <- new_value(otherwise)
  number <- parse_numbers(out)
  if (all(is.na(out) | !is.na(number))) number else out
}

# Agrupación en intervalos -----------------------------------------------------------------

fmt_break <- function(x) format(signif(x, 6), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)

cut_values <- function(ds, source, breaks = NULL, groups = NULL, lang = "es") {
  x <- source_numbers(ds, source)
  if (!is.null(groups)) {
    groups <- as.integer(groups)
    if (is.na(groups) || groups < 2) bad_formula("Al menos 2 grupos")
    breaks <- stats::quantile(x, probs = seq_len(groups - 1) / groups, type = 6, na.rm = TRUE, names = FALSE)
  }
  breaks <- sort(unique(as.numeric(breaks)))
  if (!length(breaks) || anyNA(breaks)) bad_formula("Puntos de corte no v\u00e1lidos")
  code <- as.numeric(1 + vapply(x, function(v) sum(v > breaks), 0))
  code[is.na(x)] <- NA_real_
  b <- fmt_break(breaks)
  and <- if (identical(lang, "en")) " and " else " y "
  labels <- c(paste0("\u2264 ", b[1]),
              if (length(b) > 1) paste0("> ", b[-length(b)], and, "\u2264 ", b[-1]),
              paste0("> ", b[length(b)]))
  list(values = code, labels = data.frame(value = as.character(seq_along(labels)), label = labels, stringsAsFactors = FALSE))
}

# Variables derivadas ----------------------------------------------------------------------

derive_sources <- function(spec, variables) {
  if (identical(spec$type, "compute")) {
    tryCatch(check_formula(spec$formula, variables)$vars, error = function(e) {
      # Con una variable que ya no existe, se buscan los nombres que sí.
      intersect(all.names(tryCatch(parse(text = spec$formula)[[1]], error = function(e) NULL)), variables)
    })
  } else intersect(spec$source, variables)
}

derive_values <- function(ds, spec) {
  switch(spec$type,
    compute = list(values = evaluate_formula(ds, spec$formula)),
    recode = list(values = recode_values(ds, spec$source, spec$rules, spec$otherwise)),
    reverse = {
      check_var(ds, spec$source)
      list(values = spec$min + spec$max - source_numbers(ds, spec$source))
    },
    cut = { check_var(ds, spec$source); cut_values(ds, spec$source, spec$breaks, spec$groups, spec$lang %||% "es") },
    bad_formula("Tipo de variable derivada desconocido")
  )
}

derived_variables <- function(ds) names(ds$vars)[vapply(ds$vars, function(v) !is.null(v$derive), logical(1))]

# Orden de cálculo: cada variable derivada después de aquellas de las que
# depende. Las que forman un ciclo quedan al final (darán error).
derive_order <- function(ds) {
  der <- derived_variables(ds)
  deps <- lapply(stats::setNames(der, der), function(v) intersect(derive_sources(ds$vars[[v]]$derive, names(ds$vars)), der))
  out <- character(0)
  repeat {
    ready <- setdiff(der[vapply(der, function(v) all(deps[[v]] %in% out), logical(1))], out)
    if (!length(ready)) break
    out <- c(out, ready)
  }
  c(out, setdiff(der, out))
}

# ¿Depende `variable` (directa o indirectamente) de `target`?
depends_on <- function(ds, sources, target) {
  seen <- character(0)
  todo <- sources
  while (length(todo)) {
    v <- todo[1]; todo <- todo[-1]
    if (identical(v, target)) return(TRUE)
    if (v %in% seen) next
    seen <- c(seen, v)
    d <- ds$vars[[v]]$derive
    if (!is.null(d)) todo <- c(todo, derive_sources(d, names(ds$vars)))
  }
  FALSE
}

#' Vuelve a calcular las variables derivadas
#'
#' Se llama tras cambiar los datos. Si una definición ya no se puede calcular
#' (p. ej., porque se ha eliminado una variable que usa), la variable queda
#' sin valores y el error se guarda en `ds$vars[[v]]$derive$error`.
#' @param ds Conjunto de datos de COMET.
#' @export
update_derived <- function(ds) {
  for (v in derive_order(ds)) {
    spec <- ds$vars[[v]]$derive
    r <- tryCatch(derive_values(ds, spec), error = function(e) e)
    if (inherits(r, "error")) {
      ds$data[[v]] <- rep(NA_real_, nrow(ds$data))
      ds$vars[[v]]$type <- "numeric"
      ds$vars[[v]]$derive$error <- conditionMessage(r)
      next
    }
    ds$vars[[v]]$derive$error <- NULL
    x <- r$values
    if (is.numeric(x)) {
      ds$data[[v]] <- as.numeric(x)
      ds$vars[[v]]$type <- "numeric"
    } else {
      ds$data[[v]] <- as.character(x)
      ds$vars[[v]]$type <- "text"
      if (ds$vars[[v]]$measure == "continuous") ds$vars[[v]]$measure <- "nominal"
    }
    if (!is.null(r$labels)) ds$vars[[v]]$values <- r$labels
  }
  ds
}

# Crea (o redefine) una variable derivada.
define_derived <- function(ds, name, spec, measure = NULL, label = NULL, after = NULL, decimals = NULL) {
  name <- trimws(name)
  if (!nzchar(name)) stop(errorCondition("Nombre vac\u00edo", class = "comet_bad_name"))
  exists <- name %in% names(ds$vars)
  if (exists && is.null(ds$vars[[name]]$derive)) stop(errorCondition("Nombre repetido", class = "comet_bad_name"))
  sources <- derive_sources(spec, names(ds$vars))
  if (identical(spec$type, "compute")) sources <- check_formula(spec$formula, names(ds$vars))$vars
  else for (s in spec$source) check_var(ds, s)
  if (name %in% sources || depends_on(ds, sources, name))
    bad_formula(paste0("La variable '", name, "' no puede depender de s\u00ed misma"))
  # Se calcula antes de guardarla para avisar de los errores.
  r <- derive_values(ds, spec)
  if (is.null(measure)) measure <- if (exists) ds$vars[[name]]$measure else if (is.numeric(r$values)) "continuous" else "nominal"
  if (!exists) {
    pos <- if (is.null(after)) length(ds$vars) else after
    ds <- add_variable(ds, name, measure = if (is.numeric(r$values)) "continuous" else "nominal", after = pos)
  }
  ds$vars[[name]]$measure <- measure
  if (!is.null(label)) ds$vars[[name]]$label <- as.character(label)
  ds$vars[[name]]$derive <- spec
  if (!is.null(decimals)) ds$vars[[name]]$decimals <- decimals
  else if (!exists && is.numeric(r$values)) {
    d <- observed_decimals(r$values, max = 5L)
    ds$vars[[name]]$decimals <- d
  }
  update_derived(ds)
}

#' Calcula una variable nueva con una fórmula
#'
#' La variable queda "viva": se vuelve a calcular cuando cambian los datos de
#' los que depende. Las fórmulas usan la sintaxis de R con las variables por
#' su nombre (los perdidos son `NA`; las categóricas, con sus códigos) y las
#' funciones de [formula_functions()].
#'
#' @param ds Conjunto de datos de COMET.
#' @param name Nombre de la variable nueva (o de una variable calculada que se
#'   redefine).
#' @param formula Fórmula, como texto (p. ej., `"row_mean(ans1, ans2, ans3, min = 2)"`).
#' @param measure Nivel de medida; por defecto, continua si el resultado es
#'   numérico y nominal si es texto.
#' @param label Descripción.
#' @param after Posición tras la que se inserta (por defecto, al final).
#' @export
compute_variable <- function(ds, name, formula, measure = NULL, label = NULL, after = NULL) {
  define_derived(ds, name, list(type = "compute", formula = paste(trimws(formula), collapse = " ")),
                 measure = measure, label = label, after = after)
}

#' Recodifica una variable
#'
#' @param ds Conjunto de datos de COMET.
#' @param variable Variable o variables de origen.
#' @param rules Vector con nombres: el nombre es el valor antiguo (`"3"`), un
#'   rango (`"1:3"`, `"lo:17"`, `"18:hi"`, con los extremos incluidos) o
#'   `"missing"` (perdidos); el valor es el nuevo (`"NA"` o vacío: perdido).
#'   Se aplica la primera regla que cumple cada caso.
#' @param otherwise Qué hacer con el resto de valores: `"copy"` (copiarlos;
#'   los perdidos quedan perdidos), `"NA"` o un valor.
#' @param name Nombre de la variable nueva (viva), con una sola variable de
#'   origen.
#' @param suffix Con varias variables de origen (o en lugar de `name`), sufijo
#'   de las nuevas: `"_r"` crea `pro1_r`, `pro2_r`... Sin `name` ni `suffix`,
#'   se cambian las propias variables, una sola vez.
#' @param measure Nivel de medida de la variable nueva (por defecto, el de la
#'   de origen).
#' @param label Descripción de la variable nueva.
#' @export
recode_variable <- function(ds, variable, rules, otherwise = "copy", name = NULL, suffix = NULL,
                            measure = NULL, label = NULL) {
  for (v in variable) check_var(ds, v)
  rules <- stats::setNames(as.character(rules), names(rules))
  if (is.null(names(rules)) || any(!nzchar(trimws(names(rules))))) bad_formula("Cada regla necesita el valor antiguo")
  targets <- new_names(variable, name, suffix)
  if (is.null(targets)) {
    # En las mismas variables, una vez.
    for (v in variable) if (!is.null(ds$vars[[v]]$derive)) bad_formula("Las variables calculadas no se cambian: crea una nueva")
    for (v in variable) {
      x <- recode_values(ds, v, rules, otherwise)
      ds$data[[v]] <- x
      ds$vars[[v]]$type <- if (is.numeric(x)) "numeric" else "text"
      if (!is.numeric(x) && ds$vars[[v]]$measure == "continuous") ds$vars[[v]]$measure <- "nominal"
      ds$vars[[v]]$missing <- character(0)
    }
    ds <- add_step(ds, call_code("recode_variable", list(variable = variable, rules = rules, otherwise = otherwise)))
    return(update_derived(ds))
  }
  check_new_names(ds, targets)
  for (i in seq_along(variable)) {
    v <- variable[i]
    spec <- list(type = "recode", source = v, rules = rules, otherwise = as.character(otherwise))
    ds <- define_derived(ds, targets[i], spec, measure = if (is.null(measure)) ds$vars[[v]]$measure else measure,
                         label = if (is.null(label)) ds$vars[[v]]$label else label, after = match(v, names(ds$vars)))
  }
  ds
}

# Nombres de las variables nuevas: `name` (con una sola variable de origen) o
# el nombre de cada una más `suffix`. NULL si no hay ni lo uno ni lo otro (se
# cambian las propias variables).
new_names <- function(variables, name = NULL, suffix = NULL) {
  if (!is.null(name) && nzchar(trimws(name))) {
    if (length(variables) > 1) bad_formula("Con varias variables, usa un sufijo para los nombres nuevos")
    return(trimws(name))
  }
  if (!is.null(suffix)) {
    if (!nzchar(trimws(suffix))) stop(errorCondition("Sufijo vac\u00edo", class = "comet_bad_name"))
    return(paste0(variables, trimws(suffix)))
  }
  NULL
}

# Comprueba, antes de crear ninguna, que las variables nuevas no existen ya.
check_new_names <- function(ds, names) {
  taken <- names[names %in% names(ds$vars)]
  dup <- unique(names[duplicated(names)])
  bad <- unique(c(taken, dup))
  if (length(bad)) stop(errorCondition(paste0("Ya existe: ", paste(bad, collapse = ", ")), class = "comet_bad_name",
                                       data = list(names = bad)))
  invisible(TRUE)
}

#' Invierte ítems
#'
#' Cada valor `x` pasa a ser `min + max - x` (en una escala de 1 a 5, el 1
#' pasa a 5 y el 5 a 1).
#'
#' @param ds Conjunto de datos de COMET.
#' @param variables Ítems que se invierten.
#' @param min,max Valores mínimo y máximo posibles de la escala; por defecto,
#'   los de las etiquetas de valores o, si no hay, los observados.
#' @param suffix Sufijo de las variables nuevas.
#' @param replace Si es `TRUE`, se cambian los propios ítems (una sola vez) en
#'   lugar de crear variables nuevas (vivas).
#' @export
reverse_items <- function(ds, variables, min = NULL, max = NULL, suffix = "_inv", replace = FALSE) {
  for (v in variables) check_var(ds, v)
  if (is.null(min) || is.null(max)) {
    r <- items_range(ds, variables)
    if (is.null(min)) min <- r[1]
    if (is.null(max)) max <- r[2]
  }
  min <- as.numeric(min); max <- as.numeric(max)
  if (is.na(min) || is.na(max) || min >= max) bad_formula("El m\u00ednimo ha de ser menor que el m\u00e1ximo")
  if (!replace) check_new_names(ds, paste0(variables, suffix))
  for (v in variables) {
    labels <- ds$vars[[v]]$values
    flip <- function(lab) {
      if (!nrow(lab)) return(lab)
      num <- parse_numbers(lab$value)
      keep <- !is.na(num)
      lab$value[keep] <- as.character(min + max - num[keep])
      lab[order(parse_numbers(lab$value)), , drop = FALSE]
    }
    if (replace) {
      if (!is.null(ds$vars[[v]]$derive)) bad_formula("Las variables calculadas no se cambian: crea una nueva")
      x <- source_numbers(ds, v)
      miss <- ds$vars[[v]]$missing
      raw <- ds$data[[v]]
      out <- min + max - x
      keep_missing <- !is.na(raw) & as.character(raw) %in% miss
      out[keep_missing] <- parse_numbers(raw[keep_missing])
      ds$data[[v]] <- out
      ds$vars[[v]]$type <- "numeric"
      ds$vars[[v]]$values <- flip(labels)
    } else {
      name <- paste0(v, suffix)
      ds <- define_derived(ds, name, list(type = "reverse", source = v, min = min, max = max),
                           measure = ds$vars[[v]]$measure, label = ds$vars[[v]]$label,
                           after = match(v, names(ds$vars)), decimals = ds$vars[[v]]$decimals)
      ds$vars[[name]]$values <- flip(labels)
    }
  }
  if (replace) {
    ds <- add_step(ds, call_code("reverse_items", list(variables = variables, min = min, max = max, replace = TRUE)))
    ds <- update_derived(ds)
  }
  ds
}

# Mínimo y máximo de una escala: los de las etiquetas de valores numéricas o,
# si no hay, los observados.
items_range <- function(ds, variables) {
  labs <- unlist(lapply(variables, function(v) parse_numbers(ds$vars[[v]]$values$value)))
  labs <- labs[!is.na(labs)]
  if (length(labs) >= 2) return(range(labs))
  x <- unlist(lapply(variables, function(v) source_numbers(ds, v)))
  x <- x[!is.na(x)]
  if (!length(x)) return(c(NA_real_, NA_real_))
  range(x)
}

#' Agrupa una variable en intervalos
#'
#' Crea una variable ordinal (viva) con un código por intervalo (1, 2...) y
#' etiquetas como "≤ 10" o "> 10 y ≤ 20". Cada punto de corte queda en el
#' intervalo inferior.
#'
#' @param ds Conjunto de datos de COMET.
#' @param variable Variable o variables de origen (numéricas).
#' @param name Nombre de la variable nueva (con una sola de origen).
#' @param suffix Con varias variables, sufijo de las nuevas (`"_g"`).
#' @param breaks Puntos de corte.
#' @param groups Número de grupos de tamaño parecido (por cuantiles), en
#'   lugar de `breaks`.
#' @param label Descripción.
#' @param lang Idioma de las etiquetas.
#' @export
cut_variable <- function(ds, variable, name = NULL, breaks = NULL, groups = NULL, label = NULL, lang = "es",
                         suffix = NULL) {
  for (v in variable) check_var(ds, v)
  if (is.null(breaks) == is.null(groups)) bad_formula("Indica los puntos de corte o el n\u00famero de grupos")
  targets <- new_names(variable, name, suffix)
  if (is.null(targets)) bad_formula("Indica el nombre de la variable nueva o un sufijo")
  check_new_names(ds, targets)
  # Con grupos de tamaño parecido, los cuantiles son los de cada variable.
  for (i in seq_along(variable)) {
    spec <- list(type = "cut", source = variable[i], breaks = if (!is.null(breaks)) as.numeric(breaks),
                 groups = if (!is.null(groups)) as.integer(groups), lang = lang)
    ds <- define_derived(ds, targets[i], spec, measure = "ordinal", label = label,
                         after = match(variable[i], names(ds$vars)), decimals = 0L)
  }
  ds
}

#' Convierte una variable calculada en valores fijos
#'
#' Conserva los valores actuales y deja de recalcularla.
#' @inheritParams set_measure
#' @export
freeze_variable <- function(ds, variable) {
  check_var(ds, variable)
  if (is.null(ds$vars[[variable]]$derive)) return(ds)
  ds <- add_step(ds, derived_code(ds, variable))
  ds <- add_step(ds, call_code("freeze_variable", list(variable = variable)))
  ds$vars[[variable]]$derive <- NULL
  ds
}

# Filtro ------------------------------------------------------------------------------------

#' Filtra los casos
#'
#' Los análisis usan solo los casos que cumplen la condición (los que dan
#' `NA` quedan fuera). El filtro se conserva aunque se desactive.
#'
#' @param ds Conjunto de datos de COMET.
#' @param condition Condición de R (p. ej., `"edad >= 18 & sexo == 1"`); `NULL`
#'   quita el filtro.
#' @param active Si el filtro se aplica.
#' @param rows En lugar de `condition`, condiciones por filas, como en la
#'   ventana Filtrar: lista de `list(conn, var, op, value)`; `conn` ("and",
#'   "or" o "not") une cada fila con las anteriores, de arriba abajo; `op` es
#'   "==", "!=", ">", ">=", "<", "<=", "in", "na" o "not_na".
#' @export
set_filter <- function(ds, condition = NULL, active = TRUE, rows = NULL) {
  if (!is.null(rows)) condition <- filter_condition(ds, rows)
  if (is.null(condition) || !nzchar(trimws(paste(condition, collapse = " ")))) {
    ds$filter <- NULL
    return(ds)
  }
  condition <- paste(trimws(condition), collapse = " ")
  keep <- evaluate_formula(ds, condition)
  if (!all(is.na(keep) | keep %in% c(0, 1))) bad_formula("La condici\u00f3n ha de dar verdadero o falso")
  ds$filter <- list(condition = condition, active = isTRUE(active), rows = rows)
  ds
}

# Filtro por filas (la ventana Filtrar): cada fila es list(conn, var, op,
# value), con conn "and", "or" o "not" (= y no) para unirla con las
# anteriores, que se combinan de arriba abajo: ((1 AND 2) OR 3) AND NOT 4.
# op: "==", "!=", ">", ">=", "<", "<=", "in" (uno de varios valores), "na"
# (perdido) o "not_na". Devuelve la condición de R.
filter_condition <- function(ds, rows) {
  rows <- Filter(function(r) !is.null(r$var) && nzchar(r$var %||% ""), rows)
  if (!length(rows)) return(NULL)
  terms <- vapply(rows, function(r) filter_term(ds, r), "")
  out <- terms[1]
  prev <- NULL
  for (i in seq_along(rows)[-1]) {
    conn <- rows[[i]]$conn %||% "and"
    op <- if (identical(conn, "or")) "|" else "&"
    # Se agrupa lo anterior cuando cambia el operador, para respetar el orden
    # de arriba abajo (en R, & va antes que |).
    if (!is.null(prev) && !identical(prev, op)) out <- paste0("(", out, ")")
    out <- paste0(out, " ", op, " ", if (identical(conn, "not")) paste0("!(", terms[i], ")") else terms[i])
    prev <- op
  }
  out
}

filter_term <- function(ds, r) {
  check_var(ds, r$var)
  v <- r_name(r$var)
  op <- r$op %||% "=="
  if (op == "na") return(paste0("is.na(", v, ")"))
  if (op == "not_na") return(paste0("!is.na(", v, ")"))
  vals <- filter_values(ds, r$var, r$value, several = op == "in")
  if (op == "in") return(paste0(v, " %in% c(", paste(vals, collapse = ", "), ")"))
  if (!op %in% c("==", "!=", ">", ">=", "<", "<=")) bad_formula("Operador no v\u00e1lido")
  paste(v, op, vals[1])
}

# Valores escritos en una fila del filtro, como código de R: números en las
# variables numéricas (también la etiqueta de un valor, que se cambia por su
# código) y textos entre comillas en las de texto.
filter_values <- function(ds, var, value, several = FALSE) {
  value <- trimws(as.character(value %||% ""))
  parts <- if (several) trimws(strsplit(value, ";|,(?![0-9])", perl = TRUE)[[1]]) else value
  parts <- parts[nzchar(parts)]
  if (!length(parts)) bad_formula(paste0("Falta el valor de '", var, "'"))
  info <- ds$vars[[var]]
  vapply(parts, function(p) {
    p <- sub('^"(.*)"$', "\\1", p)
    if (info$type == "numeric") {
      num <- parse_numbers(p)
      if (is.na(num) && nrow(info$values)) {
        hit <- which(tolower(info$values$label) == tolower(p))
        if (length(hit)) num <- parse_numbers(info$values$value[hit[1]])
      }
      if (is.na(num)) bad_formula(paste0("'", p, "' no es un valor de '", var, "'"))
      format(num, scientific = FALSE, digits = 15)
    } else {
      r_value(p)
    }
  }, "", USE.NAMES = FALSE)
}

#' Casos que cumplen el filtro
#'
#' @param ds Conjunto de datos de COMET.
#' @return Vector lógico (todos `TRUE` si no hay filtro activo). Si la
#'   condición ya no se puede evaluar, error de clase "comet_bad_formula".
#' @export
filter_rows <- function(ds) {
  n <- nrow(ds$data)
  if (!filter_active(ds)) return(rep(TRUE, n))
  keep <- evaluate_formula(ds, ds$filter$condition)
  !is.na(keep) & keep == 1
}

filter_active <- function(ds) !is.null(ds$filter) && isTRUE(ds$filter$active)

# Sintaxis ---------------------------------------------------------------------------------

add_step <- function(ds, code) {
  ds$steps <- c(ds$steps, code)
  ds
}

r_value <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = " ")

call_code <- function(fn, args) {
  a <- vapply(names(args), function(n) paste0(n, " = ", r_value(args[[n]])), "")
  paste0("datos <- comet::", fn, "(datos, ", paste(a, collapse = ", "), ")")
}

# Código de R que define una variable derivada.
derived_code <- function(ds, variable) {
  s <- ds$vars[[variable]]$derive
  v <- ds$vars[[variable]]
  switch(s$type,
    compute = call_code("compute_variable", list(name = variable, formula = s$formula, measure = v$measure)),
    recode = call_code("recode_variable", list(variable = s$source, rules = s$rules, otherwise = s$otherwise,
                                               name = variable, measure = v$measure)),
    reverse = if (startsWith(variable, s$source) && nchar(variable) > nchar(s$source))
      call_code("reverse_items", list(variables = s$source, min = s$min, max = s$max,
                                      suffix = substring(variable, nchar(s$source) + 1)))
    else call_code("compute_variable", list(name = variable, formula = paste0(s$min + s$max, " - ", r_name(s$source)),
                                            measure = v$measure)),
    cut = call_code("cut_variable", c(list(variable = s$source, name = variable),
                                      if (!is.null(s$groups)) list(groups = s$groups) else list(breaks = s$breaks)))
  )
}

r_name <- function(x) if (make.names(x) == x) x else paste0("`", x, "`")

# Código de las transformaciones y del filtro (para la sintaxis que se
# muestra con los análisis).
transform_code <- function(ds) {
  c(ds$steps,
    vapply(derive_order(ds), function(v) derived_code(ds, v), ""),
    if (!is.null(ds$filter))
      call_code("set_filter", c(list(condition = ds$filter$condition), if (!ds$filter$active) list(active = FALSE))),
    if (!is.null(ds$weight))
      call_code("set_weight", c(list(variable = ds$weight$var), if (!ds$weight$active) list(active = FALSE))),
    if (!is.null(ds$split))
      call_code("set_split", c(list(variables = ds$split$vars), if (ds$split$layout != "groups") list(layout = ds$split$layout),
                               if (!ds$split$active) list(active = FALSE))))
}

# Casos que no cumplen el filtro activo (para atenuarlos en la hoja).
excluded_rows <- function(ds) {
  if (is.null(ds) || !filter_active(ds)) return(integer(0))
  keep <- tryCatch(filter_rows(ds), error = function(e) rep(TRUE, nrow(ds$data)))
  which(!keep)
}

# Funciones que ofrece la ventana Calcular, por grupos: texto del botón, texto
# que se inserta y ejemplo. La descripción está en las traducciones
# (formula_fn.<clave>).
formula_catalog <- function() {
  f <- function(key, label, insert, example) list(key = key, label = label, insert = insert, example = example)
  list(
    rows = list(
      f("row_mean", "row_mean( )", "row_mean(", "row_mean(ans1, ans2, ans3, min = 2)"),
      f("row_sum", "row_sum( )", "row_sum(", "row_sum(apo1, apo2, apo3, apo4)"),
      f("row_sd", "row_sd( )", "row_sd(", "row_sd(ans1, ans2, ans3)"),
      f("row_min", "row_min( )", "row_min(", "row_min(pre, post)"),
      f("row_max", "row_max( )", "row_max(", "row_max(pre, post)"),
      f("row_n", "row_n( )", "row_n(", "row_n(ans1, ans2, ans3)"),
      f("min_arg", "min = ", ", min = ", "row_mean(ans1, ans2, ans3, min = 2)")),
    column = list(
      f("mean", "mean( )", "mean(", "ans1 - mean(ans1, na.rm = TRUE)"),
      f("median", "median( )", "median(", "ifelse(edad > median(edad, na.rm = TRUE), 1, 0)"),
      f("sd", "sd( )", "sd(", "ans1 / sd(ans1, na.rm = TRUE)"),
      f("min", "min( )", "min(", "ans1 - min(ans1, na.rm = TRUE)"),
      f("max", "max( )", "max(", "ans1 / max(ans1, na.rm = TRUE)"),
      f("z", "z( )", "z(", "z(ansiedad)"),
      f("center", "center( )", "center(", "center(edad)"),
      f("rank", "rank( )", "rank(", "rank(tiempo)")),
    math = list(
      f("plus", "+ \u2212 * /", " + ", "(ans1 + ans2) / 2"),
      f("power", "^", "^", "edad^2"),
      f("log", "log( )", "log(", "log(tiempo)"),
      f("log10", "log10( )", "log10(", "log10(ingresos)"),
      f("exp", "exp( )", "exp(", "exp(puntuacion)"),
      f("sqrt", "sqrt( )", "sqrt(", "sqrt(tiempo)"),
      f("abs", "abs( )", "abs(", "abs(pre - post)"),
      f("round", "round( )", "round(", "round(edad / 10)"),
      f("floor", "floor( )", "floor(", "floor(edad / 10) * 10")),
    logic = list(
      f("ifelse", "ifelse( )", "ifelse(", "ifelse(edad >= 18, 1, 0)"),
      f("is_na", "is.na( )", "is.na(", "ifelse(is.na(ans1), 0, 1)"),
      f("eq", "==", " == ", "sexo == 1"),
      f("ne", "!=", " != ", "grupo != 3"),
      f("compare", "> >= < <=", " >= ", "edad >= 18"),
      f("and", "&", " & ", "edad >= 18 & sexo == 1"),
      f("or", "|", " | ", "grupo == 1 | grupo == 3"),
      f("not", "!", "!", "!is.na(ans1)"),
      f("in", "%in%", " %in% c(", "grupo %in% c(1, 3)")),
    text = list(
      f("paste", "paste( )", "paste(", "paste(nombre, apellido)"),
      f("nchar", "nchar( )", "nchar(", "nchar(comentario)"),
      f("as_numeric", "as.numeric( )", "as.numeric(", "as.numeric(codigo)"))
  )
}
