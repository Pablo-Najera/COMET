# Ponderar casos y segmentar archivo ------------------------------------------------------------
#
# Como el filtro, son propiedades de los datos (ds$weight, ds$split) que
# aplica run_analysis(): los análisis no tienen que hacer nada.
#
# Ponderar (ds$weight = list(var, active)): pesos de frecuencia, como en
# SPSS. Una fila con peso 12 cuenta como 12 casos iguales, y eso es lo que se
# hace: se repite antes de cada análisis. Así, cualquier resultado (también
# los errores típicos, los exactos y los gráficos) es el que daría la base
# completa. Los pesos han de ser enteros: los de muestreo (con decimales)
# necesitan otros errores típicos, que COMET no calcula, y redondearlos daría
# resultados falsos.
#
# Segmentar (ds$split = list(vars, layout, active)): el análisis se repite en
# cada grupo.

max_weighted_cases <- 2e6
max_split_groups <- 60L

bad_cases <- function(key, ...) stop(errorCondition(tr(paste0("cases.", key), "es", ...), class = "comet_bad_cases", key = key, args = list(...)))
cases_text <- function(e, lang) do.call(tr, c(list(paste0("cases.", e$key), lang), e$args))

#' Pondera los casos
#'
#' Pesos de frecuencia, como en SPSS: cada fila cuenta tantas veces como
#' indica la variable. Sirve para analizar datos ya agrupados (p. ej., una
#' tabla de contingencia con sus recuentos). Las filas con peso 0 o sin peso
#' no se usan.
#'
#' @param ds Conjunto de datos de COMET.
#' @param variable Variable con los pesos (números enteros, 0 o mayores);
#'   `NULL` quita la ponderación.
#' @param active Si la ponderación se aplica.
#' @export
set_weight <- function(ds, variable = NULL, active = TRUE) {
  if (!length(variable) || !nzchar(variable)) { ds$weight <- NULL; return(ds) }
  check_var(ds, variable)
  ds$weight <- list(var = variable, active = isTRUE(active))
  case_weights(ds, force = TRUE)
  ds
}

weight_active <- function(ds) !is.null(ds$weight) && isTRUE(ds$weight$active) && ds$weight$var %in% names(ds$vars)

# Peso de cada fila (0 en las que no tienen). Error de clase
# "comet_bad_cases" si no son pesos de frecuencia.
case_weights <- function(ds, force = FALSE) {
  if (!force && !weight_active(ds)) return(NULL)
  v <- ds$weight$var
  x <- formula_values(ds, v)[[1]]
  w <- if (is.numeric(x)) x else parse_numbers(x)
  if (any(is.na(w) & !is.na(x))) bad_cases("err_not_numeric", var = v)
  w[is.na(w)] <- 0
  if (any(w < 0)) bad_cases("err_negative", var = v)
  if (any(abs(w - round(w)) > 1e-8)) bad_cases("err_decimals", var = v)
  w <- round(w)
  if (sum(w) == 0) bad_cases("err_zero", var = v)
  if (sum(w) > max_weighted_cases) bad_cases("err_too_many", n = format(sum(w), big.mark = " ", scientific = FALSE), max = format(max_weighted_cases, big.mark = " ", scientific = FALSE))
  w
}

#' Segmenta el archivo
#'
#' Los análisis y gráficos se repiten en cada grupo de una o varias variables
#' (en cada combinación, si son varias). Los casos sin grupo no se usan.
#'
#' @param ds Conjunto de datos de COMET.
#' @param variables Variables que forman los grupos (nominales u ordinales);
#'   `NULL` quita la segmentación.
#' @param layout `"groups"`: todos los resultados de un grupo y después los
#'   del siguiente; `"compare"`: cada tabla o gráfico de todos los grupos
#'   seguidos, para compararlos.
#' @param active Si la segmentación se aplica.
#' @export
set_split <- function(ds, variables = NULL, layout = c("groups", "compare"), active = TRUE) {
  layout <- match.arg(layout)
  if (!length(variables)) { ds$split <- NULL; return(ds) }
  for (v in variables) check_var(ds, v)
  if (any(vapply(ds$vars[variables], function(v) !v$measure %in% c("nominal", "ordinal"), TRUE))) bad_cases("err_split_measure")
  ds$split <- list(vars = unique(variables), layout = layout, active = isTRUE(active))
  split_groups(ds, force = TRUE)
  ds
}

split_active <- function(ds) !is.null(ds$split) && isTRUE(ds$split$active) && all(ds$split$vars %in% names(ds$vars))

# Grupos de la segmentación: lista de list(rows, label, short), en el orden de
# las categorías; `rows`, filas de la base. `among`: filas que se usan.
split_groups <- function(ds, among = seq_len(nrow(ds$data)), force = FALSE) {
  if (!force && !split_active(ds)) return(NULL)
  vars <- ds$split$vars
  f <- lapply(vars, function(v) {
    x <- variable_for_analysis(ds$data[[v]], ds$vars[[v]])
    if (is.factor(x)) x else factor(x)
  })
  codes <- lapply(f, as.integer)
  ok <- Reduce(`&`, lapply(codes, function(x) !is.na(x)))
  rows <- among[ok[among]]
  if (!length(rows)) bad_cases("err_no_groups")
  key <- do.call(paste, c(lapply(codes, function(x) x[rows]), sep = "\r"))
  first <- rows[!duplicated(key)]
  first <- first[do.call(order, lapply(codes, function(x) x[first]))]
  if (length(first) > max_split_groups) bad_cases("err_many_groups", n = length(first), max = max_split_groups)
  ukey <- do.call(paste, c(lapply(codes, function(x) x[first]), sep = "\r"))
  disp <- display_name(ds, vars)
  by <- split(rows, factor(key, levels = ukey))
  out <- lapply(seq_along(first), function(i) {
    lv <- vapply(f, function(x) as.character(x[first[i]]), "")
    list(rows = by[[i]], label = paste(paste0(disp, ": ", lv), collapse = "; "), short = paste(lv, collapse = ", "))
  })
  attr(out, "lost") <- length(among) - length(rows)
  out
}

# Número de caso (fila de la base) de las filas con las que trabaja un
# análisis: con filtro, segmentación o ponderación no coinciden.
case_number <- function(ctx, i) if (is.null(ctx$case_index)) i else ctx$case_index[i]

# Reúne los resultados de cada grupo de la segmentación.
combine_split <- function(outs, groups, layout) {
  tag <- function(it, g) {
    if (!it$type %in% c("table", "plot")) return(it)
    add <- function(t) if (is.null(t)) g$short else paste0(t, " (", g$short, ")")
    if (it$type == "plot") it$size_title <- it$size_title %||% it$title %||% ""
    it$title <- if (is.list(it$title)) lapply(it$title, add) else add(it$title)
    it
  }
  items <- lapply(seq_along(outs), function(i) lapply(outs[[i]]$items, tag, g = groups[[i]]))
  sig <- lapply(outs, function(o) vapply(o$items, function(it) paste(it$type, plain_text(paste(unlist(it$title %||% ""), collapse = ""))), ""))
  aligned <- length(unique(sig)) == 1 && length(sig[[1]])
  if (identical(layout, "compare") && aligned) {
    n <- length(items[[1]])
    merged <- unlist(lapply(seq_len(n), function(k) {
      its <- lapply(items, `[[`, k)
      if (its[[1]]$type %in% c("table", "plot")) return(its)
      # Encabezados iguales: una vez. Notas y avisos: con su grupo, salvo que
      # sean los mismos en todos.
      if (length(unique(lapply(its, `[[`, "text"))) == 1) return(its[1])
      Map(function(it, g) { it$text <- if (is.list(it$text)) lapply(it$text, function(t) paste0(g$short, ": ", t)) else paste0(g$short, ": ", it$text); it }, its, groups)
    }), recursive = FALSE)
  } else merged <- unlist(Map(function(its, g) c(list(heading(g$label)), its), items, groups), recursive = FALSE)
  merged
}

# Guarda los valores de un grupo en su sitio de la base completa.
spread_save <- function(sv, idx, n, into = NULL) {
  if (length(sv$values) != length(idx)) return(if (is.null(into)) sv else into)
  num <- is.numeric(sv$values)
  full <- if (!is.null(into)) into$values else if (num) rep(NA_real_, n) else rep(NA_character_, n)
  if (!is.null(into) && is.numeric(full) != num) { full <- as.character(full); num <- FALSE }
  full[idx] <- if (num) sv$values else as.character(sv$values)
  sv$values <- full
  sv
}
