# Reestructurar y combinar ---------------------------------------------------------------------
#
# Cambian las filas o las columnas de toda la base:
#
#   to_long()          de ancho a largo (una fila por medida)
#   to_wide()          de largo a ancho (una fila por caso)
#   merge_cases()      añade los casos de otra base
#   merge_variables()  añade las variables de otra base (por identificador o
#                      por orden de las filas)
#
# Las variables calculadas pasan antes a valores fijos (sus fórmulas dejarían
# de tener sentido con otras filas) y la operación queda anotada en ds$steps
# para la sintaxis. Los avisos (variables descartadas, etiquetas que no
# coinciden...) van en el atributo "comet_notes", como claves de traducción.

bad_restructure <- function(key, ..., text = NULL) {
  stop(errorCondition(text %||% tr(paste0("restructure.", key), "es", ...), class = "comet_bad_restructure", key = key, args = list(...)))
}
# Texto de un error o de un aviso en el idioma de la interfaz.
restructure_text <- function(x, lang) do.call(tr, c(list(paste0("restructure.", x$key), lang), x$args))
# (Con punto, para que "n" o "k" no se confundan con estos argumentos.)
add_note <- function(.notes, .key, ...) c(.notes, list(list(key = .key, args = list(...))))
restructure_notes <- function(ds) attr(ds, "comet_notes")
some_names <- function(x, n = 6) paste(c(utils::head(x, n), if (length(x) > n) "\u2026"), collapse = ", ")

freeze_all <- function(ds) {
  for (v in derive_order(ds)) ds <- freeze_variable(ds, v)
  ds
}

# Tras cambiar las variables: el filtro, la ponderación y la segmentación
# solo se conservan si las variables que usan siguen existiendo.
drop_orphans <- function(ds, notes = list()) {
  v <- names(ds$vars)
  if (!is.null(ds$filter) && inherits(tryCatch(check_formula(ds$filter$condition, v), error = function(e) e), "error")) {
    ds$filter <- NULL
    notes <- add_note(notes, "note_filter")
  }
  if (!is.null(ds$weight) && !ds$weight$var %in% v) { ds$weight <- NULL; notes <- add_note(notes, "note_weight") }
  if (!is.null(ds$split) && !all(ds$split$vars %in% v)) { ds$split <- NULL; notes <- add_note(notes, "note_split") }
  list(ds = ds, notes = notes)
}

# Valores y descripción comunes de varias columnas que se unen en una.
#   parts: lista de list(x = valores, v = descripción de la variable)
# Devuelve los valores de cada parte (list), la descripción y si alguna
# etiqueta no coincide.
harmonize <- function(parts, name) {
  same_missing <- length(unique(lapply(parts, function(p) sort(p$v$missing)))) == 1
  xs <- lapply(parts, function(p) {
    x <- p$x
    # Si los códigos de perdidos no coinciden, pasan a celdas vacías: el 9 de
    # una columna puede ser un valor válido en otra.
    if (!same_missing && length(p$v$missing)) x[as.character(x) %in% p$v$missing] <- NA
    x
  })
  numeric <- vapply(parts, function(p) p$v$type == "numeric", TRUE)
  type <- "numeric"
  if (!all(numeric)) {
    conv <- lapply(xs, function(x) if (is.numeric(x)) x else parse_numbers(x))
    lost <- any(mapply(function(a, b) any(is.na(b) & !is.na(a) & nzchar(trimws(as.character(a)))), xs, conv))
    if (!lost && any(numeric)) xs <- conv else {
      xs <- lapply(xs, function(x) { out <- as.character(x); out[is.na(x)] <- NA_character_; out })
      type <- "text"
    }
  }
  measures <- vapply(parts, function(p) p$v$measure, "")
  measure <- measures[1]
  if (type == "text" && measure == "continuous") measure <- "nominal"
  labs <- do.call(rbind, lapply(parts, function(p) p$v$values[c("value", "label")]))
  dup <- duplicated(labs$value)
  first <- labs[!dup, , drop = FALSE]
  conflict <- any(labs$label != first$label[match(labs$value, first$value)])
  # Orden de las categorías: el de la primera columna; las que solo están en
  # las demás, en su sitio si son números.
  if (nrow(first) > nrow(parts[[1]]$v$values)) {
    n <- parse_numbers(first$value)
    if (!anyNA(n) && !is.unsorted(parse_numbers(parts[[1]]$v$values$value))) first <- first[order(n), , drop = FALSE]
  }
  rownames(first) <- NULL
  dec <- vapply(parts, function(p) as.integer(p$v$decimals %||% NA), 1L)
  v <- new_variable(name, type, measure, values = first,
                    missing = if (same_missing) parts[[1]]$v$missing else character(0),
                    decimals = if (type == "text" || all(is.na(dec))) NA_integer_ else max(dec, na.rm = TRUE))
  list(x = xs, v = v, conflict = conflict, measures_differ = length(unique(measures)) > 1)
}

# Factores y niveles de las columnas: "tiempo(pre, post)" o lista con nombres.
index_factors <- function(index, n) {
  f <- if (is.list(index)) unname(Map(function(nm, l) list(name = nm, levels = as.character(l)), names(index), index))
    else tryCatch(parse_within(index, as.character(seq_len(n)), "medida"),
                  comet_within_syntax = function(e) bad_restructure("err_index", text = conditionMessage(e)))
  nm <- vapply(f, `[[`, "", "name")
  if (any(!nzchar(nm)) || anyDuplicated(nm)) bad_restructure("err_index")
  if (any(vapply(f, function(x) anyDuplicated(x$levels) > 0 || !length(x$levels), TRUE))) bad_restructure("err_levels")
  k <- prod(vapply(f, function(x) length(x$levels), 1L))
  if (k != n) bad_restructure("err_index_count", levels = k, n = n)
  f
}

#' Pasa los datos de ancho a largo
#'
#' Cada caso pasa a ocupar una fila por medida: las columnas de cada variable
#' (p. ej., `pre`, `post` y `seguimiento`) se apilan en una sola y una
#' variable nueva indica de qué medida es cada fila. El resto de variables se
#' repite en todas las filas del caso.
#'
#' @param ds Conjunto de datos de COMET.
#' @param sets Lista con nombres: cada variable nueva y las columnas que
#'   reúne, en el orden de las medidas. Todas con el mismo número de columnas.
#' @param index Variable que identifica la medida y sus niveles, en el orden
#'   de las columnas: `"tiempo(pre, post, seguimiento)"`. Con varios factores,
#'   separados por punto y coma, el último es el que varía más deprisa
#'   (`"tiempo(pre, post); tarea(A, B)"`). También, una lista con nombres.
#' @param id Variable que identifica los casos. Con `NULL`, o si sus valores
#'   se repiten, se crea una con el número de fila original (`id_name`).
#' @param keep Variables que se conservan, repetidas en cada fila; por
#'   defecto, todas las demás.
#' @param drop_empty Si se eliminan las filas sin ningún valor en las
#'   variables nuevas.
#' @param id_name Nombre del identificador que se crea.
#' @export
to_long <- function(ds, sets, index, id = NULL, keep = NULL, drop_empty = FALSE, id_name = "caso") {
  names(sets) <- trimws(names(sets) %||% rep("", length(sets)))
  sets <- lapply(sets, as.character)
  used <- unlist(sets, use.names = FALSE)
  if (!length(used)) bad_restructure("err_no_columns")
  for (v in c(used, id, keep)) check_var(ds, v)
  if (any(!nzchar(names(sets))) || anyDuplicated(names(sets))) bad_restructure("err_set_names")
  if (anyDuplicated(used)) bad_restructure("err_repeated", vars = some_names(unique(used[duplicated(used)])))
  k <- unique(lengths(sets))
  if (length(k) != 1) bad_restructure("err_unequal")
  if (k < 2) bad_restructure("err_two")
  args <- list(sets = sets, index = index, id = id, keep = keep, drop_empty = drop_empty, id_name = id_name)
  f <- index_factors(index, k)
  n <- nrow(ds$data)
  ds <- freeze_all(ds)
  rest <- if (is.null(keep)) setdiff(names(ds$vars), used) else intersect(names(ds$vars), union(id, keep))
  rest <- setdiff(rest, used)
  notes <- list()
  new_id <- FALSE
  if (!length(id)) new_id <- TRUE
  else if (anyNA(ds$data[[id]]) || anyDuplicated(ds$data[[id]])) { new_id <- TRUE; notes <- add_note(notes, "note_id_repeated", var = id, new = id_name) }
  fnames <- vapply(f, `[[`, "", "name")
  added <- c(if (new_id) id_name, fnames, names(sets))
  bad <- unique(c(intersect(added, rest), added[duplicated(added)]))
  if (length(bad)) bad_restructure("err_names", vars = some_names(bad))

  case <- rep(seq_len(n), each = k)
  cells <- within_cells(f)
  data <- list(); vars <- list()
  put <- function(name, x, v) { v$name <- name; v$derive <- NULL; data[[name]] <<- x; vars[[name]] <<- v }
  if (new_id) put(id_name, as.numeric(case), new_variable(id_name, "numeric", "id", decimals = 0L))
  for (v in rest) put(v, ds$data[[v]][case], ds$vars[[v]])
  for (i in seq_along(f)) {
    code <- match(as.character(cells[[i]]), f[[i]]$levels)
    # Si los niveles son números (1, 2, 3; 0, 6, 12 meses), se guardan tal cual.
    num <- parse_numbers(f[[i]]$levels)
    lv <- f[[i]]$levels
    if (!anyNA(num)) put(fnames[i], rep(num[code], times = n), new_variable(fnames[i], "numeric", "ordinal", decimals = observed_decimals(num),
                                                                          values = data.frame(value = as.character(num), label = as.character(num))))
    else put(fnames[i], rep(as.numeric(code), times = n), new_variable(fnames[i], "numeric", "ordinal", decimals = 0L,
                                                                     values = data.frame(value = as.character(seq_along(lv)), label = lv)))
  }
  for (s in names(sets)) {
    h <- harmonize(lapply(sets[[s]], function(v) list(x = ds$data[[v]], v = ds$vars[[v]])), s)
    if (h$conflict) notes <- add_note(notes, "note_labels", var = s)
    if (h$measures_differ) notes <- add_note(notes, "note_measures", var = s)
    m <- do.call(rbind, h$x)   # medidas en filas, casos en columnas
    put(s, as.vector(m), h$v)
  }
  out <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(vars)
  if (isTRUE(drop_empty)) {
    empty <- Reduce(`&`, lapply(names(sets), function(s) is.na(out[[s]]) | as.character(out[[s]]) %in% vars[[s]]$missing |
                                 !nzchar(trimws(as.character(out[[s]])))))
    out <- out[!empty, , drop = FALSE]
    if (any(empty)) notes <- add_note(notes, "note_dropped", n = sum(empty))
  }
  rownames(out) <- NULL
  finish_restructure(ds, out, vars, notes, "to_long", args, gone = used, first = if (new_id) id_name)
}

# Las variables nuevas ocupan el sitio de las columnas de las que salen (las
# que dejan de existir), no el final de la hoja.
place_new <- function(names_new, names_old, gone) {
  added <- setdiff(names_new, names_old)
  kept <- setdiff(names_new, added)
  at <- min(match(gone, names_old))
  before <- intersect(names_old[seq_len(at - 1)], kept)

  c(before, added, setdiff(kept, before))
}

finish_restructure <- function(ds, data, vars, notes, fn, args, gone, first = character(0)) {
  o <- place_new(names(vars), names(ds$vars), gone)
  o <- c(first, setdiff(o, first))
  data <- data[o]; vars <- vars[o]
  ds$data <- data
  ds$vars <- vars
  ds <- add_step(ds, call_code(fn, args[!vapply(args, is.null, TRUE)]))
  o <- drop_orphans(ds, notes)
  attr(o$ds, "comet_notes") <- o$notes
  o$ds
}

#' Pasa los datos de largo a ancho
#'
#' Las filas de cada caso se reúnen en una: cada variable de `values` pasa a
#' ser varias columnas, una por nivel (o combinación de niveles) de `index`.
#'
#' @param ds Conjunto de datos de COMET.
#' @param id Variable o variables que identifican cada caso.
#' @param index Variable o variables que distinguen las filas de un caso (el
#'   momento, la condición...).
#' @param values Variables que se reparten en columnas.
#' @param sep Texto entre el nombre de la variable y el del nivel
#'   (`ansiedad_pre`).
#' @param group_by Orden de las columnas nuevas: juntas las de cada variable
#'   (`"variable"`) o las de cada nivel (`"index"`).
#' @details Las demás variables se conservan si tienen el mismo valor en todas
#'   las filas de cada caso; si no, se descartan y se avisa. Las filas sin
#'   valor en `id` o `index` no se pueden asignar y se descartan.
#' @export
to_wide <- function(ds, id, index, values, sep = "_", group_by = c("variable", "index")) {
  group_by <- match.arg(group_by)
  for (v in c(id, index, values)) check_var(ds, v)
  if (!length(id)) bad_restructure("err_no_id")
  if (!length(index)) bad_restructure("err_no_index")
  if (!length(values)) bad_restructure("err_no_values")
  all <- c(id, index, values)
  if (anyDuplicated(all)) bad_restructure("err_repeated", vars = some_names(unique(all[duplicated(all)])))
  args <- list(id = id, index = index, values = values, sep = sep, group_by = group_by)
  ds <- freeze_all(ds)
  notes <- list()
  clean <- formula_values(ds, c(id, index))
  ok <- Reduce(`&`, lapply(clean, function(x) !is.na(x)))
  if (!any(ok)) bad_restructure("err_no_rows")
  if (!all(ok)) notes <- add_note(notes, "note_unassigned", n = sum(!ok))
  d <- ds$data[ok, , drop = FALSE]
  key <- row_key(lapply(id, function(v) d[[v]]))
  ukey <- unique(key)
  first <- match(ukey, key)
  # Niveles de cada variable índice, en el orden de sus categorías.
  lev <- lapply(index, function(v) {
    x <- as.character(d[[v]])
    u <- unique(x)
    info <- ds$vars[[v]]
    lab <- info$values
    u <- c(intersect(lab$value, u), { e <- setdiff(u, lab$value); if (info$type == "numeric") e[order(as.numeric(e))] else sort(e) })
    list(x = x, codes = u, labels = ifelse(u %in% lab$value, lab$label[match(u, lab$value)], u))
  })
  combos <- expand.grid(rev(lapply(lev, function(l) seq_along(l$codes))))[rev(seq_along(lev))]
  ckey <- row_key(lapply(seq_along(lev), function(i) lev[[i]]$codes[combos[[i]]]))
  cell <- match(row_key(lapply(lev, `[[`, "x")), ckey)
  # Solo las combinaciones que existen.
  present <- sort(unique(cell))
  combos <- combos[present, , drop = FALSE]
  cell <- match(cell, present)
  row <- match(key, ukey)
  if (length(present) > 500) bad_restructure("err_too_many", n = length(present))
  dup <- duplicated(cbind(row, cell))
  if (any(dup)) {
    r <- which(dup)[1]
    bad_restructure("err_duplicates", n = sum(dup), example = paste(vapply(all[seq_len(length(id) + length(index))], function(v)
      paste0(v, " = ", d[[v]][r]), ""), collapse = ", "))
  }
  suffix <- vapply(seq_len(nrow(combos)), function(i) paste(vapply(seq_along(lev), function(j) lev[[j]]$labels[combos[i, j]], ""), collapse = sep), "")
  suffix <- gsub("\\s+", "_", trimws(suffix))
  what <- vapply(seq_len(nrow(combos)), function(i) paste(vapply(seq_along(lev), function(j)
    paste0(index[j], ": ", lev[[j]]$labels[combos[i, j]]), ""), collapse = ", "), "")
  rest <- setdiff(names(ds$vars), all)
  same <- function(x) { y <- x[first][row]; all((is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)) }
  constant <- rest[vapply(rest, function(v) same(d[[v]]), TRUE)]
  if (length(constant) < length(rest)) notes <- add_note(notes, "note_varying", vars = some_names(setdiff(rest, constant)))
  data <- list(); vars <- list()
  put <- function(name, x, v) { v$name <- name; v$derive <- NULL; data[[name]] <<- x; vars[[name]] <<- v }
  for (v in intersect(names(ds$vars), c(id, constant))) put(v, d[[v]][first], ds$vars[[v]])
  grid <- expand.grid(l = seq_len(nrow(combos)), v = seq_along(values))
  if (group_by == "index") grid <- grid[order(grid$l, grid$v), , drop = FALSE]
  new <- paste0(values[grid$v], sep, suffix[grid$l])
  bad <- unique(c(intersect(new, names(vars)), new[duplicated(new)]))
  if (length(bad)) bad_restructure("err_names", vars = some_names(bad))
  for (g in seq_len(nrow(grid))) {
    v <- values[grid$v[g]]
    hit <- cell == grid$l[g]
    x <- d[[v]][rep(NA_integer_, length(ukey))]
    x[row[hit]] <- d[[v]][hit]
    info <- ds$vars[[v]]
    # La descripción indica el nivel de cada columna.
    info$label <- paste0(if (nzchar(info$label)) info$label else v, " (", what[grid$l[g]], ")")
    info$display <- ""
    put(new[g], x, info)
  }
  out <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(vars)
  holes <- length(ukey) * nrow(combos) - nrow(d)
  if (holes > 0) notes <- add_note(notes, "note_holes", n = holes)
  finish_restructure(ds, out, vars, notes, "to_wide", args, gone = c(index, values))
}

# Clave de cada fila a partir de una o varias columnas. Los números se
# comparan como números aunque una base los guarde como texto ("007" y 7 son
# distintos si las dos columnas son de texto).
row_key <- function(cols) do.call(paste, c(lapply(cols, function(x) {
  if (is.numeric(x)) format(x, digits = 15, scientific = FALSE, trim = TRUE) else trimws(as.character(x))
}), sep = "\r"))

# Combinar -------------------------------------------------------------------------------------

#' Añade los casos de otra base
#'
#' Las variables se emparejan por su nombre. Las que solo están en una de las
#' dos bases quedan vacías en los casos de la otra.
#'
#' @param ds Conjunto de datos de COMET.
#' @param other La otra base ([read_data()], [comet_dataset()] o data.frame).
#' @param source Nombre de una variable nueva que indica de qué base viene
#'   cada caso; `NULL`, sin ella.
#' @param only_common Si solo se conservan las variables que están en las dos.
#' @export
merge_cases <- function(ds, other, source = NULL, only_common = FALSE) {
  if (!inherits(other, "comet_dataset")) other <- comet_dataset(other)
  code <- other_code(other)
  a <- names(ds$vars); b <- names(other$vars)
  common <- intersect(a, b)
  if (!length(common)) bad_restructure("err_no_common")
  source <- if (length(source)) trimws(source)
  if (length(source) && !nzchar(source)) source <- NULL
  if (length(source) && source %in% c(a, b)) bad_restructure("err_names", vars = source)
  ds <- freeze_all(ds); other <- freeze_all(other)
  na <- nrow(ds$data); nb <- nrow(other$data)
  notes <- list()
  sel <- if (isTRUE(only_common)) common else union(a, b)
  data <- list(); vars <- list(); conflict <- character(0); measures <- character(0); text <- character(0)
  for (v in sel) {
    if (v %in% common) {
      h <- harmonize(list(list(x = ds$data[[v]], v = ds$vars[[v]]), list(x = other$data[[v]], v = other$vars[[v]])), v)
      if (h$conflict) conflict <- c(conflict, v)
      if (h$measures_differ) measures <- c(measures, v)
      if (h$v$type == "text" && ds$vars[[v]]$type == "numeric") text <- c(text, v)
      h$v$label <- if (nzchar(ds$vars[[v]]$label)) ds$vars[[v]]$label else other$vars[[v]]$label
      h$v$display <- ds$vars[[v]]$display %||% ""
      data[[v]] <- c(h$x[[1]], h$x[[2]]); vars[[v]] <- h$v
    } else {
      from <- if (v %in% a) ds else other
      x <- from$data[[v]]
      gap <- function(n) x[rep(NA_integer_, n)]
      data[[v]] <- if (v %in% a) c(x, gap(nb)) else c(gap(na), x)
      vars[[v]] <- from$vars[[v]]
    }
  }
  if (length(source)) {
    lab <- make.unique(c(ds$name, other$name), sep = " ")
    data[[source]] <- rep(c(1, 2), c(na, nb))
    vars[[source]] <- new_variable(source, "numeric", "nominal", values = data.frame(value = c("1", "2"), label = lab), decimals = 0L)
  }
  if (length(conflict)) notes <- add_note(notes, "note_labels", var = some_names(conflict))
  if (length(measures)) notes <- add_note(notes, "note_measures", var = some_names(measures))
  if (length(text)) notes <- add_note(notes, "note_text", vars = some_names(text))
  only_a <- setdiff(a, b); only_b <- setdiff(b, a)
  if (isTRUE(only_common)) {
    if (length(c(only_a, only_b))) notes <- add_note(notes, "note_left_out", vars = some_names(c(only_a, only_b)))
  } else {
    if (length(only_a)) notes <- add_note(notes, "note_only_a", vars = some_names(only_a))
    if (length(only_b)) notes <- add_note(notes, "note_only_b", vars = some_names(only_b))
  }
  finish_merge(ds, data, vars, notes, "merge_cases", code,
               c(if (length(source)) list(source = source), if (isTRUE(only_common)) list(only_common = TRUE)))
}

finish_merge <- function(ds, data, vars, notes, fn, code, args) {
  out <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(vars)
  ds$data <- out
  ds$vars <- vars
  a <- vapply(names(args), function(n) paste0(n, " = ", r_value(args[[n]])), "")
  ds <- add_step(ds, paste0("datos <- comet::", fn, "(datos, ", paste(c(code, a), collapse = ", "), ")"))
  o <- drop_orphans(ds, notes)
  attr(o$ds, "comet_notes") <- o$notes
  o$ds
}

# Código que vuelve a leer la otra base, para la sintaxis.
other_code <- function(other) {
  src <- other$source %||% paste0(other$name, ".csv")
  if (grepl("\\.comet$", src, ignore.case = TRUE)) paste0("comet::read_project(", r_value(src), ")$dataset")
  else paste0("comet::read_data(", r_value(src), ")")
}

#' Añade las variables de otra base
#'
#' Los casos se emparejan por una o varias variables que los identifican o,
#' sin ellas, por el orden de las filas.
#'
#' @inheritParams merge_cases
#' @param by Variables de `ds` que identifican los casos; `NULL`, por orden de
#'   las filas (las dos bases han de tener el mismo número).
#' @param by_other Las mismas variables en `other`, en el mismo orden, si se
#'   llaman de otra forma.
#' @param keep Qué casos quedan: `"first"`, todos los de `ds`; `"both"`, solo
#'   los que están en las dos bases; `"all"`, los de cualquiera de las dos.
#' @param repeated Qué hacer con las variables de `other` que ya están en
#'   `ds`: `"suffix"`, añadirlas con un sufijo; `"skip"`, no añadirlas.
#' @param suffix Sufijo de las variables repetidas.
#' @details En `other`, cada caso solo puede aparecer una vez. En `ds` puede
#'   repetirse (p. ej., datos en formato largo): sus filas reciben los mismos
#'   valores.
#' @export
merge_variables <- function(ds, other, by = NULL, by_other = by, keep = c("first", "both", "all"),
                            repeated = c("suffix", "skip"), suffix = "_2") {
  keep <- match.arg(keep); repeated <- match.arg(repeated)
  if (!inherits(other, "comet_dataset")) other <- comet_dataset(other)
  code <- other_code(other)
  for (v in by) check_var(ds, v)
  for (v in by_other) check_var(other, v)
  if (length(by) != length(by_other)) bad_restructure("err_by_length")
  ds <- freeze_all(ds); other <- freeze_all(other)
  notes <- list()
  na <- nrow(ds$data); nb <- nrow(other$data)
  if (!length(by)) {
    if (na != nb) bad_restructure("err_rows", a = na, b = nb)
    ia <- ib <- seq_len(na)
  } else {
    ka <- formula_values(ds, by); kb <- formula_values(other, by_other)
    for (i in seq_along(by)) if (is.numeric(ka[[i]]) != is.numeric(kb[[i]])) {
      # Identificador numérico en una base y de texto en la otra.
      if (is.numeric(ka[[i]]) && !any(is.na(parse_numbers(kb[[i]])) & !is.na(kb[[i]]))) kb[[i]] <- parse_numbers(kb[[i]])
      else if (is.numeric(kb[[i]]) && !any(is.na(parse_numbers(ka[[i]])) & !is.na(ka[[i]]))) ka[[i]] <- parse_numbers(ka[[i]])
    }
    na_a <- Reduce(`|`, lapply(ka, is.na)); na_b <- Reduce(`|`, lapply(kb, is.na))
    ka <- row_key(ka); kb <- row_key(kb)
    # Un identificador perdido no empareja con ninguno.
    ka[na_a] <- NA; kb[na_b] <- NA
    d <- unique(kb[duplicated(kb) & !is.na(kb)])
    if (length(d)) bad_restructure("err_other_repeated", ids = some_names(gsub("\r", " / ", d, fixed = TRUE)))
    if (any(na_b)) notes <- add_note(notes, "note_id_missing", n = sum(na_b))
    hit <- match(ka, kb, incomparables = NA)
    if (!any(!is.na(hit))) bad_restructure("err_no_match")
    ia <- seq_len(na); ib <- hit
    if (keep == "both") { sel <- !is.na(hit); ia <- ia[sel]; ib <- ib[sel] }
    extra <- which(!seq_len(nb) %in% hit & !na_b)
    if (keep == "all") { ia <- c(ia, rep(NA_integer_, length(extra))); ib <- c(ib, extra) }
    notes <- add_note(notes, "note_matched", n = sum(!is.na(hit)), total = na)
    if (length(extra)) notes <- add_note(notes, if (keep == "all") "note_extra_added" else "note_extra", n = length(extra))
  }
  data <- lapply(ds$data, function(x) x[ia]); vars <- ds$vars
  if (length(by) && keep == "all") for (i in seq_along(by)) {
    new <- which(is.na(ia))
    if (!length(new)) next
    h <- harmonize(list(list(x = data[[by[i]]], v = vars[[by[i]]]), list(x = other$data[[by_other[i]]][ib[new]], v = other$vars[[by_other[i]]])), by[i])
    x <- h$x[[1]]; x[new] <- h$x[[2]]
    data[[by[i]]] <- x
    vars[[by[i]]]$type <- h$v$type; vars[[by[i]]]$values <- h$v$values; vars[[by[i]]]$missing <- h$v$missing
    if (h$v$type == "text" && vars[[by[i]]]$measure == "continuous") vars[[by[i]]]$measure <- "nominal"
  }
  add <- setdiff(names(other$vars), by_other)
  clash <- intersect(add, names(vars))
  if (length(clash)) notes <- add_note(notes, if (repeated == "skip") "note_skipped" else "note_suffix", vars = some_names(clash), suffix = suffix)
  if (repeated == "skip") add <- setdiff(add, clash)
  if (!length(add)) bad_restructure("err_nothing")
  new <- ifelse(add %in% clash, paste0(add, trimws(suffix)), add)
  bad <- unique(c(intersect(new, names(vars)), new[duplicated(new)]))
  if (length(bad)) bad_restructure("err_names", vars = some_names(bad))
  for (i in seq_along(add)) {
    data[[new[i]]] <- other$data[[add[i]]][ib]
    v <- other$vars[[add[i]]]; v$name <- new[i]
    vars[[new[i]]] <- v
  }
  finish_merge(ds, data, vars, notes, "merge_variables", code,
               c(if (length(by)) list(by = by), if (length(by) && !identical(by, by_other)) list(by_other = by_other),
                 if (length(by) && keep != "first") list(keep = keep),
                 if (length(clash) && repeated != "suffix") list(repeated = repeated),
                 if (length(clash) && repeated == "suffix" && suffix != "_2") list(suffix = suffix)))
}

# Propuesta de grupos de columnas para pasar a largo, por el nombre: las que
# comparten el principio y se distinguen por el final (ansiedad_pre,
# ansiedad_post). Solo grupos con los mismos finales en el mismo orden.
guess_sets <- function(columns) {
  split_at <- lapply(columns, function(x) {
    p <- regmatches(x, regexec("^(.+)[._]([^._]+)$", x))[[1]]
    if (!length(p)) p <- regmatches(x, regexec("^(.*[^0-9])([0-9]+)$", x))[[1]]
    if (length(p)) p[2:3] else c(x, "")
  })
  stem <- vapply(split_at, `[`, "", 1); end <- vapply(split_at, `[`, "", 2)
  groups <- split(seq_along(columns), factor(stem, levels = unique(stem)))
  if (any(lengths(groups) < 2)) return(NULL)
  ends <- lapply(groups, function(i) end[i])
  if (length(unique(ends)) != 1) return(NULL)
  list(sets = lapply(groups, function(i) columns[i]), levels = ends[[1]])
}
