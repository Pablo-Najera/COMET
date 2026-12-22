# Análisis cualitativo: base de datos para los análisis estadísticos -------------------------
#
# La base se calcula a partir de los segmentos: una fila por documento o por
# participante y una columna por atributo, código y tipo de relación.

quali_var_name <- function(x) {
  x <- gsub("[^\\p{L}\\p{N}]+", "_", tolower(x), perl = TRUE)
  x <- gsub("^_+|_+$", "", x)
  x <- substr(x, 1, 40)
  ifelse(grepl("^\\p{L}", x, perl = TRUE), x, paste0("c_", x))
}

#' Base de datos de un proyecto cualitativo
#'
#' Una fila por documento o participante. Un documento que no está
#' «Codificado» tiene valores perdidos en los códigos (no ceros), salvo con
#' `coded_only = FALSE`, que admite también los que están en codificación.
#'
#' @param q Proyecto cualitativo.
#' @param unit `"document"` o `"participant"`.
#' @param measures Medidas de cada código: `"presence"` (1 = aparece),
#'   `"n"` (número de segmentos), `"rate"` (segmentos por 1000 palabras) y
#'   `"pct"` (porcentaje del texto). Los códigos con escala dan además su
#'   nivel medio.
#' @param codes,types Identificadores de los códigos y tipos de relación;
#'   `NULL`, todos.
#' @param subcodes Si cada código incluye los segmentos de los que contiene.
#' @param coded_only Solo cuentan los documentos «Codificados».
#' @param lang Idioma de las descripciones de las variables.
#' @return Conjunto de datos ([comet_dataset()]).
#' @export
quali_dataset <- function(q, unit = "document", measures = c("presence", "n"), codes = NULL, types = NULL, subcodes = TRUE,
                          coded_only = TRUE, lang = "es") {
  if (!length(q$docs)) quali_stop("quali.err_no_docs")
  L <- function(key, ...) tr(paste0("quali.v_", key), lang, ...)
  who <- unname(quali_unit_names(q, unit))
  rows <- unique(who)
  docs <- names(q$docs)
  tree <- quali_tree(q)$id
  codes <- if (is.null(codes)) tree else intersect(tree, codes)
  types <- if (is.null(types)) names(q$link_types) else intersect(names(q$link_types), types)
  status <- vapply(q$docs, `[[`, "", "status")
  valid_doc <- status %in% (if (coded_only) "coded" else c("coding", "coded"))
  # Un participante cuenta cuando lo están todos sus documentos.
  valid <- vapply(rows, function(r) all(valid_doc[who == r]), TRUE)
  by_row <- function(x) vapply(rows, function(r) sum(x[who == r]), 0)
  words <- by_row(quali_words(vapply(q$docs, `[[`, "", "text")))
  chars <- by_row(vapply(q$docs, function(d) nchar(d$text), 0L))
  data <- list(); labels <- character(0); measure <- character(0); values <- list()
  put <- function(name, x, label, m = "continuous", lab = NULL) {
    name <- utils::tail(make.unique(c(names(data), name), sep = "_"), 1)
    data[[name]] <<- x; labels[[name]] <<- label; measure[[name]] <<- m
    if (!is.null(lab)) values[[name]] <<- lab
  }
  put(L(if (unit == "document") "id_doc" else "id_part"), rows, L(if (unit == "document") "id_doc_label" else "id_part_label"), "id")
  if (unit == "document" && any(nzchar(vapply(q$docs, `[[`, "", "participant"))))
    put(L("id_part"), vapply(q$docs, function(d) if (nzchar(d$participant)) d$participant else NA_character_, ""), L("id_part_label"), "id")
  for (i in seq_len(nrow(q$attributes))) {
    a <- q$attributes$name[i]
    v <- vapply(q$docs, function(d) as.character(d$attrs[[a]] %||% NA_character_), "")
    # Por participante: su valor, si es el mismo en todos sus documentos.
    x <- vapply(rows, function(r) { z <- unique(v[who == r]); z <- z[!is.na(z)]; if (length(z) == 1) z else NA_character_ }, "")
    if (q$attributes$type[i] == "number") put(quali_var_name(a), as.numeric(x), a) else put(quali_var_name(a), unname(x), a, "nominal")
  }
  if (unit == "participant") put(L("n_docs"), as.numeric(table(factor(who, rows))), L("n_docs_label"))
  put(L("n_words"), words, L("n_words_label"))
  segs <- quali_code_segments(q, codes, subcodes)
  sg <- q$segments
  sg_row <- match(who[match(sg$doc, docs)], rows)
  blank <- function(x) { x[!valid] <- NA; unname(x) }
  yes_no <- data.frame(value = c("0", "1"), label = c(L("no"), L("yes")))
  for (k in codes) {
    kd <- q$codes[[k]]; base <- quali_var_name(kd$name)
    # Dos códigos con el mismo nombre en categorías distintas.
    same <- vapply(q$codes[codes], function(z) quali_var_name(z$name) == base, TRUE)
    if (sum(same) > 1 && nzchar(kd$parent)) base <- paste0(quali_var_name(q$codes[[kd$parent]]$name), "_", base)
    path <- if (nzchar(kd$parent)) paste0(q$codes[[kd$parent]]$name, " \u203a ", kd$name) else kd$name
    hit <- sg$id %in% segs[[k]]
    n <- tabulate(sg_row[hit], length(rows))
    if ("presence" %in% measures) put(paste0(base, "_p"), blank(as.numeric(n > 0)), L("presence", code = path), "nominal", yes_no)
    if ("n" %in% measures) put(paste0(base, "_n"), blank(as.numeric(n)), L("n", code = path))
    if ("rate" %in% measures) put(paste0(base, "_1000"), blank(1000 * n / words), L("rate", code = path))
    if ("pct" %in% measures) {
      cov <- vapply(seq_along(rows), function(r) {
        z <- sg[hit & sg_row == r, , drop = FALSE]
        sum(vapply(split(z, z$doc), function(y) quali_covered(y$start, y$end), 0))
      }, 0)
      put(paste0(base, "_pct"), blank(100 * cov / chars), L("pct", code = path))
    }
    if (length(kd$levels)) {
      cd <- q$codings[q$codings$code == k & !is.na(q$codings$value), , drop = FALSE]
      r <- factor(sg_row[match(cd$segment, sg$id)], seq_along(rows))
      m <- as.numeric(tapply(cd$value, r, mean))
      put(paste0(base, "_nivel"), blank(m), L("level", code = path, levels = paste0(seq_along(kd$levels), " = ", kd$levels, collapse = "; ")))
    }
  }
  for (t in types) {
    l <- q$links[q$links$type == t, , drop = FALSE]
    if (!nrow(l)) next
    n <- tabulate(sg_row[match(l$from, sg$id)], length(rows))
    put(paste0("rel_", quali_var_name(q$link_types[[t]]$name)), blank(as.numeric(n)), L("links", type = q$link_types[[t]]$name))
  }
  df <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  names(df) <- names(data)
  ds <- comet_dataset(df, L(if (unit == "document") "name_doc" else "name_part"))
  for (v in names(df)) {
    ds <- set_variable_info(ds, v, label = labels[[v]], values = values[[v]])
    ds <- set_measure(ds, v, measure[[v]])
    ds$vars[[v]]$quali <- TRUE
  }
  ds
}

#' Añade a una base las variables de un proyecto cualitativo
#'
#' Une por el identificador: la primera variable de `add` con `key`, una
#' variable de `ds`. Las variables que ya vinieron del análisis cualitativo
#' se actualizan; las demás con el mismo nombre no se tocan (la nueva lleva
#' un número al final).
#'
#' @param ds Base de datos de destino.
#' @param add Base de [quali_dataset()].
#' @param key Variable de `ds` con el identificador.
#' @return Lista con la base (`ds`), el número de casos unidos (`matched`) y
#'   los identificadores de `add` que no están en `ds` (`missing`).
#' @export
quali_merge <- function(ds, add, key) {
  if (!key %in% names(ds$vars)) quali_stop("quali.err_key")
  norm <- function(x) tolower(trimws(as.character(x)))
  a <- norm(ds$data[[key]]); b <- norm(add$data[[1]])
  if (anyDuplicated(a[!is.na(a) & nzchar(a)])) quali_stop("quali.err_key_dup")
  i <- match(a, b)
  if (!any(!is.na(i))) quali_stop("quali.err_key_none")
  for (v in names(add$vars)[-1]) {
    name <- v
    mine <- function(n) isTRUE(ds$vars[[n]]$quali)
    j <- 2L
    while (name %in% names(ds$vars) && !mine(name)) { name <- paste0(v, "_", j); j <- j + 1L }
    x <- add$data[[v]][i]
    if (!name %in% names(ds$vars)) ds <- add_variable(ds, name, measure = add$vars[[v]]$measure)
    ds$data[[name]] <- x
    info <- add$vars[[v]]; info$name <- name
    ds$vars[[name]] <- info
  }
  list(ds = ds, matched = sum(!is.na(i)), missing = add$data[[1]][!b %in% a])
}
