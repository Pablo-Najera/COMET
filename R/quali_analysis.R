# Análisis cualitativo: resultados de la pestaña Análisis ----------------------------------
#
# quali_run() devuelve un objeto results(), como los demás análisis, así que
# las tablas y figuras se muestran, copian y exportan igual. Los segmentos
# recuperados y las palabras en contexto llevan además sus posiciones, para
# poder ir al texto desde el visor (elementos "quali_segments" y "quali_kwic").

# Ningún análisis marcado: los elige quien investiga (Pablo, 30-12).
quali_analysis_defaults <- function() {
  list(codes = NULL, links = NULL, doc_status = "coded", doc_filters = list(), doc_add = character(0), doc_remove = character(0),
       unit = "document", subcodes = TRUE,
       freq = FALSE, matrix = FALSE, cross = FALSE, cross_rows = "codes", cross_cols = "", cross_by = "document", cross_pct = "row", map = FALSE, cooc = FALSE, cooc_by = "overlap", relations = FALSE, line = FALSE,
       codebook = FALSE, summary = FALSE, quotes = FALSE, segments = FALSE, match = "any", contains = "", words = FALSE, cloud = FALSE, kwic = FALSE, term = "",
       words_base = "all", stopwords = TRUE, min_chars = 3L, max_words = 30L, exclude_speakers = "",
       m_presence = TRUE, m_n = TRUE, m_rate = FALSE, m_pct = FALSE, plots = list())
}

# Opciones que llegan del navegador o de un archivo, con sus valores posibles.
# `codes` y `links` NULL significa todos (también los que se creen después).
quali_analysis_options <- function(x) {
  d <- quali_analysis_defaults()
  if (!is.list(x)) return(d)
  choices <- list(cross_by = c("segment", "document", "participant"), cross_pct = c("none", "row", "col"), unit = c("document", "participant"), cooc_by = c("overlap", "document"),
                  match = c("any", "all"), words_base = c("all", "coded"))
  for (k in intersect(names(d), names(x))) {
    v <- x[[k]]
    if (k == "doc_status") d[[k]] <- intersect(quali_statuses(), as.character(unlist(v)))
    else if (k %in% c("doc_add", "doc_remove")) d[[k]] <- unique(as.character(unlist(v)))
    else if (k == "doc_filters") d[[k]] <- quali_clean_filters(v)
    else if (k == "plots") d[[k]] <- quali_clean_sizes(v)
    else if (k %in% c("codes", "links")) d[k] <- list(if (is.null(v)) NULL else as.character(unlist(v)))
    else if (k %in% names(choices)) { if (isTRUE(as.character(v)[1] %in% choices[[k]])) d[[k]] <- as.character(v)[1] }
    else if (is.logical(d[[k]])) d[[k]] <- isTRUE(as.logical(v)[1])
    else if (is.integer(d[[k]])) { n <- suppressWarnings(as.integer(v)[1]); if (length(n) && !is.na(n)) d[[k]] <- min(200L, max(1L, n)) }
    else d[[k]] <- quali_line(v)
  }
  d
}

# Tamaño de cada figura (pulgadas), por su título.
quali_clean_sizes <- function(x) {
  if (!is.list(x) || is.null(names(x))) return(list())
  num <- function(v) { v <- suppressWarnings(as.numeric(unlist(v))); if (length(v) == 1 && is.finite(v)) min(30, max(1.5, v)) else NA_real_ }
  x <- lapply(names(x), function(n) if (is.list(x[[n]])) list(w = num(x[[n]]$w), h = num(x[[n]]$h), title = n))
  x <- Filter(function(z) !is.null(z) && nzchar(z$title) && !is.na(z$w) && !is.na(z$h), x)
  stats::setNames(x, vapply(x, `[[`, "", "title"))
}

# Cuánto se ha ampliado una figura, para que sus letras crezcan con ella.
quali_plot_scale <- function(title, width) {
  pc <- getOption("comet.plot_ctx")
  w <- if (is.environment(pc)) pc$sizes[[title]]$w else NULL
  if (is.null(w)) 1 else w / width
}

# Escribe en los textos con formato (markup) un nombre puesto por el usuario.
quali_esc <- function(x) gsub("*", "\\*", x, fixed = TRUE)

quali_unit_names <- function(q, unit) {
  nm <- vapply(q$docs, `[[`, "", "name")
  if (unit == "document") return(nm)
  p <- vapply(q$docs, `[[`, "", "participant")
  # Con nombres (los documentos): nzchar() los quita.
  stats::setNames(ifelse(nzchar(p), p, nm), names(nm))
}

# Segmentos de cada código (con los de los códigos que contiene, si se pide):
# lista por código de identificadores de segmento.
quali_code_segments <- function(q, codes, subcodes = TRUE) {
  stats::setNames(lapply(codes, function(k) {
    set <- if (subcodes) quali_descendants(q, k) else k
    unique(q$codings$segment[q$codings$code %in% set])
  }), codes)
}

# Caracteres cubiertos por unos segmentos, sin contar dos veces los solapados.
quali_covered <- function(start, end) {
  if (!length(start)) return(0)
  o <- order(start); start <- start[o]; end <- cummax(end[o])
  prev <- c(0, end[-length(end)])
  sum(pmax(0, end - pmax(start, prev)))
}

quali_code_label <- function(q, ids) {
  tree <- quali_tree(q)
  depth <- tree$depth[match(ids, tree$id)]
  # La sangría cuenta desde los códigos elegidos.
  depth <- depth - if (length(depth)) min(depth) else 0
  paste0(strrep("\u2003", depth), vapply(ids, function(i) q$codes[[i]]$name, ""))
}

quali_kinds <- function(q, codes) vapply(codes, function(k) length(q$codes[[k]]$levels) > 0, TRUE)

# Filtros por atributo: lista de list(attr, values) o, en los numéricos,
# list(attr, min, max), con NA donde no hay límite.
quali_clean_filters <- function(x) {
  if (!is.list(x)) return(list())
  num <- function(v) { v <- suppressWarnings(as.numeric(unlist(v))); if (length(v) == 1 && is.finite(v)) v else NA_real_ }
  Filter(Negate(is.null), unname(lapply(x, function(f) {
    if (!is.list(f) || !nzchar(quali_line(f$attr))) return(NULL)
    if (!is.null(f$values)) list(attr = quali_line(f$attr), values = as.character(unlist(f$values)))
    else list(attr = quali_line(f$attr), min = num(f$min), max = num(f$max))
  })))
}

# Documentos que entran: los de los estados elegidos (por defecto, solo los
# «Codificados») que cumplen todos los filtros, más los añadidos a mano y menos
# los quitados a mano. La misma regla, para verla en la lista, está en
# quali.js (docIncluded).
quali_select_docs <- function(q, o) {
  ids <- names(q$docs)
  ok <- vapply(q$docs, function(d) {
    d$status %in% o$doc_status && all(vapply(o$doc_filters, function(f) {
      if (!f$attr %in% q$attributes$name) return(TRUE)
      v <- d$attrs[[f$attr]] %||% ""
      if (!is.null(f$values)) return(!length(f$values) || v %in% f$values)
      if (is.na(f$min) && is.na(f$max)) return(TRUE)
      n <- suppressWarnings(as.numeric(v))
      !is.na(n) && (is.na(f$min) || n >= f$min) && (is.na(f$max) || n <= f$max)
    }, TRUE))
  }, TRUE)
  ids[(ok | ids %in% o$doc_add) & !ids %in% o$doc_remove]
}

# Preparación común: documentos, códigos y tipos de relación que entran.
quali_scope <- function(q, o) {
  docs <- quali_select_docs(q, o)
  tree <- quali_tree(q)$id
  codes <- if (is.null(o$codes)) tree else intersect(tree, o$codes)
  links <- if (is.null(o$links)) names(q$link_types) else intersect(names(q$link_types), o$links)
  q$segments <- q$segments[q$segments$doc %in% docs, , drop = FALSE]
  q$codings <- q$codings[q$codings$segment %in% q$segments$id, , drop = FALSE]
  q$links <- q$links[q$links$from %in% q$segments$id & q$links$to %in% q$segments$id & q$links$type %in% links, , drop = FALSE]
  list(q = q, docs = docs, codes = codes, types = links)
}

#' Análisis de un proyecto cualitativo
#'
#' @param q Proyecto cualitativo.
#' @param options Opciones de la pestaña Análisis; las que falten toman su
#'   valor por defecto.
#' @param lang Idioma de los resultados.
#' @param settings Ajustes (decimales, estilo...).
#' @return Objeto de [results()].
#' @export
quali_run <- function(q, options = list(), lang = "es", settings = default_settings()) {
  o <- quali_analysis_options(options)
  settings$lang <- lang
  L <- function(key, ...) tr(paste0("quali.r_", key), lang, ...)
  if (!length(q$docs)) return(results(note(L("no_docs"))))
  if (!quali_multi(q)) o <- quali_one_unit(o)
  s <- quali_scope(q, o)
  old <- with_style(settings); on.exit(options(old), add = TRUE)
  style <- clean_plot_style(settings$plot_style)
  old_style <- base::options(comet.plot_style = style); on.exit(base::options(old_style), add = TRUE)
  restore <- set_text_defaults(style); on.exit(restore(), add = TRUE)
  # Tamaños elegidos arrastrando la esquina de cada figura.
  ctx <- new.env(parent = emptyenv()); ctx$n <- 0L; ctx$by_title <- TRUE; ctx$sizes <- o$plots
  old_ctx <- base::options(comet.plot_ctx = ctx); on.exit(base::options(old_ctx), add = TRUE)
  if (!length(s$docs)) return(results(note(L("no_coded_docs"))))
  has_codes <- length(s$codes) > 0
  segs <- quali_code_segments(s$q, s$codes, o$subcodes)
  items <- list()
  add <- function(...) items <<- c(items, Filter(Negate(is.null), list(...)))
  open <- sum(vapply(q$docs[s$docs], `[[`, "", "status") != "coded")
  if (open) add(note(L("warn_open", n = open)))
  any_code <- o$freq || o$matrix || o$cooc || o$line || o$segments
  if (!any_code && !any(unlist(o[c("cross", "map", "relations", "words", "cloud", "kwic", "codebook", "summary", "quotes")])))
    return(results(note(L("choose_analysis"))))
  if (!has_codes && any_code) add(note(L(if (length(q$codes)) "choose_codes" else "no_codes")))
  if (has_codes && o$freq) add(quali_freq_table(s, segs, o, L), quali_levels_table(s, o, L))
  if (has_codes && o$matrix) add(quali_matrix_table(s, segs, o, L))
  if (o$cross) add(quali_cross_table(s, o, L))
  if (has_codes && o$cooc) do.call(add, quali_cooc(s, segs, o, L))
  if (o$map) do.call(add, quali_map_items(s, L))
  if (o$relations) do.call(add, quali_relations(s, o, L))
  if (has_codes && o$line) add(quali_line_plot(s, segs, L))
  if (o$words || o$cloud) do.call(add, quali_words_items(s, segs, o, L, lang))
  if (o$kwic) add(quali_kwic(s, o, L))
  if (o$codebook) add(quali_codebook(s, L))
  if (o$summary) add(quali_summary_table(s, L))
  if (o$quotes) add(quali_quotes(s, L))
  if (has_codes && o$segments) add(quali_retrieve(s, segs, o, L))
  if (!length(items)) items <- list(note(L("choose_analysis")))
  do.call(results, items)
}

# Con un documento por participante, contar por documentos o por participantes
# da lo mismo: se usa el documento.
quali_one_unit <- function(o) {
  o$unit <- "document"
  if (o$cross_by == "participant") o$cross_by <- "document"
  o
}

quali_docs_note <- function(s, L) L("note_docs", n = length(s$docs))

quali_freq_table <- function(s, segs, o, L) {
  q <- s$q
  unit <- quali_unit_names(q, o$unit)[s$docs]
  n_units <- length(unique(unit))
  chars <- sum(vapply(s$docs, function(d) nchar(q$docs[[d]]$text), 0L))
  sg <- q$segments
  tab <- data.frame(code = quali_code_label(q, s$codes), stringsAsFactors = FALSE)
  tab$units <- lapply(segs, function(x) {
    n <- length(unique(unit[sg$doc[sg$id %in% x]]))
    c(n, 100 * n / n_units)
  })
  tab$n <- lengths(segs)
  tab$text <- vapply(segs, function(x) {
    k <- sg[sg$id %in% x, , drop = FALSE]
    100 * sum(vapply(split(k, k$doc), function(z) quali_covered(z$start, z$end), 0)) / chars
  }, 0)
  sub <- o$subcodes && any(vapply(s$codes, function(k) length(quali_descendants(q, k)) > 1, TRUE))
  result_table(tab, list(res_col("code", L("code"), "text"),
                         res_col("units", L(if (o$unit == "document") "docs_n" else "participants_n"), "n_pct"),
                         res_col("n", L("segments"), "integer"), res_col("text", L("pct_text"), "percent")),
               title = L("freq_title"),
               notes = c(if (o$unit == "document") quali_docs_note(s, L) else L("note_participants", n = n_units), L("note_pct_text"),
                         if (sub) L("note_subcodes")))
}

# Códigos con escala: en cuántos documentos y segmentos está cada nivel.
quali_levels_table <- function(s, o, L) {
  q <- s$q; sg <- q$segments
  unit <- quali_unit_names(q, o$unit)[s$docs]
  n_units <- length(unique(unit))
  sc <- s$codes[quali_kinds(q, s$codes)]
  rows <- do.call(rbind, lapply(sc, function(k) {
    cd <- q$codings[q$codings$code == k, , drop = FALSE]
    if (!nrow(cd)) return(NULL)
    lv <- q$codes[[k]]$levels
    v <- cd$value; v[is.na(v)] <- length(lv) + 1L
    lab <- c(paste0(seq_along(lv), ". ", lv), L("level_missing"))
    keep <- seq_along(lab) <= length(lv) | lab == L("level_missing") & any(v > length(lv))
    n <- tabulate(v, length(lab))
    out <- data.frame(code = "", level = lab, n = n, stringsAsFactors = FALSE)
    out$units <- lapply(seq_along(lab), function(j) {
      m <- length(unique(unit[sg$doc[sg$id %in% cd$segment[v == j]]]))
      c(m, 100 * m / n_units)
    })
    out$pct <- 100 * n / sum(n)
    out <- out[keep, , drop = FALSE]
    out$code[1] <- q$codes[[k]]$name
    out
  }))
  if (is.null(rows)) return(NULL)
  result_table(rows, list(res_col("code", L("code"), "text"), res_col("level", L("level"), "text"),
                          res_col("units", L(if (o$unit == "document") "docs_n" else "participants_n"), "n_pct"),
                          res_col("n", L("segments"), "integer"), res_col("pct", L("pct_segments"), "percent")),
               title = L("levels_title"), notes = L("note_levels"))
}

# Matriz de recuentos con los nombres en la dimensión más corta como columnas.
quali_matrix_table <- function(s, segs, o, L) {
  q <- s$q; sg <- q$segments
  unit <- quali_unit_names(q, o$unit)[s$docs]
  units <- unique(unname(unit))
  m <- vapply(segs, function(x) tabulate(match(unit[sg$doc[sg$id %in% x]], units), length(units)), numeric(length(units)))
  m <- matrix(m, nrow = length(units), dimnames = list(units, NULL))
  codes_lab <- quali_code_label(q, s$codes)
  by_unit <- length(units) > length(s$codes)
  if (by_unit) { body <- m; rows <- units; cols <- trimws(codes_lab) } else { body <- t(m); rows <- codes_lab; cols <- units }
  tab <- data.frame(row = rows, stringsAsFactors = FALSE)
  for (j in seq_along(cols)) tab[[paste0("c", j)]] <- body[, j]
  unit_lab <- L(if (o$unit == "document") "document" else "participant")
  result_table(tab, c(list(res_col("row", if (by_unit) unit_lab else L("code"), "text")),
                      lapply(seq_along(cols), function(j) res_col(paste0("c", j), quali_esc(cols[j]), "integer"))),
               title = L(if (o$unit == "document") "matrix_title" else "matrix_title_p"), notes = L("note_matrix"))
}

# Tablas cruzadas. Filas y columnas son, cada una, un conjunto de elementos:
#   "codes"      los códigos marcados
#   "cat:<id>"   los códigos de una categoría
#   "lev:<id>"   los niveles de un código con escala
#   "attr:<n>"   los valores de un atributo
# Cada elemento es un conjunto de segmentos (códigos y niveles) o de
# documentos (atributos). NULL si no hay nada que cruzar.
quali_cross_items <- function(s, what, subcodes) {
  q <- s$q
  kind <- sub(":.*$", "", what); id <- sub("^[a-z]+:", "", what)
  if (kind == "attr") {
    if (!id %in% q$attributes$name) return(NULL)
    v <- vapply(s$docs, function(d) as.character(q$docs[[d]]$attrs[[id]] %||% ""), "")
    val <- unique(v[nzchar(v)])
    num <- suppressWarnings(as.numeric(val))
    val <- val[if (anyNA(num)) order(val) else order(num)]
    return(list(kind = "attr", name = id, labels = val, docs = lapply(val, function(x) s$docs[v == x]), missing = sum(!nzchar(v))))
  }
  if (kind == "lev") {
    k <- q$codes[[id]]
    if (is.null(k) || !length(k$levels)) return(NULL)
    cd <- q$codings[q$codings$code == id, , drop = FALSE]
    return(list(kind = "lev", name = k$name, labels = k$levels, codes = rep(id, length(k$levels)),
                segs = lapply(seq_along(k$levels), function(j) cd$segment[!is.na(cd$value) & cd$value == j]), missing = sum(is.na(cd$value))))
  }
  ids <- if (kind == "codes") s$codes else if (kind == "cat" && id %in% names(q$codes)) quali_tree(q)$id[quali_tree(q)$id %in% names(Filter(function(z) z$parent == id, q$codes))]
  if (!length(ids)) return(NULL)
  list(kind = "code", name = if (kind == "cat") q$codes[[id]]$name else "", labels = quali_code_label(q, ids), codes = ids,
       segs = unname(quali_code_segments(q, ids, subcodes)), missing = 0L)
}

# Recuentos: matriz `n` y totales de fila (`row`) y de columna (`col`).
# Por segmentos, cada celda cuenta los de la fila que coinciden o se solapan
# con alguno de la columna; por documentos o participantes, aquellos en los que
# están los dos. NA donde un código se cruza consigo mismo o con uno que lo
# contiene.
quali_cross_counts <- function(s, r, k, by) {
  q <- s$q; sg <- q$segments
  nr <- length(r$labels); nc <- length(k$labels)
  n <- matrix(0, nr, nc)
  if (by == "segment") {
    set <- function(x) if (x$kind == "attr") lapply(x$docs, function(d) which(sg$doc %in% d)) else lapply(x$segs, function(z) which(sg$id %in% z))
    a <- set(r); b <- set(k)
    touch <- function(x, y) sum(vapply(x, function(i) any(sg$doc[y] == sg$doc[i] & sg$start[y] < sg$end[i] & sg$end[y] > sg$start[i]), TRUE))
    for (i in seq_len(nr)) for (j in seq_len(nc))
      n[i, j] <- if (r$kind == "attr" || k$kind == "attr") length(intersect(a[[i]], b[[j]])) else touch(a[[i]], b[[j]])
  } else {
    unit <- quali_unit_names(q, by)[s$docs]
    set <- function(x) {
      if (x$kind != "attr") return(lapply(x$segs, function(z) unique(unname(unit[sg$doc[sg$id %in% z]]))))
      u <- lapply(x$docs, function(d) unique(unname(unit[d])))
      # Un participante con valores distintos en sus documentos no tiene grupo.
      twice <- unlist(u); twice <- unique(twice[duplicated(twice)])
      lapply(u, setdiff, twice)
    }
    a <- set(r); b <- set(k)
    for (i in seq_len(nr)) for (j in seq_len(nc)) n[i, j] <- length(intersect(a[[i]], b[[j]]))
  }
  if (r$kind != "attr" && k$kind != "attr") for (i in seq_len(nr)) for (j in seq_len(nc)) {
    x <- r$codes[i]; y <- k$codes[j]
    if (x %in% quali_descendants(q, y) || y %in% quali_descendants(q, x)) n[i, j] <- NA
  }
  list(n = n, row = lengths(a), col = lengths(b))
}

quali_cross_table <- function(s, o, L) {
  if (!nzchar(o$cross_cols)) return(note(L("cross_choose")))
  r <- quali_cross_items(s, o$cross_rows, o$subcodes); k <- quali_cross_items(s, o$cross_cols, o$subcodes)
  if (is.null(r) || is.null(k) || !length(r$labels) || !length(k$labels)) return(note(L("cross_empty")))
  for (x in list(r, k)) if (x$kind == "attr" && length(x$labels) > 15) return(note(L("cross_many", attr = quali_esc(x$name), n = length(x$labels))))
  if (length(k$labels) > 15) return(note(L("cross_wide", n = length(k$labels))))
  z <- quali_cross_counts(s, r, k, o$cross_by)
  # Por segmentos, el % de columna solo tiene sentido si la columna es un
  # atributo (cada segmento está en una sola): si no, se da el de fila.
  pct <- o$cross_pct
  if (pct == "col" && o$cross_by == "segment" && k$kind != "attr") pct <- "row"
  tab <- data.frame(row = r$labels, stringsAsFactors = FALSE)
  for (j in seq_along(k$labels)) tab[[paste0("c", j)]] <- lapply(seq_along(r$labels), function(i) {
    n <- z$n[i, j]
    if (is.na(n)) return("\u2014")
    if (pct == "none") return(n)
    base <- if (pct == "row") z$row[i] else z$col[j]
    c(n, if (base) 100 * n / base else 0)
  })
  tab$total <- z$row
  one <- c(segment = "segments", document = "docs", participant = "participants")[[o$cross_by]]
  fmt <- if (pct == "none") "integer" else "n_pct"
  head_r <- if (r$kind == "attr") quali_esc(r$name) else if (nzchar(r$name)) quali_esc(r$name) else L("code")
  cols <- lapply(seq_along(k$labels), function(j) res_col(paste0("c", j), paste0(quali_esc(trimws(k$labels[j])), if (pct == "col") paste0(" (*n* = ", z$col[j], ")")), fmt))
  what <- function(x) if (nzchar(x$name)) quali_esc(x$name) else L("codes")
  attr_miss <- sum(vapply(list(r, k), function(x) if (x$kind == "attr") x$missing else 0L, 0L))
  result_table(tab, c(list(res_col("row", head_r, "text")), cols, list(res_col("total", L("total_of", what = L(one)), "integer"))),
               title = L("cross_title", rows = what(r), cols = what(k)),
               notes = c(L(paste0("note_cross_", o$cross_by)), if (pct != "none") L(paste0("note_cross_", pct)),
                         if (r$kind != "attr" && k$kind != "attr") L("note_cross_sum"),
                         if (anyNA(z$n)) L("note_cooc_na"), if (attr_miss) L("note_no_value", n = attr_miss),
                         if ("attr" %in% c(r$kind, k$kind)) L("note_compare_test")))
}

# Coocurrencias: pares de segmentos que coinciden o se solapan (un segmento con
# los dos códigos cuenta una vez) o documentos con los dos códigos.
quali_cooc_matrix <- function(s, segs, by = "overlap") {
  sg <- s$q$segments; k <- length(segs)
  m <- matrix(NA_real_, k, k)
  if (k < 2) return(m)
  doc <- match(sg$doc, unique(sg$doc))
  for (i in 2:k) for (j in 1:(i - 1)) {
    # Un código y los que contiene coinciden siempre: no se cuentan.
    if (names(segs)[i] %in% quali_descendants(s$q, names(segs)[j]) || names(segs)[j] %in% quali_descendants(s$q, names(segs)[i])) next
    a <- match(segs[[i]], sg$id); b <- match(segs[[j]], sg$id)
    if (by == "document") { m[i, j] <- length(intersect(doc[a], doc[b])); next }
    both <- intersect(a, b); n <- length(both)
    for (x in a) {
      hit <- b[doc[b] == doc[x] & sg$start[b] < sg$end[x] & sg$end[b] > sg$start[x] & b != x]
      # Pares ya contados desde el otro lado (los dos segmentos con los dos códigos).
      if (x %in% both) hit <- hit[!(hit %in% both & hit < x)]
      n <- n + length(hit)
    }
    m[i, j] <- n
  }
  m
}

quali_cooc <- function(s, segs, o, L) {
  k <- length(segs)
  if (k < 2) return(list(note(L("cooc_two"))))
  m <- quali_cooc_matrix(s, segs, o$cooc_by)
  lab <- vapply(names(segs), function(i) s$q$codes[[i]]$name, "")
  title <- L(if (o$cooc_by == "overlap") "cooc_title" else "cooc_title_d")
  nt <- L(if (o$cooc_by == "overlap") "note_cooc" else "note_cooc_d")
  out <- list()
  if (k <= 12) {
    tab <- data.frame(code = paste0(seq_len(k), ". ", lab), stringsAsFactors = FALSE)
    for (j in seq_len(k - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(k), function(i) if (i <= j) "" else if (is.na(m[i, j])) "\u2014" else m[i, j])
    out <- list(result_table(tab, c(list(res_col("code", L("code"), "text")),
                                    lapply(seq_len(k - 1), function(j) res_col(paste0("c", j), as.character(j), "integer"))),
                             title = title, notes = c(nt, if (anyNA(m[lower.tri(m)])) L("note_cooc_na"))))
  }
  d <- expand.grid(i = seq_len(k), j = seq_len(k))
  d$n <- m[cbind(d$i, d$j)]
  d <- d[!is.na(d$n), , drop = FALSE]
  if (!nrow(d) || !any(d$n > 0)) return(c(out, list(note(L("cooc_none")))))
  short <- quali_short(lab)
  p <- ggplot2::ggplot(d, ggplot2::aes(factor(.data$j, seq_len(k)), factor(.data$i, rev(seq_len(k))), fill = .data$n)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = .data$n, colour = .data$n > .6 * max(d$n)), size = 3.2) +
    ggplot2::scale_fill_gradient(low = "#f3f5f8", high = "#2f3d4c", guide = "none") +
    ggplot2::scale_colour_manual(values = c("FALSE" = "#1f2a35", "TRUE" = "#ffffff"), guide = "none") +
    ggplot2::scale_x_discrete(labels = function(x) short[as.integer(x)]) + ggplot2::scale_y_discrete(labels = function(x) short[as.integer(x)]) +
    ggplot2::labs(x = NULL, y = NULL) + theme_apa() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 40, hjust = 1))
  c(out, list(result_plot(p, title = L("cooc_fig"), note = nt, width = min(10, 3 + .45 * k), height = min(9, 2.2 + .36 * k))))
}

quali_short <- function(x, n = 28) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)

# Relaciones entre segmentos: cada una une los códigos de un segmento con los
# del otro, o solo los que se indicaron al dibujarla (quali_link_codes()).
quali_relation_pairs <- function(s) {
  q <- s$q; l <- q$links
  out <- do.call(rbind, lapply(seq_len(nrow(l)), function(i) {
    a <- intersect(s$codes, quali_link_codes(q, l$from[i], l$from_code[i]))
    b <- intersect(s$codes, quali_link_codes(q, l$to[i], l$to_code[i]))
    if (!length(a) || !length(b)) return(NULL)
    g <- expand.grid(from = a, to = b, stringsAsFactors = FALSE)
    if (!q$link_types[[l$type[i]]]$directed) {
      swap <- match(g$from, s$codes) > match(g$to, s$codes)
      g[swap, ] <- g[swap, 2:1]
    }
    g$type <- l$type[i]; g$link <- l$id[i]
    g$doc <- q$segments$doc[match(l$from[i], q$segments$id)]
    unique(g)
  }))
  if (is.null(out)) return(NULL)
  key <- paste(out$from, out$to, out$type)
  agg <- out[!duplicated(key), c("from", "to", "type")]
  k <- paste(agg$from, agg$to, agg$type)
  agg$n <- as.integer(table(key)[k])
  agg$docs <- vapply(k, function(z) length(unique(out$doc[key == z])), 0L)
  agg <- agg[order(match(agg$type, names(q$link_types)), -agg$n, match(agg$from, s$codes)), ]
  rownames(agg) <- NULL
  agg
}

quali_arrow <- function(q, type) paste0(vapply(type, function(t) q$link_types[[t]]$name, ""),
                                        ifelse(vapply(type, function(t) q$link_types[[t]]$directed, TRUE), " \u2192", " \u2194"))

quali_relations <- function(s, o, L) {
  q <- s$q
  if (!nrow(q$links)) return(list(note(L("no_links"))))
  p <- quali_relation_pairs(s)
  if (is.null(p)) return(list(note(L("no_links_codes"))))
  nm <- function(i) unname(vapply(i, function(x) q$codes[[x]]$name, ""))
  tab <- data.frame(from = nm(p$from), rel = quali_arrow(q, p$type), to = nm(p$to), n = p$n, docs = p$docs, stringsAsFactors = FALSE)
  list(result_table(tab, list(res_col("from", L("from"), "text"), res_col("rel", L("relation"), "text"), res_col("to", L("to"), "text"),
                              res_col("n", L("links"), "integer"), res_col("docs", L("docs"), "integer")),
                    title = L("relations_title"), notes = L("note_relations")))
}

# Mapa de códigos (R/quali_map.R): la figura y, en una tabla, cada relación con
# su respaldo en los documentos incluidos.
quali_map_items <- function(s, L) {
  q <- s$q
  if (!length(q$map)) return(list(note(L("no_map"))))
  m <- quali_map_plot(q)
  k <- quali_plot_scale(L("map_title"), m$width)
  if (k != 1) m <- quali_map_plot(q, scale = k)
  out <- list(result_plot(m$plot, title = L("map_title"), note = paste(c(L("note_map"), if (any(vapply(names(q$map), function(i) q$codes[[i]]$parent %in% names(q$map), TRUE))) L("note_map_parents")), collapse = " "), width = m$width, height = m$height, keep_aspect = TRUE))
  l <- q$code_links
  if (!nrow(l)) return(out)
  sup <- lapply(seq_len(nrow(l)), function(i) quali_map_support(q, i))
  docs <- function(x) length(unique(q$segments$doc[q$segments$id %in% q$links$from[q$links$id %in% x]]))
  nm <- function(i) unname(vapply(i, function(x) q$codes[[x]]$name, ""))
  tab <- data.frame(from = nm(l$from), rel = quali_arrow(q, l$type), to = nm(l$to), n = vapply(sup, function(x) sum(x$same), 0L),
                    docs = vapply(sup, function(x) docs(x$link[x$same]), 0L), memo = quali_esc(l$memo), stringsAsFactors = FALSE)
  t <- result_table(tab, c(list(res_col("from", L("from"), "text"), res_col("rel", L("relation"), "text"), res_col("to", L("to"), "text"),
                                res_col("n", L("support"), "integer"), res_col("docs", L("docs"), "integer")),
                           if (any(nzchar(l$memo))) list(res_col("memo", L("memo"), "text"))),
                    title = L("map_table"), notes = L("note_support"))
  t$wide_text <- any(nzchar(l$memo))
  c(out, list(t))
}

quali_wrap <- function(x, width) vapply(x, function(z) paste(strwrap(z, width), collapse = "\n"), "", USE.NAMES = FALSE)

# Línea del documento: dónde aparece cada código, de principio a fin.
quali_line_plot <- function(s, segs, L) {
  q <- s$q; sg <- q$segments
  d <- do.call(rbind, lapply(seq_along(segs), function(i) {
    k <- sg[sg$id %in% segs[[i]], , drop = FALSE]
    if (!nrow(k)) return(NULL)
    len <- vapply(k$doc, function(x) nchar(q$docs[[x]]$text), 0L)
    data.frame(code = names(segs)[i], doc = k$doc, x0 = 100 * k$start / len, x1 = 100 * k$end / len, stringsAsFactors = FALSE)
  }))
  if (is.null(d)) return(note(L("no_segments")))
  used <- names(segs)[names(segs) %in% d$code]
  docs <- s$docs[s$docs %in% d$doc]
  extra <- length(docs) > 12
  docs <- utils::head(docs, 12)
  d <- d[d$doc %in% docs, , drop = FALSE]
  y <- length(used) + 1 - match(d$code, used)
  d$y <- y; d$col <- vapply(d$code, function(i) q$codes[[i]]$color, "")
  d$doc <- factor(d$doc, docs, vapply(docs, function(x) q$docs[[x]]$name, ""))
  # Una marca muy corta no se vería: ancho mínimo del 0,6 %.
  d$x1 <- pmax(d$x1, d$x0 + .6)
  p <- ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = .data$x0, xmax = .data$x1, ymin = .data$y - .36, ymax = .data$y + .36), fill = d$col) +
    ggplot2::facet_wrap(ggplot2::vars(.data$doc), ncol = if (length(docs) > 3) 2 else 1) +
    ggplot2::scale_y_continuous(breaks = seq_along(used), labels = rev(quali_short(vapply(used, function(i) q$codes[[i]]$name, ""), 26)),
                                limits = c(.5, length(used) + .5), expand = c(0, 0)) +
    ggplot2::scale_x_continuous(limits = c(0, 101), expand = c(0, 0)) + ggplot2::labs(x = L("position"), y = NULL) + theme_apa()
  nr <- if (length(docs) > 3) ceiling(length(docs) / 2) else length(docs)
  result_plot(p, title = L("line_title"), note = if (extra) L("note_line_docs"), width = if (length(docs) > 3) 9 else 7,
              height = min(18, .9 + nr * (.55 + .2 * length(used))))
}

# Libro de códigos, como tabla (se suele incluir como anexo).
quali_codebook <- function(s, L) {
  q <- s$q
  if (!length(s$codes)) return(NULL)
  get <- function(f) unname(vapply(s$codes, function(i) q$codes[[i]][[f]], ""))
  crit <- function(i) {
    k <- q$codes[[i]]
    paste(c(if (nzchar(k$include)) paste(L("include"), k$include), if (nzchar(k$exclude)) paste(L("exclude"), k$exclude),
            if (length(k$levels)) paste(L("scale"), paste0(seq_along(k$levels), " = ", k$levels, collapse = "; "))), collapse = " ")
  }
  tab <- data.frame(code = quali_code_label(q, s$codes), def = quali_esc(get("definition")), crit = quali_esc(vapply(s$codes, crit, "")),
                    ex = quali_esc(get("example")), stringsAsFactors = FALSE)
  t <- result_table(tab, list(res_col("code", L("code"), "text"), res_col("def", L("definition"), "text"), res_col("crit", L("criteria"), "text"),
                              res_col("ex", L("example"), "text")), title = L("codebook_title"))
  t$wide_text <- TRUE
  t
}

# Matriz de resúmenes: casos en filas y las columnas elegidas en la pestaña
# Matriz (por defecto, las categorías principales).
quali_matrix_codes <- function(q) {
  t <- quali_tree(q)
  k <- intersect(t$id, q$matrix$codes)
  if (length(k)) k else t$id[t$depth == 0]
}

quali_summary_table <- function(s, L) {
  q <- s$q
  codes <- quali_matrix_codes(q)
  q$docs <- q$docs[s$docs]
  cases <- quali_cases(q)
  m <- q$summaries[q$summaries$case %in% cases$case & q$summaries$code %in% codes, , drop = FALSE]
  if (!nrow(m)) return(note(L("no_summaries")))
  tab <- data.frame(case = cases$label, stringsAsFactors = FALSE)
  for (j in seq_along(codes)) {
    x <- m$text[match(paste(cases$case, codes[j]), paste(m$case, m$code))]
    tab[[paste0("c", j)]] <- ifelse(is.na(x), "", quali_esc(gsub("\n", " ", x, fixed = TRUE)))
  }
  t <- result_table(tab, c(list(res_col("case", L("case"), "text")),
                           lapply(seq_along(codes), function(j) res_col(paste0("c", j), quali_esc(q$codes[[codes[j]]]$name), "text"))),
                    title = L("summary_title"), notes = L("note_summary"))
  t$wide_text <- TRUE
  t
}

# Citas marcadas para el informe, por código, con su participante.
quali_quotes <- function(s, L) {
  q <- s$q
  q$segments <- q$segments[q$segments$quote %in% 1L, , drop = FALSE]
  if (!nrow(q$segments)) return(note(L("no_quotes")))
  s$q <- q
  o <- quali_analysis_defaults()
  d <- if (length(s$codes)) quali_retrieve_data(s, quali_code_segments(q, s$codes, FALSE), utils::modifyList(o, list(subcodes = FALSE)))
  # Las marcadas sin ningún código también son citas.
  left <- setdiff(q$segments$id, q$codings$segment)
  if (length(left)) d <- rbind(d, quali_segment_rows(q, q$segments[q$segments$id %in% left, , drop = FALSE]))
  if (is.null(d)) return(note(L("no_quotes")))
  who <- vapply(d$doc, function(i) q$docs[[i]]$participant, "")
  d$name <- ifelse(nzchar(who) & who != d$name, paste0(who, ", ", d$name), d$name)
  structure(list(type = "quali_segments", title = L("quotes_title"), groups = quali_groups(q, d, function(g) L("no_code"))), class = "comet_item")
}

# Filas de unos segmentos, sin código, como las de quali_retrieve_data().
quali_segment_rows <- function(q, sg) {
  data.frame(doc = sg$doc, start = sg$start, end = sg$end, id = sg$id, group = "",
             text = vapply(seq_len(nrow(sg)), function(i) substr(q$docs[[sg$doc[i]]]$text, sg$start[i] + 1, sg$end[i]), ""),
             par = vapply(seq_len(nrow(sg)), function(i) as.integer(quali_paragraph(q$docs[[sg$doc[i]]]$text, sg$start[i])), 0L),
             name = vapply(sg$doc, function(i) q$docs[[i]]$name, ""), level = "", memo = sg$memo, stringsAsFactors = FALSE)
}

# Texto: palabras y palabras en contexto -------------------------------------------------

quali_stopwords <- function(lang) {
  es <- paste("a al algo algun alguna algunas alguno algunos alla alli ante antes aquel aquella aquello aqui asi aun aunque bueno cada casi como con contra",
    "cual cuando cuanto de del desde despues donde dos el ella ellas ello ellos en entonces entre era eran eres es esa esas ese eso esos esta estaba estaban",
    "estado estamos estan estar estas este esto estos estoy etc fue fueron fui ha habia habian haber hace hacer hacia hago han has hasta hay he hemos hice hizo",
    "igual iba ir la las le les lo los luego mas me mi mia mientras mio mis mismo mucha muchas mucho muchos muy nada ni ningun ninguna no nos nosotros nuestra",
    "nuestro o os otra otras otro otros para pero poco por porque pues que quien se sea ser si sido siempre sin sino sobre sois solo somos son soy su sus suya",
    "suyo tal tambien tampoco tan tanto te tenemos tener tengo tenia tiene tienen todo toda todas todos tu tus un una unas uno unos usted va vale van vamos",
    "vez veces voy y ya yo")
  en <- paste("a about after again all also am an and any are as at be because been before being but by can could did do does doing down each even for from get",
    "go going got had has have having he her here hers him his how i if in into is it its just know like me more most much my no not now of off oh ok on once",
    "only or other our out over own really s same she should so some such t than that the their them then there these they this those through to too under up",
    "very was we well were what when where which while who why will with would yeah yes you your")
  strsplit(if (lang == "en") en else es, " ", fixed = TRUE)[[1]]
}

quali_fold <- function(x) chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00e0\u00e8\u00ec\u00f2\u00f9", "aeiouuaeiou", tolower(x))

# Textos que entran en el recuento de palabras, sin las intervenciones de los
# interlocutores excluidos (párrafos que empiezan por «E:»...).
quali_texts <- function(s, segs, o) {
  q <- s$q
  who <- trimws(sub(":$", "", trimws(strsplit(o$exclude_speakers, "[,;]")[[1]])))
  who <- tolower(who[nzchar(who)])
  skip <- function(line) length(who) && any(startsWith(tolower(trimws(line)), paste0(who, ":")))
  use_segs <- o$words_base == "coded"
  sg <- q$segments[q$segments$id %in% unique(unlist(segs)), , drop = FALSE]
  unlist(lapply(s$docs, function(d) {
    text <- q$docs[[d]]$text
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
    start <- c(0L, cumsum(nchar(lines) + 1L))[seq_along(lines)]
    out_line <- vapply(lines, skip, TRUE)
    if (!use_segs) return(lines[!out_line])
    k <- sg[sg$doc == d, , drop = FALSE]
    if (!nrow(k)) return(character(0))
    k <- k[order(k$start), ]
    # Los segmentos solapados se unen para no repetir palabras.
    st <- k$start[1]; en <- k$end[1]; r <- list()
    for (i in seq_len(nrow(k))[-1]) if (k$start[i] <= en) en <- max(en, k$end[i]) else { r <- c(r, list(c(st, en))); st <- k$start[i]; en <- k$end[i] }
    r <- c(r, list(c(st, en)))
    unlist(lapply(r, function(z) {
      a <- pmax(start, z[1]); b <- pmin(start + nchar(lines), z[2])
      ok <- a < b & !out_line
      substring(text, a[ok] + 1, b[ok])
    }))
  }), use.names = FALSE)
}

quali_word_counts <- function(texts, lang = "es", stopwords = TRUE, min_chars = 3L) {
  # La marca de interlocutor al principio del párrafo («Marta:») no es texto.
  texts <- sub("^[ ]*\\[?[\\p{L}\\p{N}_.]{1,20}( [\\p{L}\\p{N}_.]{1,20})?\\]?:( |$)", "", texts, perl = TRUE)
  w <- tolower(unlist(regmatches(texts, gregexpr("\\p{L}+(?:['\u2019-]\\p{L}+)*", texts, perl = TRUE))))
  w <- w[nchar(w) >= min_chars]
  if (stopwords) w <- w[!quali_fold(w) %in% quali_stopwords(lang)]
  if (!length(w)) return(data.frame(word = character(0), n = integer(0)))
  t <- table(w)
  d <- data.frame(word = names(t), n = as.integer(t), stringsAsFactors = FALSE)
  d <- d[order(-d$n, d$word), ]
  attr(d, "total") <- length(w)
  rownames(d) <- NULL
  d
}

quali_words_items <- function(s, segs, o, L, lang) {
  # Idioma de las palabras vacías: el de los textos (el que más coincide).
  texts <- quali_texts(s, segs, o)
  sample <- quali_fold(unlist(strsplit(paste(utils::head(texts, 200), collapse = " "), "[^[:alpha:]]+")))
  hits <- vapply(c("es", "en"), function(l) sum(sample %in% setdiff(quali_stopwords(l), quali_stopwords(setdiff(c("es", "en"), l)))), 0L)
  lg <- names(hits)[which.max(hits)]
  d <- quali_word_counts(texts, lg, o$stopwords, o$min_chars)
  if (!nrow(d)) return(list(note(L("no_words"))))
  top <- utils::head(d, o$max_words)
  nt <- c(L(if (o$words_base == "coded") "note_words_coded" else "note_words_all"),
          if (o$stopwords) L("note_stopwords"), if (nzchar(o$exclude_speakers)) L("note_speakers", who = quali_esc(o$exclude_speakers)))
  out <- list()
  if (o$words) {
    tab <- data.frame(word = top$word, n = top$n, pct = 100 * top$n / attr(d, "total"), stringsAsFactors = FALSE)
    out <- list(result_table(tab, list(res_col("word", L("word"), "text"), res_col("n", L("freq"), "integer"), res_col("pct", "%", "percent")),
                             title = L("words_title"), notes = nt))
  }
  if (o$cloud) {
    xy <- quali_cloud_layout(top)
    col <- rep(c("#2f3d4c", "#a67412", "#4b7fb0", "#4b8a4e", "#8d6cc0"), length.out = nrow(xy))
    p <- ggplot2::ggplot(xy, ggplot2::aes(.data$x, .data$y, label = .data$word)) +
      ggplot2::geom_text(size = xy$size * quali_plot_scale(L("cloud_title"), 7), colour = col, fontface = "bold") +
      ggplot2::coord_fixed(xlim = c(-3.4, 3.4), ylim = c(-2.1, 2.1), expand = FALSE) + theme_apa() +
      ggplot2::theme(axis.line = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                     axis.title = ggplot2::element_blank())
    lost <- nrow(top) - nrow(xy)
    out <- c(out, list(result_plot(p, title = L("cloud_title"), note = paste(c(nt, L("note_cloud"), if (lost > 0) L("note_cloud_lost", n = lost)), collapse = " "),
                                   width = 7, height = 4.6, keep_aspect = TRUE)))
  }
  out
}

# Colocación de la nube: de la palabra más frecuente a la menos, en espiral
# desde el centro, sin solaparse. Coordenadas en pulgadas; siempre igual.
quali_cloud_layout <- function(d, w = 3.35, h = 2.05) {
  size <- 3 + 9 * sqrt((d$n - min(d$n)) / max(1, max(d$n) - min(d$n)))
  if (all(d$n == d$n[1])) size[] <- 5
  # Ancho y alto aproximados del texto en negrita (mm de letra a pulgadas).
  bw <- (nchar(d$word) * size * .66 + 2) / 25.4; bh <- (size * 1.25 + .8) / 25.4
  x <- y <- rep(NA_real_, nrow(d))
  for (i in seq_len(nrow(d))) for (t in seq(0, 90, by = .15)) {
    r <- .035 * t
    cx <- r * cos(t) * 1.5; cy <- r * sin(t)
    if (abs(cx) + bw[i] / 2 > w || abs(cy) + bh[i] / 2 > h) next
    k <- which(!is.na(x))
    if (!any(abs(cx - x[k]) < (bw[i] + bw[k]) / 2 & abs(cy - y[k]) < (bh[i] + bh[k]) / 2)) { x[i] <- cx; y[i] <- cy; break }
  }
  data.frame(word = d$word, n = d$n, x = x, y = y, size = size, stringsAsFactors = FALSE)[!is.na(x), ]
}

# Palabras en contexto: cada aparición con el texto que la rodea.
quali_kwic_data <- function(q, docs, term, width = 60L) {
  # Sin tildes ni mayúsculas; «*» al final busca por el principio («ansi*»).
  t0 <- quali_fold(trimws(term))
  open <- grepl("\\*$", t0)
  t0 <- sub("\\*+$", "", t0)
  if (!nzchar(t0)) return(NULL)
  pat <- paste0("(?<![\\p{L}\\p{N}])", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", t0), if (open) "[\\p{L}\\p{N}]*" else "", "(?![\\p{L}\\p{N}])")
  do.call(rbind, lapply(docs, function(d) {
    text <- q$docs[[d]]$text
    low <- quali_fold(text)
    # Al pasar a minúsculas, algún carácter raro podría cambiar de longitud.
    if (nchar(low) != nchar(text)) low <- text
    # Línea a línea: en un texto muy largo con tildes, de una vez es lento.
    lines <- strsplit(low, "\n", fixed = TRUE)[[1]]
    m <- gregexpr(pat, lines, perl = TRUE)
    hit <- which(vapply(m, `[`, 0L, 1L) > 0)
    if (!length(hit)) return(NULL)
    offset <- c(0L, cumsum(nchar(lines) + 1L))
    st <- unlist(lapply(hit, function(i) as.integer(m[[i]]) + offset[i]))
    en <- st + unlist(lapply(hit, function(i) attr(m[[i]], "match.length"))) - 1L
    flat <- gsub("\n", " ", text, fixed = TRUE)
    data.frame(doc = d, start = st - 1L, end = en, left = substring(flat, pmax(1, st - width), st - 1), key = substring(flat, st, en),
               right = substring(flat, en + 1, en + width), stringsAsFactors = FALSE)
  }))
}

quali_kwic <- function(s, o, L) {
  if (!nzchar(o$term)) return(note(L("choose_term")))
  k <- quali_kwic_data(s$q, s$docs, o$term)
  if (is.null(k)) return(note(L("term_none", term = quali_esc(o$term))))
  total <- nrow(k); k <- utils::head(k, 300)
  k$name <- vapply(k$doc, function(d) s$q$docs[[d]]$name, "")
  structure(list(type = "quali_kwic", data = k, title = L("kwic_title", term = o$term),
                 note = L(if (total > 300) "note_kwic_max" else "note_kwic", n = total, d = length(unique(k$doc)))), class = "comet_item")
}

# Segmentos recuperados: los de cualquiera de los códigos elegidos o, con
# «todos», las zonas del texto en las que coinciden todos.
quali_retrieve_data <- function(s, segs, o) {
  q <- s$q; sg <- q$segments
  pick <- if (o$match == "all" && length(segs) > 1) {
    cur <- sg[sg$id %in% segs[[1]], c("doc", "start", "end")]
    for (x in segs[-1]) {
      b <- sg[sg$id %in% x, c("doc", "start", "end")]
      cur <- do.call(rbind, lapply(seq_len(nrow(cur)), function(i) {
        z <- b[b$doc == cur$doc[i] & b$start < cur$end[i] & b$end > cur$start[i], , drop = FALSE]
        if (nrow(z)) data.frame(doc = z$doc, start = pmax(z$start, cur$start[i]), end = pmin(z$end, cur$end[i]), stringsAsFactors = FALSE)
      }))
      if (is.null(cur)) break
    }
    if (is.null(cur) || !nrow(cur)) return(NULL)
    cur <- unique(cur); cur$group <- ""; cur$id <- ""
    cur
  } else {
    # Cada código con sus segmentos directos: los de un código que contiene
    # otros ya salen en los suyos.
    direct <- quali_code_segments(q, names(segs), FALSE)
    # Con los subcódigos incluidos, también los que cuelgan de uno elegido.
    if (o$subcodes) {
      all <- unique(unlist(lapply(names(segs), function(k) quali_descendants(q, k))))
      direct <- quali_code_segments(q, quali_tree(q)$id[quali_tree(q)$id %in% all], FALSE)
    }
    do.call(rbind, lapply(names(direct), function(k) {
      z <- sg[sg$id %in% direct[[k]], c("doc", "start", "end", "id")]
      if (nrow(z)) { z$group <- k; z }
    }))
  }
  if (is.null(pick) || !nrow(pick)) return(NULL)
  pick$text <- ""; pick$par <- 0L
  for (d in unique(pick$doc)) {
    i <- which(pick$doc == d); text <- q$docs[[d]]$text
    ch <- strsplit(text, "")[[1]]
    pick$text[i] <- vapply(i, function(k) paste(ch[(pick$start[k] + 1):pick$end[k]], collapse = ""), "")
    pick$par[i] <- quali_paragraph(text, pick$start[i])
  }
  if (nzchar(o$contains)) pick <- pick[grepl(quali_fold(o$contains), quali_fold(pick$text), fixed = TRUE), , drop = FALSE]
  if (!nrow(pick)) return(NULL)
  pick$name <- vapply(pick$doc, function(d) q$docs[[d]]$name, "")
  v <- q$codings$value[match(paste(pick$id, pick$group), paste(q$codings$segment, q$codings$code))]
  pick$level <- vapply(seq_along(v), function(i) if (is.na(v[i])) "" else q$codes[[pick$group[i]]]$levels[v[i]], "")
  pick$memo <- sg$memo[match(pick$id, sg$id)]
  pick$memo[is.na(pick$memo)] <- ""
  pick[order(match(pick$group, quali_tree(q)$id), match(pick$doc, names(q$docs)), pick$start), ]
}

quali_retrieve <- function(s, segs, o, L) {
  d <- quali_retrieve_data(s, segs, o)
  if (is.null(d)) return(note(L("no_segments")))
  groups <- quali_groups(s$q, d, function(g) paste(vapply(names(segs), function(i) s$q$codes[[i]]$name, ""), collapse = " + "))
  structure(list(type = "quali_segments", title = L("segments_title"), groups = groups), class = "comet_item")
}

quali_path <- function(q, id) {
  p <- character(0)
  while (nzchar(id)) { p <- c(q$codes[[id]]$name, p); id <- q$codes[[id]]$parent }
  paste(p, collapse = " \u203a ")
}

# Grupos de segmentos por código; `other` da el nombre del grupo sin código.
quali_groups <- function(q, d, other) lapply(unique(d$group), function(g) {
  list(label = if (nzchar(g)) quali_path(q, g) else other(g), color = if (nzchar(g)) q$codes[[g]]$color else "", rows = d[d$group == g, , drop = FALSE])
})

# Los elementos propios, como tablas normales, para exportarlos (Word, PDF...).
quali_plain_items <- function(res, lang = "es") {
  L <- function(key, ...) tr(paste0("quali.r_", key), lang, ...)
  res$items <- lapply(res$items, function(it) {
    if (it$type == "quali_kwic")
      return(result_table(data.frame(l = quali_esc(it$data$left), k = paste0("**", it$data$key, "**"), r = quali_esc(it$data$right), d = it$data$name),
                          list(res_col("l", L("before"), "text"), res_col("k", L("word"), "text"), res_col("r", L("after"), "text"),
                               res_col("d", L("document"), "text")), title = it$title, notes = it$note))
    if (it$type == "quali_segments") {
      d <- do.call(rbind, lapply(it$groups, function(g) data.frame(
        code = c(g$label, rep("", nrow(g$rows) - 1)), text = quali_esc(gsub("\n", " / ", g$rows$text, fixed = TRUE)),
        doc = paste0(g$rows$name, ", ", L("par"), " ", g$rows$par, ifelse(nzchar(g$rows$level), paste0(" (", g$rows$level, ")"), "")))))
      return(result_table(d, list(res_col("code", L("code"), "text"), res_col("text", L("segment"), "text"), res_col("doc", L("document"), "text")),
                          title = it$title))
    }
    it$resizable <- NULL
    it
  })
  res
}
