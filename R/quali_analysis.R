# Análisis cualitativo: resultados de la pestaña Análisis ----------------------------------
#
# quali_run() devuelve un objeto results(), como los demás análisis, así que
# las tablas y figuras se muestran, copian y exportan igual. Los segmentos
# recuperados y las palabras en contexto llevan además sus posiciones, para
# poder ir al texto desde el visor (elementos "quali_segments" y "quali_kwic").

quali_analysis_defaults <- function() {
  list(codes = NULL, links = NULL, scope = "started", unit = "document", subcodes = TRUE, group = "",
       freq = TRUE, matrix = TRUE, compare = FALSE, cooc = FALSE, cooc_by = "overlap", relations = FALSE, line = FALSE,
       codebook = FALSE, segments = TRUE, match = "any", contains = "", words = FALSE, cloud = FALSE, kwic = FALSE, term = "",
       words_base = "all", stopwords = TRUE, min_chars = 3L, max_words = 30L, exclude_speakers = "",
       m_presence = TRUE, m_n = TRUE, m_rate = FALSE, m_pct = FALSE, coded_only = TRUE)
}

# Opciones que llegan del navegador o de un archivo, con sus valores posibles.
# `codes` y `links` NULL significa todos (también los que se creen después).
quali_analysis_options <- function(x) {
  d <- quali_analysis_defaults()
  if (!is.list(x)) return(d)
  choices <- list(scope = c("started", "coded"), unit = c("document", "participant"), cooc_by = c("overlap", "document"),
                  match = c("any", "all"), words_base = c("all", "coded"))
  for (k in intersect(names(d), names(x))) {
    v <- x[[k]]
    if (k %in% c("codes", "links")) d[k] <- list(if (is.null(v)) NULL else as.character(unlist(v)))
    else if (k %in% names(choices)) { if (isTRUE(as.character(v)[1] %in% choices[[k]])) d[[k]] <- as.character(v)[1] }
    else if (is.logical(d[[k]])) d[[k]] <- isTRUE(as.logical(v)[1])
    else if (is.integer(d[[k]])) { n <- suppressWarnings(as.integer(v)[1]); if (length(n) && !is.na(n)) d[[k]] <- min(200L, max(1L, n)) }
    else d[[k]] <- quali_line(v)
  }
  d
}

# Escribe en los textos con formato (markup) un nombre puesto por el usuario.
quali_esc <- function(x) gsub("*", "\\*", x, fixed = TRUE)

quali_unit_names <- function(q, unit) {
  nm <- vapply(q$docs, `[[`, "", "name")
  if (unit == "document") return(nm)
  p <- vapply(q$docs, `[[`, "", "participant")
  ifelse(nzchar(p), p, nm)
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

# Preparación común: documentos, códigos y tipos de relación que entran.
quali_scope <- function(q, o) {
  status <- vapply(q$docs, `[[`, "", "status")
  docs <- names(q$docs)[status %in% (if (o$scope == "coded") "coded" else c("coding", "coded"))]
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
  s <- quali_scope(q, o)
  old <- with_style(settings); on.exit(options(old), add = TRUE)
  style <- clean_plot_style(settings$plot_style)
  old_style <- base::options(comet.plot_style = style); on.exit(base::options(old_style), add = TRUE)
  restore <- set_text_defaults(style); on.exit(restore(), add = TRUE)
  if (!length(s$docs)) return(results(note(L("no_coded_docs"))))
  has_codes <- length(s$codes) > 0
  segs <- quali_code_segments(s$q, s$codes, o$subcodes)
  items <- list()
  add <- function(...) items <<- c(items, Filter(Negate(is.null), list(...)))
  any_code <- o$freq || o$matrix || o$compare || o$cooc || o$line || o$segments
  if (!has_codes && any_code) add(note(L(if (length(q$codes)) "choose_codes" else "no_codes")))
  if (has_codes && o$freq) add(quali_freq_table(s, segs, o, L), quali_levels_table(s, L))
  if (has_codes && o$matrix) add(quali_matrix_table(s, segs, o, L))
  if (has_codes && o$compare) add(quali_compare_table(s, segs, o, L))
  if (has_codes && o$cooc) do.call(add, quali_cooc(s, segs, o, L))
  if (o$relations) do.call(add, quali_relations(s, o, L))
  if (has_codes && o$line) add(quali_line_plot(s, segs, L))
  if (o$words || o$cloud) do.call(add, quali_words_items(s, segs, o, L, lang))
  if (o$kwic) add(quali_kwic(s, o, L))
  if (o$codebook) add(quali_codebook(s, L))
  if (has_codes && o$segments) add(quali_retrieve(s, segs, o, L))
  if (!length(items)) items <- list(note(L("choose_analysis")))
  do.call(results, items)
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

# Códigos con escala: cuántos segmentos hay en cada nivel.
quali_levels_table <- function(s, L) {
  q <- s$q
  sc <- s$codes[quali_kinds(q, s$codes)]
  rows <- do.call(rbind, lapply(sc, function(k) {
    v <- q$codings$value[q$codings$code == k]
    if (!length(v)) return(NULL)
    lv <- q$codes[[k]]$levels
    n <- tabulate(v[!is.na(v)], length(lv))
    out <- data.frame(code = c(q$codes[[k]]$name, rep("", length(lv) - 1)), level = paste0(seq_along(lv), ". ", lv), n = n,
                      pct = if (sum(n)) 100 * n / sum(n) else NA_real_, m = NA_real_, stringsAsFactors = FALSE)
    out$m[1] <- mean(v, na.rm = TRUE)
    if (anyNA(v)) out <- rbind(out, data.frame(code = "", level = L("level_missing"), n = sum(is.na(v)), pct = NA, m = NA))
    out
  }))
  if (is.null(rows)) return(NULL)
  rows$m <- lapply(rows$m, function(x) if (is.na(x)) "" else x)
  rows$pct <- lapply(seq_len(nrow(rows)), function(i) if (is.na(rows$pct[i])) "" else rows$pct[i])
  result_table(rows, list(res_col("code", L("code"), "text"), res_col("level", L("level"), "text"), res_col("n", L("segments"), "integer"),
                          res_col("pct", "%", "percent"), res_col("m", L("mean_level"), "number")),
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

quali_compare_table <- function(s, segs, o, L) {
  q <- s$q; sg <- q$segments
  if (!nzchar(o$group) || !o$group %in% q$attributes$name) return(note(L("choose_group")))
  unit <- quali_unit_names(q, o$unit)[s$docs]
  val <- vapply(s$docs, function(d) as.character(q$docs[[d]]$attrs[[o$group]] %||% ""), "")
  # Un participante con valores distintos en sus documentos no se puede asignar a un grupo.
  per <- tapply(val, unit, function(v) { v <- unique(v[nzchar(v)]); if (length(v) == 1) v else NA_character_ })
  groups <- sort(unique(per[!is.na(per)]))
  if (length(groups) < 2) return(note(L("group_one", attr = quali_esc(o$group))))
  if (length(groups) > 8) return(note(L("group_many", attr = quali_esc(o$group), n = length(groups))))
  tab <- data.frame(code = quali_code_label(q, s$codes), stringsAsFactors = FALSE)
  size <- vapply(groups, function(g) sum(per == g, na.rm = TRUE), 0L)
  for (j in seq_along(groups)) {
    members <- names(per)[!is.na(per) & per == groups[j]]
    tab[[paste0("g", j)]] <- lapply(segs, function(x) {
      n <- length(intersect(unique(unit[sg$doc[sg$id %in% x]]), members))
      c(n, 100 * n / size[j])
    })
  }
  cols <- lapply(seq_along(groups), function(j) res_col(paste0("g", j), paste0(quali_esc(groups[j]), " (*n* = ", size[j], ")"), "n_pct"))
  result_table(tab, c(list(res_col("code", L("code"), "text")), cols), title = L("compare_title", attr = quali_esc(o$group)),
               notes = c(L(if (o$unit == "document") "note_compare_d" else "note_compare_p"),
                         if (anyNA(per)) L("note_no_group", n = sum(is.na(per))), L("note_compare_test")))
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

# Relaciones entre códigos: cada relación entre dos segmentos une los códigos
# de uno con los del otro.
quali_relation_pairs <- function(s) {
  q <- s$q; l <- q$links
  out <- do.call(rbind, lapply(seq_len(nrow(l)), function(i) {
    a <- intersect(s$codes, q$codings$code[q$codings$segment == l$from[i]])
    b <- intersect(s$codes, q$codings$code[q$codings$segment == l$to[i]])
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

quali_relations <- function(s, o, L) {
  q <- s$q
  if (!nrow(q$links)) return(list(note(L("no_links"))))
  p <- quali_relation_pairs(s)
  if (is.null(p)) return(list(note(L("no_links_codes"))))
  nm <- function(i) unname(vapply(i, function(x) q$codes[[x]]$name, ""))
  dir <- vapply(p$type, function(t) q$link_types[[t]]$directed, TRUE)
  tab <- data.frame(from = nm(p$from), rel = paste0(vapply(p$type, function(t) q$link_types[[t]]$name, ""), ifelse(dir, " \u2192", " \u2194")),
                    to = nm(p$to), n = p$n, docs = p$docs, stringsAsFactors = FALSE)
  t1 <- result_table(tab, list(res_col("from", L("from"), "text"), res_col("rel", L("relation"), "text"), res_col("to", L("to"), "text"),
                               res_col("n", L("links"), "integer"), res_col("docs", L("docs"), "integer")),
                     title = L("relations_title"), notes = L("note_relations"))
  # Mapa: códigos en círculo; grosor según el número de relaciones.
  ids <- s$codes[s$codes %in% c(p$from, p$to)]
  k <- length(ids)
  ang <- pi / 2 - 2 * pi * (seq_len(k) - 1) / max(k, 1)
  xy <- data.frame(id = ids, x = cos(ang), y = sin(ang), lab = quali_wrap(nm(ids), 18),
                   col = vapply(ids, function(i) q$codes[[i]]$color, ""), stringsAsFactors = FALSE)
  e <- p[p$from != p$to, , drop = FALSE]
  g <- ggplot2::ggplot()
  if (nrow(e)) {
    a <- match(e$from, ids); b <- match(e$to, ids)
    dx <- xy$x[b] - xy$x[a]; dy <- xy$y[b] - xy$y[a]; len <- sqrt(dx^2 + dy^2)
    gap <- .13
    ed <- data.frame(x = xy$x[a] + dx / len * gap, y = xy$y[a] + dy / len * gap, xend = xy$x[b] - dx / len * gap, yend = xy$y[b] - dy / len * gap,
                     n = e$n, type = factor(vapply(e$type, function(t) q$link_types[[t]]$name, ""),
                                            levels = unique(vapply(q$link_types, `[[`, "", "name"))),
                     dir = vapply(e$type, function(t) q$link_types[[t]]$directed, TRUE))
    for (d in c(TRUE, FALSE)) if (any(ed$dir == d)) for (w in unique(ed$n[ed$dir == d])) {
      z <- ed[ed$dir == d & ed$n == w, , drop = FALSE]
      g <- g + ggplot2::geom_curve(data = z, ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend, linetype = .data$type),
                                   curvature = .16, colour = "#4b5f73", alpha = .8, linewidth = .6 + 1.4 * (w - 1) / max(1, max(ed$n) - 1), show.legend = FALSE,
                                   arrow = ggplot2::arrow(length = ggplot2::unit(7, "pt"), ends = if (d) "last" else "both", type = "closed"))
    }
    # Segmentos de longitud cero: solo dan la leyenda, sin puntas de flecha.
    g <- g + ggplot2::geom_segment(data = ed, ggplot2::aes(.data$x, .data$y, xend = .data$x, yend = .data$y, linetype = .data$type), colour = "#4b5f73")
  }
  g <- g + ggplot2::geom_point(data = xy, ggplot2::aes(.data$x, .data$y), colour = xy$col, size = 9) +
    ggplot2::geom_text(data = xy, ggplot2::aes(.data$x * 1.2, .data$y * 1.16, label = .data$lab,
                                               hjust = ifelse(abs(.data$x) < .2, .5, ifelse(.data$x > 0, 0, 1))), size = 3.4, lineheight = .9) +
    ggplot2::coord_equal(xlim = c(-2, 2), ylim = c(-1.35, 1.35), clip = "off") + ggplot2::labs(linetype = NULL) + theme_apa() +
    ggplot2::theme(axis.line = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   axis.title = ggplot2::element_blank())
  self <- any(p$from == p$to)
  list(t1, result_plot(g, title = L("relations_fig"), note = paste(c(L("note_relations_fig"), if (self) L("note_relations_self")), collapse = " "),
                       width = 7.5, height = 5.4))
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
  texts <- sub("^[ ]*[\\p{L}\\p{N}_.]{1,20}( [\\p{L}\\p{N}_.]{1,20})?:( |$)", "", texts, perl = TRUE)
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
      ggplot2::geom_text(size = xy$size, colour = col, fontface = "bold") +
      ggplot2::coord_fixed(xlim = c(-3.4, 3.4), ylim = c(-2.1, 2.1), expand = FALSE) + theme_apa() +
      ggplot2::theme(axis.line = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                     axis.title = ggplot2::element_blank())
    lost <- nrow(top) - nrow(xy)
    out <- c(out, list(result_plot(p, title = L("cloud_title"), note = paste(c(nt, L("note_cloud"), if (lost > 0) L("note_cloud_lost", n = lost)), collapse = " "),
                                   width = 7, height = 4.6)))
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
  tree <- quali_tree(s$q)
  path <- function(id) { p <- character(0); while (nzchar(id)) { p <- c(s$q$codes[[id]]$name, p); id <- s$q$codes[[id]]$parent }; paste(p, collapse = " \u203a ") }
  groups <- lapply(unique(d$group), function(g) {
    list(label = if (nzchar(g)) path(g) else paste(vapply(names(segs), function(i) s$q$codes[[i]]$name, ""), collapse = " + "),
         color = if (nzchar(g)) s$q$codes[[g]]$color else "", rows = d[d$group == g, , drop = FALSE])
  })
  structure(list(type = "quali_segments", title = L("segments_title"), groups = groups), class = "comet_item")
}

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
    it
  })
  res
}
