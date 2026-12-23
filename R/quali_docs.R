# Análisis cualitativo: exportar los documentos codificados --------------------------------
#
# El texto de cada documento con sus segmentos resaltados en el color de sus
# códigos y, detrás de cada segmento, el nombre de los códigos (el color solo no
# basta: los códigos heredan el de su categoría y un segmento puede tener
# varios). En Word, los nombres pueden ir como comentarios al margen. Al final
# de cada documento, una nota con lo que significa cada color.

# Color del código sobre blanco, como fondo claro del texto.
quali_tint <- function(col, a = .3) {
  z <- grDevices::col2rgb(col)[, 1]
  sprintf("#%02x%02x%02x", round(255 - (255 - z[1]) * a), round(255 - (255 - z[2]) * a), round(255 - (255 - z[3]) * a))
}

# Un documento en párrafos y trozos. Cada trozo lleva los segmentos que lo
# cubren (`on`) y los que terminan en él (`ends`).
quali_doc_pieces <- function(q, id) {
  text <- q$docs[[id]]$text
  sg <- q$segments[q$segments$doc == id, , drop = FALSE]
  sg <- sg[order(sg$start, -sg$end), , drop = FALSE]
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  from <- c(0L, cumsum(nchar(lines) + 1L))[seq_along(lines)]
  lapply(which(nzchar(trimws(lines))), function(i) {
    a <- from[i]; b <- a + nchar(lines[i])
    here <- sg[sg$start < b & sg$end > a, , drop = FALSE]
    cut <- sort(unique(c(a, b, pmax(a, here$start), pmin(b, here$end))))
    lapply(seq_len(length(cut) - 1), function(k) list(
      text = substr(lines[i], cut[k] - a + 1, cut[k + 1] - a), start = cut[k], end = cut[k + 1],
      on = here$id[here$start <= cut[k] & here$end >= cut[k + 1]], ends = here$id[here$end == cut[k + 1]],
      # El salto entre párrafos no se codifica: un segmento puede acabar en él.
      starts = here$id[pmax(here$start, a) == cut[k]]))
  })
}

# Nombres de los códigos de un segmento, con el nivel en los que tienen escala.
quali_segment_labels <- function(q, segment, order = quali_tree(q)$id) {
  cd <- q$codings[q$codings$segment == segment, , drop = FALSE]
  cd <- cd[order(match(cd$code, order)), , drop = FALSE]
  lapply(seq_len(nrow(cd)), function(i) {
    k <- q$codes[[cd$code[i]]]
    list(code = k$id, color = k$color,
         label = paste0(k$name, if (length(k$levels)) paste0(": ", if (is.na(cd$value[i])) "?" else k$levels[cd$value[i]])))
  })
}

quali_doc_line <- function(q, d, lang) {
  at <- unlist(lapply(q$attributes$name, function(a) if (nzchar(d$attrs[[a]] %||% "")) paste0(a, ": ", d$attrs[[a]])))
  paste(c(if (nzchar(d$participant)) d$participant, at, tr(paste0("quali.js.st_", d$status), lang)), collapse = " \u00b7 ")
}

# Códigos que aparecen en un documento, en el orden del libro.
quali_doc_codes <- function(q, id) {
  s <- q$segments$id[q$segments$doc == id]
  k <- q$codings$code[q$codings$segment %in% s]
  t <- quali_tree(q)$id
  t <- t[t %in% k]
  data.frame(code = t, n = as.integer(table(factor(k, t))), stringsAsFactors = FALSE)
}

#' Exporta los documentos codificados
#'
#' @param q Proyecto cualitativo.
#' @param file Archivo de destino.
#' @param format `"docx"`, `"pdf"` o `"html"`.
#' @param docs Identificadores de los documentos; `NULL`, todos los que tienen
#'   segmentos.
#' @param comments En Word, los códigos y los memos como comentarios al margen;
#'   si no, los nombres van detrás de cada segmento.
#' @param memos Si se incluyen los memos de los segmentos y los documentos.
#' @param settings Ajustes de los resultados (idioma).
#' @return `file`, de forma invisible.
#' @export
quali_export_documents <- function(q, file, format = "docx", docs = NULL, comments = FALSE, memos = FALSE, settings = default_settings()) {
  docs <- if (is.null(docs)) names(q$docs)[names(q$docs) %in% q$segments$doc] else intersect(names(q$docs), docs)
  if (!length(docs)) quali_stop("quali.err_no_docs")
  if (format == "docx") return(quali_docs_docx(q, docs, file, comments, memos, settings$lang))
  page <- quali_docs_html(q, docs, memos, settings, print = format == "pdf")
  if (format == "pdf") export_print_pdf(page, file, settings$lang) else writeLines(enc2utf8(page), file, useBytes = TRUE)
  invisible(file)
}

quali_docs_html <- function(q, docs, memos, settings, print = FALSE) {
  lang <- settings$lang
  L <- function(key, ...) tr(paste0("quali.d_", key), lang, ...)
  tags <- htmltools::tags
  tree <- quali_tree(q)$id
  body <- lapply(docs, function(id) {
    d <- q$docs[[id]]
    noted <- if (memos) q$segments$id[q$segments$doc == id & nzchar(q$segments$memo)] else character(0)
    noted <- noted[order(q$segments$end[match(noted, q$segments$id)])]
    pars <- lapply(quali_doc_pieces(q, id), function(p) tags$p(lapply(p, function(z) {
      cols <- unique(unlist(lapply(z$on, function(s) vapply(quali_segment_labels(q, s, tree), `[[`, "", "color"))))
      # Con varios colores, una franja de cada uno, como en el visor.
      st <- if (length(cols) > 1) {
        at <- 100 * (0:length(cols)) / length(cols)
        paste0("background-image:linear-gradient(to bottom,", paste0(vapply(cols, quali_tint, ""), " ", at[-length(at)], "%,", vapply(cols, quali_tint, ""), " ", at[-1], "%", collapse = ","), ");border-color:", cols[length(cols)])
      } else if (length(cols)) paste0("background:", quali_tint(cols), ";border-color:", cols)
      ends <- lapply(z$ends, function(s) htmltools::tagList(
        lapply(quali_segment_labels(q, s, tree), function(k) tags$span(class = "qd-tag", style = paste0("background:", quali_tint(k$color, .18), ";border-color:", k$color), k$label)),
        if (s %in% noted) tags$sup(match(s, noted))))
      htmltools::tagList(if (length(z$on)) tags$span(class = paste("qd-hl", if (!length(cols)) "qd-plain"), style = st, z$text) else z$text, ends)
    })))
    k <- quali_doc_codes(q, id)
    tags$section(class = "cm-export-analysis qd-doc",
      tags$h1(class = "cm-export-title", d$name), tags$p(class = "qd-line", quali_doc_line(q, d, lang)),
      tags$div(class = "qd-text", pars),
      if (nrow(k)) tags$div(class = "qd-key", tags$p(note_label(lang), L("key")), tags$ul(lapply(seq_len(nrow(k)), function(i) {
        c1 <- q$codes[[k$code[i]]]
        tags$li(tags$span(class = "qd-chip", style = paste0("background:", quali_tint(c1$color), ";border-color:", c1$color)), quali_path(q, k$code[i]),
                tags$span(class = "qd-n", L(if (k$n[i] == 1) "one" else "many", n = k$n[i])))
      }))),
      if (memos && (length(noted) || nzchar(d$memo))) tags$div(class = "qd-key", tags$p(tags$strong(L("memos"))),
        if (nzchar(d$memo)) tags$p(d$memo),
        tags$ol(lapply(noted, function(s) tags$li(q$segments$memo[q$segments$id == s])))))
  })
  css <- paste0(".qd-line{color:#5b6470;font-size:13px;margin:-6px 0 14px}.qd-text p{margin:0 0 .6em;line-height:1.9;overflow-wrap:anywhere}",
                ".qd-hl{border-bottom:2px solid;padding:1px 0;-webkit-box-decoration-break:clone;box-decoration-break:clone}.qd-plain{border-bottom:2px dotted #8b97a3}",
                ".qd-tag{display:inline-block;font-size:.72em;line-height:1.35;padding:0 5px;margin:0 2px;border:1px solid;border-radius:4px}",
                ".qd-key{break-inside:avoid;border-top:1px solid #d8dbe0;margin-top:18px;padding-top:8px;font-size:13px}.qd-key p{margin:0 0 4px}.qd-key ul{list-style:none;margin:0;padding:0}.qd-key li{margin:2px 0}",
                ".qd-chip{display:inline-block;width:22px;height:11px;border-bottom:2px solid;margin-right:8px}.qd-n{color:#5b6470;margin-left:8px}",
                "body{-webkit-print-color-adjust:exact;print-color-adjust:exact}")
  export_page(htmltools::tagList(body), settings, L("title"), print, css)
}

quali_docs_docx <- function(q, docs, file, comments, memos, lang) {
  L <- function(key, ...) tr(paste0("quali.d_", key), lang, ...)
  tree <- quali_tree(q)$id
  run <- function(text, fill = NULL, line = NULL, size = NULL, sup = FALSE, color = NULL, italic = FALSE, bold = FALSE) {
    hex <- function(x) toupper(sub("#", "", x))
    props <- paste(c(if (bold) "<w:b/>", if (italic) "<w:i/>", if (!is.null(color)) sprintf("<w:color w:val=\"%s\"/>", hex(color)),
                     if (!is.null(size)) sprintf("<w:sz w:val=\"%d\"/><w:szCs w:val=\"%d\"/>", size, size),
                     if (!is.null(line)) sprintf("<w:u w:val=\"%s\" w:color=\"%s\"/>", if (is.null(fill)) "dotted" else "single", hex(line)),
                     if (!is.null(fill)) sprintf("<w:shd w:val=\"clear\" w:color=\"auto\" w:fill=\"%s\"/>", hex(fill)),
                     if (sup) "<w:vertAlign w:val=\"superscript\"/>"), collapse = "")
    paste0("<w:r>", if (nzchar(props)) paste0("<w:rPr>", props, "</w:rPr>"), "<w:t xml:space=\"preserve\">", xml_escape(text), "</w:t></w:r>")
  }
  out <- c(docx_par(run(L("title")), style = "Title"), docx_par(run(export_subtitle(list(lang = lang))), style = "Subtitle"))
  notes <- character(0); cid <- 0L
  for (n in seq_along(docs)) {
    id <- docs[n]; d <- q$docs[[id]]
    noted <- if (memos && !comments) q$segments$id[q$segments$doc == id & nzchar(q$segments$memo)] else character(0)
    noted <- noted[order(q$segments$end[match(noted, q$segments$id)])]
    out <- c(out, docx_par(run(d$name), style = "Heading1", page_break = n > 1), docx_par(run(quali_doc_line(q, d, lang), color = "#595959", size = 20), after = 160))
    ids <- list(); open <- character(0)
    for (p in quali_doc_pieces(q, id)) {
      x <- character(0)
      for (z in p) {
        # Comentarios: uno por segmento, desde donde empieza hasta donde acaba.
        if (comments) for (s in setdiff(z$starts, open)) if (z$start == q$segments$start[q$segments$id == s] || is.null(ids[[s]])) {
          ids[[s]] <- cid; cid <- cid + 1L; open <- c(open, s)
          lab <- vapply(quali_segment_labels(q, s, tree), function(k) { pa <- q$codes[[k$code]]$parent; paste0(if (nzchar(pa)) paste0(quali_path(q, pa), " \u203a "), k$label) }, "")
          memo <- q$segments$memo[q$segments$id == s]
          txt <- c(lab, if (memos && nzchar(memo)) strsplit(paste0(L("memo"), " ", memo), "\n", fixed = TRUE)[[1]])
          if (!length(txt)) txt <- L("no_code")
          notes <- c(notes, sprintf("<w:comment w:id=\"%d\" w:author=\"COMET\" w:date=\"%s\" w:initials=\"Q\">%s</w:comment>", ids[[s]],
                                    format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), paste(vapply(txt, function(t) docx_par(run(t, size = 20), after = 0), ""), collapse = "")))
          x <- c(x, sprintf("<w:commentRangeStart w:id=\"%d\"/>", ids[[s]]))
        }
        # Los más cortos son los interiores: su color es el del fondo y el del
        # segmento que los contiene, el del subrayado.
        on <- z$on[order((q$segments$end - q$segments$start)[match(z$on, q$segments$id)])]
        cols <- unique(unlist(lapply(on, function(s) vapply(quali_segment_labels(q, s, tree), `[[`, "", "color"))))
        x <- c(x, if (length(cols)) run(z$text, quali_tint(cols[1]), cols[min(2, length(cols))]) else if (length(z$on)) run(z$text, line = "#8b97a3") else run(z$text))
        for (s in z$ends) {
          if (comments) {
            x <- c(x, sprintf("<w:commentRangeEnd w:id=\"%d\"/><w:r><w:commentReference w:id=\"%d\"/></w:r>", ids[[s]], ids[[s]]))
            open <- setdiff(open, s)
          } else x <- c(x, unlist(lapply(quali_segment_labels(q, s, tree), function(k) c(run(" "), run(paste0("[", k$label, "]"), quali_tint(k$color, .18), size = 16L)))),
                        if (s %in% noted) run(as.character(match(s, noted)), sup = TRUE))
        }
      }
      out <- c(out, docx_par(paste(x, collapse = "")))
    }
    k <- quali_doc_codes(q, id)
    if (nrow(k)) {
      out <- c(out, docx_par(paste0(docx_note_label(lang), run(L("key"), size = 20)), style = "COMETNota", keep_next = TRUE, before = 240, after = 40))
      for (i in seq_len(nrow(k))) {
        c1 <- q$codes[[k$code[i]]]
        out <- c(out, docx_par(paste0(run("\u2003\u2003", quali_tint(c1$color), c1$color, 20L), run(paste0("  ", quali_path(q, k$code[i])), size = 20L),
                                      run(paste0("  ", L(if (k$n[i] == 1) "one" else "many", n = k$n[i])), color = "#595959", size = 20L)), after = 20))
      }
    }
    if (memos && (nzchar(d$memo) || length(noted))) {
      out <- c(out, docx_par(run(L("memos"), bold = TRUE, size = 20L), keep_next = TRUE, before = 200, after = 40),
               if (nzchar(d$memo)) docx_par(docx_run(list(text = d$memo), size = 20L), after = 40),
               vapply(seq_along(noted), function(i) docx_par(docx_run(list(text = paste0(i, ". ", q$segments$memo[q$segments$id == noted[i]])), size = 20L), after = 40), ""))
    }
  }
  docx_package(paste(out, collapse = ""), file, L("title"), comments = if (length(notes)) paste(notes, collapse = ""))
}
