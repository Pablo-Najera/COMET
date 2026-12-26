# Exportar resultados: Word, PDF y página web -------------------------------------
#
# Los tres formatos salen de los mismos elementos de resultados (R/results.R):
# - Word (.docx): escrito aquí (WordprocessingML), sin otros paquetes que zip.
#   Tablas APA editables (con su número, título y nota), figuras con su
#   número, título y nota, informes APA, notas y referencias.
# - PDF: la versión para imprimir de la página web, impresa con Chrome o Edge
#   sin ventana (los mismos que usa el programa de escritorio).
# - Página web (.html): un único archivo con los estilos y los botones de
#   copiar incluidos.
# Las tablas y las figuras se numeran en todo el documento (Tabla 1, Figura 1...).

# Elementos que se exportan, con el número de cada tabla y cada figura.
export_number <- function(items) {
  nt <- 0L; nf <- 0L
  lapply(items, function(x) {
    x$result$items <- lapply(x$result$items, function(it) {
      if (identical(it$type, "table")) { nt <<- nt + 1L; it$number <- nt }
      if (identical(it$type, "plot")) { nf <<- nf + 1L; it$number <- nf }
      it
    })
    x
  })
}

export_subtitle <- function(settings) {
  info <- comet_info()
  tr("export.subtitle", settings$lang, version = info$version, date = comet_date_text(Sys.Date(), settings$lang))
}

# Página web --------------------------------------------------------------------

#' Exporta los resultados como página web
#'
#' @param items Lista de análisis: cada uno, una lista con `title` y `result`
#'   (objeto creado con [results()]).
#' @param settings Ajustes de los resultados (idioma, decimales...).
#' @param title Título del documento.
#' @param print Versión para imprimir (PDF): sin botones de copiar y con los
#'   márgenes y los saltos de página de A4.
#' @return Texto HTML de la página completa.
#' @export
export_results_html <- function(items, settings = default_settings(), title = "COMET", print = FALSE) {
  items <- export_number(items)
  body <- lapply(items, function(x) htmltools::tags$section(
    class = "cm-export-analysis",
    htmltools::tags$h1(class = "cm-export-title", x$title),
    render_results(x$result, utils::modifyList(settings, list(export = TRUE)))))
  export_page(body, settings, title, print)
}

# Página completa, con sus estilos, a partir de su contenido.
export_page <- function(body, settings, title, print = FALSE, css = "") {
  www <- system.file("app", "www", package = "comet")
  read <- function(f) tryCatch(paste(readLines(file.path(www, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                               error = function(e) "")
  # La cabecera se escribe a mano: htmltools no conserva <head> al convertir
  # una página completa en texto (y la página exportada perdía sus estilos).
  head <- paste0("<head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
                 "<meta name=\"generator\" content=\"COMET ", comet_info()$version, "\">",
                 "<title>", htmltools::htmlEscape(title), "</title><style>", if (print) export_font_faces(www),
                 read("export.css"), css, "</style></head>")
  body_tag <- htmltools::tags$body(
    class = paste("cm-export", if (print) "cm-export-print"),
    htmltools::tags$header(class = "cm-export-head",
                           htmltools::tags$div(class = "cm-export-doc", title),
                           htmltools::tags$div(class = "cm-export-sub", export_subtitle(settings))),
    htmltools::tags$main(class = "cm-document", body),
    if (!print) htmltools::tags$script(htmltools::HTML(read("export.js"))))
  paste0("<!DOCTYPE html>\n<html lang=\"", settings$lang, "\">", head, as.character(body_tag), "</html>")
}

# Letras de COMET para el PDF (se leen de los archivos instalados, sin
# incrustarlas en la página).
export_font_faces <- function(www) {
  dir <- file.path(www, "vendor", "fonts")
  face <- function(family, file, weight, style = "normal") {
    path <- file.path(dir, file)
    if (!file.exists(path)) return("")
    url <- paste0("file:///", sub("^/", "", normalizePath(path, winslash = "/")))
    sprintf("@font-face { font-family: \"%s\"; src: url(\"%s\"); font-weight: %s; font-style: %s; }\n", family, url, weight, style)
  }
  paste0(
    face("IBM Plex Sans", "IBMPlexSans-Regular.ttf", 400), face("IBM Plex Sans", "IBMPlexSans-Italic.ttf", 400, "italic"),
    face("IBM Plex Sans", "IBMPlexSans-SemiBold.ttf", 600), face("IBM Plex Sans", "IBMPlexSans-Bold.ttf", 700),
    face("IBM Plex Sans", "IBMPlexSans-BoldItalic.ttf", 700, "italic"),
    face("Source Serif 4", "SourceSerif4-Regular.ttf", 400), face("Source Serif 4", "SourceSerif4-Italic.ttf", 400, "italic"),
    face("Source Serif 4", "SourceSerif4-SemiBold.ttf", 600), face("Source Serif 4", "SourceSerif4-Bold.ttf", 700))
}

# PDF ---------------------------------------------------------------------------

# Chrome, Edge o Chromium para imprimir el PDF sin ventana; NULL si no hay.
# En el programa instalado, el propio COMET (COMET_APP; installer/app/main.js).
pdf_browser <- function() {
  if (nzchar(Sys.getenv("COMET_APP")) && file.exists(Sys.getenv("COMET_APP"))) return(Sys.getenv("COMET_APP"))
  opt <- getOption("comet.pdf_browser")
  if (is.character(opt) && length(opt) == 1 && file.exists(opt)) return(opt)
  if (.Platform$OS.type == "windows") return(desktop_browser())
  if (Sys.info()[["sysname"]] == "Darwin") {
    cand <- c("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
              "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
              "/Applications/Chromium.app/Contents/MacOS/Chromium")
    cand <- cand[file.exists(cand)]
    return(if (length(cand)) cand[1] else NULL)
  }
  for (b in c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser", "microsoft-edge")) {
    p <- Sys.which(b)
    if (nzchar(p)) return(unname(p))
  }
  NULL
}

#' Exporta los resultados a PDF
#'
#' Imprime la versión para imprimir de la página web con Chrome, Edge o
#' Chromium sin ventana.
#' @inheritParams export_results_html
#' @param file Archivo PDF de destino.
#' @return `file`, de forma invisible. Error si no hay navegador con el que
#'   imprimir.
#' @export
export_results_pdf <- function(items, file, settings = default_settings(), title = "COMET") {
  export_print_pdf(export_results_html(items, settings, title, print = TRUE), file, settings$lang)
}

export_print_pdf <- function(page, file, lang) {
  browser <- pdf_browser()
  if (is.null(browser)) stop(tr("export.no_browser", lang))
  dir <- tempfile("comet-pdf-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  html <- file.path(dir, "resultados.html")
  writeLines(enc2utf8(page), html, useBytes = TRUE)
  out <- file.path(dir, "resultados.pdf")
  url <- paste0("file:///", sub("^/", "", normalizePath(html, winslash = "/")))
  args <- c("--headless=new", "--disable-gpu", "--no-sandbox", "--no-first-run", "--no-pdf-header-footer",
            paste0("--user-data-dir=", shQuote(file.path(dir, "perfil"))),
            paste0("--print-to-pdf=", shQuote(out)), url)
  if (identical(browser, Sys.getenv("COMET_APP")))
    args <- c(Sys.getenv("COMET_APP_ARGS"), shQuote(paste0("--comet-pdf=", out)), shQuote(paste0("--comet-html=", html)))
  res <- suppressWarnings(system2(browser, args, stdout = FALSE, stderr = FALSE, timeout = 120))
  if (!file.exists(out) || file.info(out)$size == 0) stop(tr("export.pdf_failed", lang))
  file.copy(out, file, overwrite = TRUE)
  invisible(file)
}

# Word --------------------------------------------------------------------------

xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# Trozos de texto con su formato a partir del formato de los resultados
# (**negrita**, *cursiva*, ^superíndice^, ~subíndice~; "\\*" es un asterisco).
markup_runs <- function(text) {
  text <- gsub("\\*", "\u0001", paste(text, collapse = ""), fixed = TRUE)
  runs <- list()
  bold <- FALSE; ital <- FALSE; sup <- FALSE; sub <- FALSE
  buf <- ""
  flush <- function() {
    if (nzchar(buf)) runs[[length(runs) + 1]] <<- list(text = gsub("\u0001", "*", buf, fixed = TRUE),
                                                       b = bold, i = ital, sup = sup, sub = sub)
    buf <<- ""
  }
  chars <- strsplit(text, "")[[1]]
  k <- 1L; n <- length(chars)
  closes <- function(tok, from) {
    rest <- paste(chars[from:n], collapse = "")
    grepl(tok, rest, fixed = TRUE)
  }
  while (k <= n) {
    ch <- chars[k]
    if (ch == "*" && k < n && chars[k + 1] == "*" && (bold || (k + 2 <= n && closes("**", k + 2)))) {
      flush(); bold <- !bold; k <- k + 2L; next
    }
    if (ch == "*" && (ital || (k + 1 <= n && closes("*", k + 1)))) { flush(); ital <- !ital; k <- k + 1L; next }
    if (ch == "^" && (sup || (k + 1 <= n && closes("^", k + 1)))) { flush(); sup <- !sup; k <- k + 1L; next }
    if (ch == "~" && (sub || (k + 1 <= n && closes("~", k + 1)))) { flush(); sub <- !sub; k <- k + 1L; next }
    buf <- paste0(buf, ch); k <- k + 1L
  }
  flush()
  runs
}

docx_run <- function(r, size = NULL, italic = FALSE, bold = FALSE, color = NULL) {
  props <- paste(c(
    if (isTRUE(r$b) || bold) "<w:b/>",
    if (isTRUE(r$i) != italic) "<w:i/>",
    if (isTRUE(r$sup)) "<w:vertAlign w:val=\"superscript\"/>",
    if (isTRUE(r$sub)) "<w:vertAlign w:val=\"subscript\"/>",
    if (!is.null(color)) sprintf("<w:color w:val=\"%s\"/>", color),
    if (!is.null(size)) sprintf("<w:sz w:val=\"%d\"/><w:szCs w:val=\"%d\"/>", size, size)), collapse = "")
  parts <- strsplit(r$text, "\n", fixed = TRUE)[[1]]
  txt <- paste0("<w:t xml:space=\"preserve\">", xml_escape(parts), "</w:t>", collapse = "<w:br/>")
  paste0("<w:r>", if (nzchar(props)) paste0("<w:rPr>", props, "</w:rPr>"), txt, "</w:r>")
}

docx_runs <- function(text, ...) paste(vapply(markup_runs(style_text(text)), docx_run, "", ...), collapse = "")

# Etiqueta de las notas en Word, según el formato (ver note_label()).
docx_note_label <- function(lang) switch(pub_style(),
  ama = "",
  chicago = paste0(docx_run(list(text = sub("\\.$", "", tr("results.note", lang)), i = TRUE)), docx_run(list(text = ": "))),
  paste0(docx_run(list(text = tr("results.note", lang), i = TRUE)), docx_run(list(text = " "))))

# Número y título de una tabla o figura: APA, «Tabla 1» en negrita y el
# título en cursiva en la línea siguiente; AMA y Chicago, «Tabla 1. Título».
docx_caption <- function(key, it, lang, before = 240) {
  if (pub_style() == "apa") return(paste0(
    docx_par(docx_run(list(text = tr(key, lang, n = it$number), b = TRUE)), keep_next = TRUE, before = before, after = 0),
    if (!is.null(it$title)) docx_par(docx_runs(localize(it$title, lang), italic = TRUE), keep_next = TRUE, after = 120)))
  docx_par(paste0(docx_run(list(text = paste0(tr(key, lang, n = it$number), ". "), b = TRUE)),
                  if (!is.null(it$title)) docx_runs(localize(it$title, lang))), keep_next = key == "export.table", before = before, after = 120)
}

docx_par <- function(content, style = NULL, keep_next = FALSE, align = NULL, after = NULL, before = NULL,
                     hanging = FALSE, page_break = FALSE) {
  ppr <- paste(c(
    if (!is.null(style)) sprintf("<w:pStyle w:val=\"%s\"/>", style),
    if (keep_next) "<w:keepNext/>",
    if (page_break) "<w:pageBreakBefore/>",
    if (!is.null(after) || !is.null(before))
      sprintf("<w:spacing%s%s/>", if (!is.null(before)) sprintf(" w:before=\"%d\"", before) else "",
              if (!is.null(after)) sprintf(" w:after=\"%d\"", after) else ""),
    if (hanging) "<w:ind w:left=\"720\" w:hanging=\"720\"/>",
    if (!is.null(align)) sprintf("<w:jc w:val=\"%s\"/>", align)), collapse = "")
  paste0("<w:p>", if (nzchar(ppr)) paste0("<w:pPr>", ppr, "</w:pPr>"), content, "</w:p>")
}

# Tabla APA: líneas horizontales arriba, bajo la cabecera y abajo; sin
# líneas verticales.
docx_table <- function(it, settings) {
  lang <- settings$lang
  cols <- it$columns
  formatted <- lapply(cols, function(cl) format_column(it$data[[cl$name]], cl$format, settings))
  num <- vapply(cols, function(cl) cl$format != "text", TRUE)
  border <- function(side, sz) sprintf("<w:%s w:val=\"single\" w:sz=\"%d\" w:space=\"0\" w:color=\"000000\"/>", side, sz)
  cell <- function(content, j, top = NULL, bottom = NULL, fill = NULL, color = NULL) {
    b <- paste(c(if (!is.null(top)) border("top", top), if (!is.null(bottom)) border("bottom", bottom)), collapse = "")
    tcpr <- paste(c(if (nzchar(b)) paste0("<w:tcBorders>", b, "</w:tcBorders>"),
                    if (!is.null(fill)) sprintf("<w:shd w:val=\"clear\" w:color=\"auto\" w:fill=\"%s\"/>", fill)), collapse = "")
    tcpr <- paste0(sprintf("<w:tcW w:w=\"%d\" w:type=\"dxa\"/>", width[j]), tcpr)
    paste0("<w:tc>", paste0("<w:tcPr>", tcpr, "</w:tcPr>"),
           docx_par(docx_runs(content, color = color, size = if (size != 22) size), style = "COMETTabla",
                    align = if (num[j]) "right" else "left"),
           "</w:tc>")
  }
  n <- nrow(it$data)
  # Anchos de las columnas según su contenido (en veinteavos de punto). Las
  # columnas numéricas no se parten; las de texto, como mucho, por palabras.
  # Si aun así no cabe, la letra de la tabla baja a 9 puntos.
  plain <- function(x) gsub("[*^~]", "", x)
  cells <- lapply(seq_along(cols), function(j) c(plain(localize(cols[[j]]$title, lang)), plain(formatted[[j]])))
  full <- vapply(cells, function(x) max(nchar(x), 1, na.rm = TRUE), 0)
  word <- vapply(seq_along(cells), function(j) {
    if (num[j]) return(full[j])
    max(nchar(unlist(strsplit(cells[[j]], "[ \u00a0-]+"))), 1, na.rm = TRUE)
  }, 0)
  avail <- 9026
  fit <- function(cw) {
    want <- full * cw + 240; least <- word * cw + 240
    if (sum(want) <= avail) return(want)
    if (sum(least) > avail) return(NULL)
    least + (avail - sum(least)) * (want - least) / sum(want - least)
  }
  size <- 22
  width <- fit(108)
  if (is.null(width)) { size <- 18; width <- fit(90) }
  if (is.null(width)) width <- (word * 90 + 240) * avail / sum(word * 90 + 240)
  width <- round(width)
  head <- paste0("<w:tr><w:trPr><w:tblHeader/></w:trPr>",
                 paste(vapply(seq_along(cols), function(j) cell(localize(cols[[j]]$title, lang), j, top = 12, bottom = 6), ""),
                       collapse = ""), "</w:tr>")
  rows <- vapply(seq_len(n), function(i) {
    paste0("<w:tr><w:trPr><w:cantSplit/></w:trPr>", paste(vapply(seq_along(cols), function(j) {
      fill <- NULL; color <- NULL
      if (isTRUE(cols[[j]]$heat)) {
        raw <- it$data[[cols[[j]]$name]][[i]]
        vv <- attr(it$data, "values")
        if (!is.numeric(raw) && is.data.frame(vv) && !is.null(vv[[cols[[j]]$name]])) raw <- vv[[cols[[j]]$name]][[i]]
        st <- heat_color(raw)
        if (!is.null(st)) {
          rgb <- as.integer(regmatches(st, gregexpr("[0-9]+", st))[[1]][1:3])
          fill <- sprintf("%02X%02X%02X", rgb[1], rgb[2], rgb[3])
          if (grepl("color: #fff", st, fixed = TRUE)) color <- "FFFFFF"
        }
      }
      v <- formatted[[j]][i]
      if (!(cols[[j]]$format == "text" || isTRUE(cols[[j]]$markup))) v <- gsub("*", "\\*", v, fixed = TRUE)
      cell(v, j, bottom = if (i == n) 12 else NULL, fill = fill, color = color)
    }, ""), collapse = ""), "</w:tr>")
  }, "")
  tbl <- paste0("<w:tbl><w:tblPr><w:tblStyle w:val=\"COMETTablaAPA\"/>",
                sprintf("<w:tblW w:w=\"%d\" w:type=\"dxa\"/>", sum(width)),
                "<w:tblLayout w:type=\"fixed\"/><w:tblCellMar><w:left w:w=\"60\" w:type=\"dxa\"/>",
                "<w:right w:w=\"120\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr>",
                paste0("<w:tblGrid>", paste0(sprintf("<w:gridCol w:w=\"%d\"/>", width), collapse = ""), "</w:tblGrid>"),
                head, paste(rows, collapse = ""), "</w:tbl>")
  cap <- docx_caption("export.table", it, lang)
  notes <- if (length(it$notes)) docx_par(paste0(docx_note_label(lang),
                                                 docx_runs(paste(vapply(it$notes, localize, "", lang = lang), collapse = " "))),
                                          style = "COMETNota", before = 80)
  report <- if (!is.null(it$report)) docx_report(it$report, lang)
  paste0(cap, tbl, notes, report)
}

docx_report <- function(it, lang) {
  paste(vapply(localize(it$text, lang), function(p) docx_par(docx_runs(p), style = "COMETInforme"), ""), collapse = "")
}

png_size <- function(raw) {
  # Ancho y alto de un PNG (cabecera IHDR).
  if (length(raw) < 24) return(c(1, 1))
  be <- function(b) sum(as.numeric(as.integer(b)) * 256^(3:0))
  c(be(raw[17:20]), be(raw[21:24]))
}

docx_figure <- function(it, lang, media) {
  b64 <- sub("^data:image/png;base64,", "", it$src)
  raw <- jsonlite::base64_dec(b64)
  k <- length(media$files) + 1L
  name <- sprintf("image%d.png", k)
  media$files[[name]] <- raw
  rid <- sprintf("rIdImg%d", k)
  media$rels <- c(media$rels, sprintf("<Relationship Id=\"%s\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/image\" Target=\"media/%s\"/>", rid, name))
  dim <- png_size(raw)
  w_in <- min(it$width %||% 6, 6.27)
  cx <- round(w_in * 914400); cy <- round(cx * dim[2] / dim[1])
  drawing <- sprintf(paste0(
    "<w:r><w:drawing><wp:inline distT=\"0\" distB=\"0\" distL=\"0\" distR=\"0\"><wp:extent cx=\"%d\" cy=\"%d\"/>",
    "<wp:docPr id=\"%d\" name=\"%s\"/><wp:cNvGraphicFramePr><a:graphicFrameLocks noChangeAspect=\"1\"/></wp:cNvGraphicFramePr>",
    "<a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:pic>",
    "<pic:nvPicPr><pic:cNvPr id=\"%d\" name=\"%s\"/><pic:cNvPicPr/></pic:nvPicPr>",
    "<pic:blipFill><a:blip r:embed=\"%s\"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>",
    "<pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"%d\" cy=\"%d\"/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr>",
    "</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>"),
    cx, cy, k, name, k, name, rid, cx, cy)
  note <- if (!is.null(it$note)) docx_par(paste0(docx_note_label(lang), docx_runs(localize(it$note, lang))), style = "COMETNota")
  # APA: número y título encima; AMA y Chicago: debajo de la figura.
  if (pub_style() == "apa") return(paste0(docx_caption("export.figure", it, lang), docx_par(drawing, keep_next = !is.null(it$note)), note))
  paste0(docx_par(drawing, keep_next = TRUE, before = 240), docx_caption("export.figure", it, lang, before = 60), note)
}

docx_references <- function(it, lang) {
  T <- function(es, en) if (lang == "es") es else en
  part <- function(title, refs) if (length(refs)) paste0(
    docx_par(docx_run(list(text = title, b = TRUE)), keep_next = TRUE, before = 120),
    paste(vapply(seq_along(refs), function(i) docx_par(docx_runs(paste0(if (pub_style() == "ama") paste0(i, ". "), refs[i])),
                                                       hanging = TRUE, after = 80), ""), collapse = ""))
  paste0(docx_par(docx_run(list(text = T("Referencias", "References"))), style = "Heading2"),
         part(T("Procedimientos", "Procedures"), it$methods))
}

docx_credits <- function(it, lang) {
  T <- function(es, en) if (lang == "es") es else en
  paste0(docx_par(docx_run(list(text = T("Software utilizado", "Software used"))), style = "Heading2"),
         paste(vapply(it$packages, function(p) paste0(
           docx_par(paste0(docx_run(list(text = p$name, b = TRUE)), docx_run(list(text = paste0(" ", p$version,
                    if (nzchar(localize(p$role, lang))) paste0(". ", localize(p$role, lang)) else "")))),
                    keep_next = TRUE, before = 80, after = 0),
           docx_par(docx_runs(p$citation), hanging = TRUE, after = 80)), ""), collapse = ""))
}

docx_body <- function(items, settings, title) {
  lang <- settings$lang
  media <- new.env(parent = emptyenv())
  media$files <- list(); media$rels <- character(0)
  out <- c(docx_par(docx_run(list(text = title)), style = "Title"),
           docx_par(docx_run(list(text = export_subtitle(settings))), style = "Subtitle"))
  for (k in seq_along(items)) {
    x <- items[[k]]
    out <- c(out, docx_par(docx_run(list(text = x$title)), style = "Heading1", page_break = k > 1))
    for (it in x$result$items) {
      out <- c(out, switch(it$type,
        heading = docx_par(docx_run(list(text = localize(it$text, lang))), style = "Heading2"),
        note = docx_par(docx_runs(localize(it$text, lang)), style = "COMETNota"),
        error = docx_par(docx_runs(localize(it$text, lang), color = "912018")),
        code = c(if (!is.null(it$title)) docx_par(docx_runs(localize(it$title, lang)), style = "COMETNota"),
                 vapply(strsplit(localize(it$text, lang), "\n", fixed = TRUE)[[1]], function(l)
                   docx_par(docx_run(list(text = l), size = 18), after = 0), "", USE.NAMES = FALSE)),
        report = docx_report(it, lang),
        references = docx_references(it, lang),
        credits = docx_credits(it, lang),
        plot = docx_figure(it, lang, media),
        table = docx_table(it, settings),
        NULL))
    }
  }
  list(xml = paste(out, collapse = ""), media = media)
}

docx_styles <- function(font = "Times New Roman") {
  rpr <- function(sz, extra = "") sprintf("<w:rPr><w:rFonts w:ascii=\"%s\" w:hAnsi=\"%s\" w:cs=\"%s\" w:eastAsia=\"%s\"/>%s<w:sz w:val=\"%d\"/><w:szCs w:val=\"%d\"/></w:rPr>",
                                          font, font, font, font, extra, sz, sz)
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:docDefaults><w:rPrDefault>", rpr(24), "</w:rPrDefault>",
    "<w:pPrDefault><w:pPr><w:spacing w:after=\"120\" w:line=\"276\" w:lineRule=\"auto\"/></w:pPr></w:pPrDefault></w:docDefaults>",
    "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/><w:qFormat/></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Title\"><w:name w:val=\"Title\"/><w:basedOn w:val=\"Normal\"/><w:qFormat/>",
    "<w:pPr><w:spacing w:after=\"60\"/></w:pPr>", rpr(36, "<w:b/>"), "</w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Subtitle\"><w:name w:val=\"Subtitle\"/><w:basedOn w:val=\"Normal\"/><w:qFormat/>",
    "<w:pPr><w:spacing w:after=\"360\"/></w:pPr>", rpr(22, "<w:color w:val=\"595959\"/>"), "</w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/><w:basedOn w:val=\"Normal\"/><w:next w:val=\"Normal\"/><w:qFormat/>",
    "<w:pPr><w:keepNext/><w:spacing w:before=\"240\" w:after=\"120\"/><w:outlineLvl w:val=\"0\"/></w:pPr>", rpr(28, "<w:b/>"), "</w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Heading2\"><w:name w:val=\"heading 2\"/><w:basedOn w:val=\"Normal\"/><w:next w:val=\"Normal\"/><w:qFormat/>",
    "<w:pPr><w:keepNext/><w:spacing w:before=\"240\" w:after=\"80\"/><w:outlineLvl w:val=\"1\"/></w:pPr>", rpr(24, "<w:b/>"), "</w:style>",
    "<w:style w:type=\"paragraph\" w:customStyle=\"1\" w:styleId=\"COMETTabla\"><w:name w:val=\"COMET tabla\"/><w:basedOn w:val=\"Normal\"/>",
    "<w:pPr><w:spacing w:before=\"20\" w:after=\"20\" w:line=\"240\" w:lineRule=\"auto\"/></w:pPr>", rpr(22), "</w:style>",
    "<w:style w:type=\"paragraph\" w:customStyle=\"1\" w:styleId=\"COMETNota\"><w:name w:val=\"COMET nota\"/><w:basedOn w:val=\"Normal\"/>",
    "<w:pPr><w:spacing w:after=\"200\" w:line=\"240\" w:lineRule=\"auto\"/></w:pPr>", rpr(20), "</w:style>",
    "<w:style w:type=\"paragraph\" w:customStyle=\"1\" w:styleId=\"COMETInforme\"><w:name w:val=\"COMET informe APA\"/><w:basedOn w:val=\"Normal\"/>",
    "<w:pPr><w:spacing w:after=\"120\" w:line=\"360\" w:lineRule=\"auto\"/></w:pPr></w:style>",
    "<w:style w:type=\"table\" w:customStyle=\"1\" w:styleId=\"COMETTablaAPA\"><w:name w:val=\"COMET tabla APA\"/>",
    "<w:tblPr><w:tblBorders><w:top w:val=\"nil\"/><w:left w:val=\"nil\"/><w:bottom w:val=\"nil\"/><w:right w:val=\"nil\"/>",
    "<w:insideH w:val=\"nil\"/><w:insideV w:val=\"nil\"/></w:tblBorders></w:tblPr></w:style>",
    "</w:styles>")
}

#' Exporta los resultados a Word
#'
#' @inheritParams export_results_pdf
#' @param file Archivo .docx de destino.
#' @return `file`, de forma invisible.
#' @export
export_results_docx <- function(items, file, settings = default_settings(), title = "COMET") {
  items <- export_number(items)
  old <- with_style(settings)
  on.exit(options(old), add = TRUE)
  b <- docx_body(items, settings, title)
  docx_package(b$xml, file, title, b$media)
}

# Archivo .docx a partir del contenido del documento. `comments`: comentarios al
# margen (WordprocessingML), con los identificadores que usa el contenido.
docx_package <- function(xml, file, title, media = list(), comments = NULL) {
  b <- list(xml = xml, media = media)
  ns <- paste0("xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
               "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\" ",
               "xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\" ",
               "xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" ",
               "xmlns:pic=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"")
  # A4 con márgenes de 2,54 cm y número de página arriba a la derecha (APA).
  sect <- paste0("<w:sectPr><w:headerReference w:type=\"default\" r:id=\"rIdHeader\"/>",
                 "<w:pgSz w:w=\"11906\" w:h=\"16838\"/>",
                 "<w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"708\" w:footer=\"708\" w:gutter=\"0\"/></w:sectPr>")
  document <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:document ", ns, "><w:body>",
                     b$xml, sect, "</w:body></w:document>")
  header <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:hdr ", ns, ">",
                   "<w:p><w:pPr><w:jc w:val=\"right\"/></w:pPr><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>",
                   "<w:r><w:instrText xml:space=\"preserve\"> PAGE </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
                   "<w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p></w:hdr>")
  rels <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
                 "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
                 "<Relationship Id=\"rIdStyles\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/>",
                 "<Relationship Id=\"rIdHeader\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/header\" Target=\"header1.xml\"/>",
                 paste(b$media$rels, collapse = ""),
                 if (!is.null(comments)) "<Relationship Id=\"rIdComments\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/comments\" Target=\"comments.xml\"/>",
                 "</Relationships>")
  types <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
                  "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">",
                  "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>",
                  "<Default Extension=\"xml\" ContentType=\"application/xml\"/>",
                  "<Default Extension=\"png\" ContentType=\"image/png\"/>",
                  "<Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/>",
                  "<Override PartName=\"/word/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/>",
                  "<Override PartName=\"/word/header1.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml\"/>",
                  if (!is.null(comments)) "<Override PartName=\"/word/comments.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.comments+xml\"/>",
                  "<Override PartName=\"/docProps/core.xml\" ContentType=\"application/vnd.openxmlformats-package.core-properties+xml\"/>",
                  "</Types>")
  root_rels <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
                      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
                      "<Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/>",
                      "<Relationship Id=\"rId2\" Type=\"http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties\" Target=\"docProps/core.xml\"/>",
                      "</Relationships>")
  core <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
                 "<cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" ",
                 "xmlns:dc=\"http://purl.org/dc/elements/1.1/\" xmlns:dcterms=\"http://purl.org/dc/terms/\" ",
                 "xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\">",
                 "<dc:title>", xml_escape(title), "</dc:title><dc:creator>COMET ", comet_info()$version, "</dc:creator>",
                 "<dcterms:created xsi:type=\"dcterms:W3CDTF\">", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                 "</dcterms:created></cp:coreProperties>")
  dir <- tempfile("comet-docx-")
  dir.create(file.path(dir, "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "word", "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "word", "media"), recursive = TRUE)
  dir.create(file.path(dir, "docProps"), recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  w <- function(path, txt) writeLines(enc2utf8(txt), file.path(dir, path), useBytes = TRUE, sep = "")
  w("[Content_Types].xml", types)
  w("_rels/.rels", root_rels)
  w("docProps/core.xml", core)
  w("word/document.xml", document)
  w("word/styles.xml", docx_styles())
  w("word/header1.xml", header)
  if (!is.null(comments)) w("word/comments.xml", paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:comments ", ns, ">", comments, "</w:comments>"))
  w("word/_rels/document.xml.rels", rels)
  for (nm in names(b$media$files)) writeBin(b$media$files[[nm]], file.path(dir, "word", "media", nm))
  files <- c("[Content_Types].xml", "_rels/.rels", "docProps/core.xml", "word/document.xml", "word/styles.xml",
             "word/header1.xml", "word/_rels/document.xml.rels", if (!is.null(comments)) "word/comments.xml",
             if (length(b$media$files)) file.path("word", "media", names(b$media$files)))
  out <- tempfile(fileext = ".docx")
  zip::zip(out, files = files, root = dir, mode = "mirror")
  file.copy(out, file, overwrite = TRUE)
  unlink(out)
  invisible(file)
}
