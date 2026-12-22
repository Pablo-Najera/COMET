# Análisis cualitativo: importar documentos ------------------------------------------------
#
# De los documentos solo se toma el texto, por párrafos: Word (.docx),
# OpenDocument (.odt), PDF con texto, texto sin formato y Markdown.

#' Formatos de documento admitidos en el análisis cualitativo
#' @export
quali_extensions <- function() c("docx", "odt", "pdf", "txt", "md")

#' Lee el texto de un documento
#'
#' @param path Ruta del archivo.
#' @param ext Extensión, si no puede deducirse de `path`.
#' @return Texto, con un párrafo por línea. Un documento sin texto (p. ej., un
#'   PDF escaneado) da un error de clase `comet_quali`.
#' @export
quali_read_document <- function(path, ext = tools::file_ext(path)) {
  ext <- tolower(ext)
  if (ext == "doc") quali_stop("quali.err_doc_old")
  if (!ext %in% quali_extensions()) quali_stop("quali.err_format")
  text <- switch(ext, docx = quali_read_docx(path), odt = quali_read_odt(path), pdf = quali_read_pdf(path),
                 quali_read_txt(path))
  text <- quali_clean_text(text)
  if (!nzchar(text)) quali_stop("quali.err_empty_doc")
  text
}

quali_read_txt <- function(path) {
  raw <- readBin(path, "raw", file.info(path)$size)
  if (length(raw) >= 2 && raw[1] == 0xff && raw[2] == 0xfe) return(iconv(list(raw[-(1:2)]), "UTF-16LE", "UTF-8"))
  if (length(raw) >= 2 && raw[1] == 0xfe && raw[2] == 0xff) return(iconv(list(raw[-(1:2)]), "UTF-16BE", "UTF-8"))
  if (any(raw == 0)) quali_stop("quali.err_format")
  x <- rawToChar(raw)
  if (validUTF8(x)) { Encoding(x) <- "UTF-8"; x } else iconv(x, "windows-1252", "UTF-8", sub = "")
}

# Una parte de un archivo comprimido (docx, odt), como XML.
quali_zip_xml <- function(path, part) {
  dir <- tempfile("quali")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  f <- tryCatch(suppressWarnings(utils::unzip(path, files = part, exdir = dir)), error = function(e) character(0))
  if (!length(f) || !file.exists(f[1])) quali_stop("quali.err_read")
  # Sin la opción NOBLANKS, que quitaría los espacios que Word guarda sueltos.
  tryCatch(xml2::read_xml(f[1], options = character(0)), error = function(e) quali_stop("quali.err_read"))
}

quali_read_docx <- function(path) {
  x <- quali_zip_xml(path, "word/document.xml")
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main",
          mc = "http://schemas.openxmlformats.org/markup-compatibility/2006")
  paras <- xml2::xml_find_all(x, "//w:body//w:p[not(ancestor::mc:Fallback)]", ns)
  # El texto eliminado con control de cambios (w:delText) no se incluye.
  vapply(paras, function(p) {
    nodes <- xml2::xml_find_all(p, paste0(".//*[self::w:t or self::w:tab or self::w:br or self::w:cr or self::w:noBreakHyphen]",
                                          "[not(ancestor::mc:Fallback)][not(ancestor::w:tabs)]"), ns)
    # Los cuadros de texto son párrafos dentro de otro: cada texto, una vez.
    if (length(nodes)) {
      own <- vapply(nodes, function(n) identical(xml2::xml_path(xml2::xml_find_first(n, "ancestor::w:p[1]", ns)), xml2::xml_path(p)), TRUE)
      nodes <- nodes[own]
    }
    if (!length(nodes)) return("")
    nm <- xml2::xml_name(nodes)
    paste(ifelse(nm == "t", xml2::xml_text(nodes), ifelse(nm == "tab", " ", ifelse(nm == "noBreakHyphen", "-", "\n"))), collapse = "")
  }, "")
}

quali_read_odt <- function(path) {
  x <- quali_zip_xml(path, "content.xml")
  ns <- c(text = "urn:oasis:names:tc:opendocument:xmlns:text:1.0", office = "urn:oasis:names:tc:opendocument:xmlns:office:1.0")
  paras <- xml2::xml_find_all(x, "//office:body//*[self::text:p or self::text:h][not(ancestor::text:tracked-changes)][not(ancestor::text:note)]", ns)
  vapply(paras, function(p) {
    nodes <- xml2::xml_find_all(p, ".//text()[not(ancestor::text:note)] | .//text:s | .//text:tab | .//text:line-break", ns)
    paste(vapply(nodes, function(n) {
      switch(xml2::xml_name(n), s = { k <- suppressWarnings(as.integer(xml2::xml_attr(n, "c"))); strrep(" ", if (is.na(k)) 1 else k) },
             tab = " ", "line-break" = "\n", gsub("[[:space:]]+", " ", xml2::xml_text(n)))
    }, ""), collapse = "")
  }, "")
}

quali_read_pdf <- function(path) {
  pages <- tryCatch(suppressMessages(suppressWarnings(pdftools::pdf_text(path))), error = function(e) quali_stop("quali.err_read"))
  if (!length(pages) || sum(nchar(gsub("[[:space:]]", "", pages))) < 15 * length(pages)) quali_stop("quali.err_scanned")
  quali_reflow(pages)
}

# Un PDF guarda líneas, no párrafos: se unen las líneas de cada párrafo. Una
# línea acaba el párrafo si le sigue una vacía, un cambio de interlocutor
# («E:», «Marta:»...) o si es bastante más corta que las demás. Las
# cabeceras repetidas y los números de página se quitan.
quali_reflow <- function(pages) {
  lines <- strsplit(pages, "\n", fixed = TRUE)
  trim <- function(l) { l <- trimws(gsub("[[:space:]]+", " ", l)); while (length(l) && !nzchar(l[length(l)])) l <- l[-length(l)]
                        while (length(l) && !nzchar(l[1])) l <- l[-1]; l }
  lines <- lapply(lines, trim)
  is_num <- function(x) grepl("^[-\u2013\u2014 ]*(p[\u00e1a]g(ina|e)?[. ]*)?[0-9]{1,4}( ?(/|de|of) ?[0-9]{1,4})?[-\u2013\u2014 ]*$", x, ignore.case = TRUE)
  key <- function(x) gsub("[0-9]+", "#", x)
  last <- function(l) l[length(l)]
  first <- function(l) l[1]
  strip <- function(lines, last_line) {
    edge <- vapply(lines, function(l) if (!length(l)) "" else if (last_line) last(l) else first(l), "")
    tab <- table(key(edge[nzchar(edge)]))
    common <- names(tab)[tab >= max(3, length(lines) * .6)]
    Map(function(l, e) {
      if (length(l) > 1 && (is_num(e) || key(e) %in% common)) l <- if (last_line) l[-length(l)] else l[-1]
      trim(l)
    }, lines, edge)
  }
  lines <- strip(strip(lines, TRUE), FALSE)
  all <- unlist(lapply(lines, function(l) c(l, NA)))
  txt <- all[!is.na(all) & nzchar(all)]
  if (!length(txt)) return("")
  width <- as.numeric(stats::quantile(nchar(txt), .9))
  speaker <- function(x) grepl("^\\[?[\\p{L}\\p{N}_. ()-]{1,30}\\]?:( |$)", x, perl = TRUE)
  out <- character(0); cur <- ""
  flush <- function() { if (nzchar(cur)) out <<- c(out, cur); cur <<- "" }
  prev <- ""
  for (l in all) {
    if (is.na(l)) next                       # cambio de página: el párrafo puede seguir
    if (!nzchar(l)) { flush(); prev <- ""; next }
    ends <- nzchar(prev) && nchar(prev) < .8 * width && grepl("[.?!:\u2026\u00bb\u201d\")]$", prev)
    hyphen <- grepl("[[:alpha:]]-$", cur) && grepl("^[[:lower:]]", l)
    if (nzchar(cur) && !hyphen && (speaker(l) || ends || nchar(prev) < .45 * width)) flush()
    cur <- if (!nzchar(cur)) l
      else if (hyphen) paste0(sub("-$", "", cur), l)
      else paste(cur, l)
    prev <- l
  }
  flush()
  out
}
