# Manual de COMET --------------------------------------------------------------
#
# Las fuentes están en inst/manual/<idioma>/:
# - indice.yaml: los capítulos, en orden (id, título, archivo y los análisis
#   que explica cada uno, para enlazarlos desde el programa).
# - Un archivo Markdown por capítulo; las imágenes, en inst/manual/img/.
# - opciones/<archivo>.yaml: la descripción de cada opción de los análisis.
#
# El Markdown admite dos directivas, cada una en una línea propia, que se
# sustituyen al mostrar el manual. Así, lo que depende del programa no se
# queda desfasado:
#   <!-- comet:opciones ttest_one ttest_ind ttest_paired -->
#     Tabla de las opciones, sacada de la definición de los análisis (secciones,
#     etiquetas y valores por defecto), con las descripciones de
#     opciones/*.yaml. Con varios análisis, una columna indica en cuáles está
#     cada opción.
#   <!-- comet:resultado {"analysis": "ttest_ind", "options": {...}} -->
#     El resultado real del análisis con los datos de ejemplo.
# Una prueba (test-manual.R) comprueba que toda opción de los análisis del
# manual tiene descripción.

manual_dir <- function(lang = "es") {
  d <- system.file("manual", lang, package = "comet")
  if (!nzchar(d)) d <- system.file("manual", "es", package = "comet")
  d
}

#' Capítulos del manual
#'
#' @param lang Idioma (por ahora, solo hay manual en español).
#' @return Lista de capítulos, cada uno con `id`, `title`, `file`, `part` y
#'   `analyses` (los análisis que explica).
#' @export
manual_index <- function(lang = "es") {
  idx <- yaml::read_yaml(file.path(manual_dir(lang), "indice.yaml"))
  lapply(idx$chapters, function(ch) {
    ch$analyses <- as.character(unlist(ch$analyses))
    ch
  })
}

# Capítulo que explica un análisis (NULL si ninguno).
manual_chapter_of <- function(analysis, lang = "es") {
  for (ch in manual_index(lang)) if (analysis %in% ch$analyses) return(ch$id)
  NULL
}

# Descripciones de las opciones (todas las de opciones/*.yaml).
manual_option_texts <- function(lang = "es") {
  files <- list.files(file.path(manual_dir(lang), "opciones"), pattern = "\\.yaml$", full.names = TRUE)
  out <- list()
  for (f in files) {
    y <- yaml::read_yaml(f)
    for (a in as.character(unlist(y$analyses))) {
      txt <- y$options
      if (!is.null(y$overrides[[a]])) txt <- utils::modifyList(txt, y$overrides[[a]])
      out[[a]] <- list(texts = txt, short = y$short[[a]] %||% a)
    }
  }
  out
}

# Opciones de un análisis, en orden, con su sección y su grupo.
manual_option_rows <- function(analysis, lang = "es") {
  a <- get_analysis(analysis)
  rows <- list()
  walk <- function(opts, section, group = NULL) {
    for (o in opts) {
      if (identical(o$type, "section")) walk(o$options, localize(o$label, lang))
      else if (identical(o$type, "group")) walk(o$options, section, localize(o$label, lang))
      else rows[[length(rows) + 1]] <<- list(id = o$id, section = section, group = group, option = o)
    }
  }
  walk(a$options, NULL)
  rows
}

# Valor por defecto de una opción, como texto.
manual_default <- function(o, lang = "es") {
  yes <- if (lang == "es") "S\u00ed" else "Yes"
  no <- "No"
  switch(o$type,
    checkbox = if (isTRUE(o$default)) yes else no,
    choice = if (is.null(o$default) || !o$default %in% names(o$choices)) "\u2014" else localize(o$choices[[o$default]], lang),
    number = format_manual_number(o$default, lang),
    text = if (nzchar(o$default %||% "")) o$default else "\u2014",
    "\u2014")
}

format_manual_number <- function(x, lang) {
  if (is.null(x) || !is.finite(x)) return("\u2014")
  s <- format(x, big.mark = if (lang == "es") "\u00a0" else ",", scientific = FALSE, trim = TRUE)
  if (lang == "es") s <- sub(".", ",", s, fixed = TRUE)
  s
}

# Texto con formato mínimo (cursiva, negrita, subíndices) a HTML.
manual_inline <- function(x) {
  if (is.null(x) || !nzchar(x)) return("")
  as.character(markup(x))
}

# Tabla HTML de las opciones de uno o varios análisis.
manual_options_html <- function(analyses, lang = "es") {
  texts <- manual_option_texts(lang)
  multi <- length(analyses) > 1
  # Unión de las opciones: cada una nueva va detrás de la anterior de su
  # análisis, para respetar el orden de las secciones y de las opciones.
  rows <- list()
  for (an in analyses) {
    prev <- NULL
    for (r in manual_option_rows(an, lang)) {
      k <- paste(r$section, r$id, sep = "\u0001")
      if (is.null(rows[[k]])) {
        r$in_analyses <- an; r$by <- list(); r$by[[an]] <- r$option
        pos <- if (!is.null(prev)) match(prev, names(rows)) else {
          same <- which(vapply(rows, function(x) identical(x$section, r$section), TRUE))
          if (length(same)) max(same) else 0
        }
        new <- stats::setNames(list(r), k)
        rows <- c(rows[seq_len(pos)], new, rows[seq_along(rows) > pos])
      } else {
        rows[[k]]$in_analyses <- c(rows[[k]]$in_analyses, an); rows[[k]]$by[[an]] <- r$option
      }
      prev <- k
    }
  }
  head <- paste0("<tr><th>", if (lang == "es") "Opci\u00f3n" else "Option", "</th><th>",
                 if (lang == "es") "Qu\u00e9 hace" else "What it does", "</th><th>",
                 if (lang == "es") "Por defecto" else "Default", "</th>",
                 if (multi) paste0("<th>", if (lang == "es") "Disponible en" else "Available in", "</th>"), "</tr>")
  body <- character(0)
  section <- ""
  ncol <- if (multi) 4 else 3
  for (r in rows) {
    if (!identical(r$section, section)) {
      section <- r$section
      body <- c(body, sprintf("<tr class=\"cm-man-sec\"><th colspan=\"%d\">%s</th></tr>", ncol, htmltools::htmlEscape(section)))
    }
    descs <- stats::setNames(vapply(r$in_analyses, function(x) texts[[x]]$texts[[r$id]] %||% "", ""), r$in_analyses)
    desc_html <- manual_by_analysis(descs, texts, manual_md_inline, "<br>")
    label <- manual_inline(localize(r$option$label, lang))
    if (!is.null(r$group)) label <- paste0("<span class=\"cm-man-group\">", manual_inline(r$group), "</span> ", label)
    choices <- if (identical(r$option$type, "choice")) manual_choices_html(r$by, texts, lang) else ""
    where <- if (multi) {
      if (setequal(r$in_analyses, analyses)) if (lang == "es") "Todas" else "All"
      else paste(vapply(r$in_analyses, function(x) texts[[x]]$short %||% x, ""), collapse = ", ")
    }
    body <- c(body, paste0("<tr><td class=\"cm-man-opt\">", label, "</td><td>", desc_html, choices, "</td><td>",
                           manual_inline(manual_default(r$option, lang)), "</td>",
                           if (multi) paste0("<td>", htmltools::htmlEscape(where), "</td>"), "</tr>"))
  }
  paste0("<table class=\"cm-man-options\"><thead>", head, "</thead><tbody>", paste(body, collapse = ""), "</tbody></table>")
}

# Texto que puede cambiar de un análisis a otro: si es el mismo en todos,
# una vez; si no, agrupado («Una muestra, Relacionadas: ...»).
manual_by_analysis <- function(x, texts, fmt, sep) {
  u <- unique(unname(x))
  if (length(u) <= 1) return(fmt(u[1] %||% ""))
  paste0(vapply(u, function(val) {
    who <- names(x)[vapply(x, identical, TRUE, val)]
    paste0("<em>", htmltools::htmlEscape(paste(vapply(who, function(an) texts[[an]]$short %||% an, ""), collapse = ", ")),
           ":</em> ", fmt(val))
  }, ""), collapse = sep)
}

# Alternativas de una opción de elección (las de cada análisis, si cambian).
manual_choices_html <- function(by, texts, lang) {
  lab <- vapply(by, function(o) paste(vapply(o$choices, function(ch) manual_inline(localize(ch, lang)), ""), collapse = "\u0001"), "")
  if (length(unique(lab)) == 1) return(paste0("<ul class=\"cm-man-choices\">",
    paste0("<li>", strsplit(lab[[1]], "\u0001", fixed = TRUE)[[1]], "</li>", collapse = ""), "</ul>"))
  paste0("<div class=\"cm-man-choices\">", manual_by_analysis(lab, texts, function(v) paste0(gsub("\u0001", "; ", v, fixed = TRUE), "."), "<br>"),
         "</div>")
}

# Markdown de una línea (las descripciones de las opciones) a HTML sin <p>.
manual_md_inline <- function(x) {
  if (is.null(x) || !nzchar(x)) return("")
  h <- commonmark::markdown_html(manual_subscripts(x), extensions = TRUE, smart = TRUE)
  gsub("^<p>|</p>\n?$", "", trimws(h))
}

# Subíndices y superíndices de COMET (~z~, ^2^) a HTML, antes de convertir el
# Markdown (si no, ~texto~ se leería como tachado).
manual_subscripts <- function(h) {
  h <- gsub("~([^~ ]+)~", "<sub>\\1</sub>", h)
  gsub("\\^([^^ ]+)\\^", "<sup>\\1</sup>", h)
}

# Resultado real de un análisis con los datos de ejemplo (se guarda en memoria).
manual_cache <- new.env(parent = emptyenv())

manual_result_html <- function(spec, lang = "es") {
  key <- paste(lang, spec)
  if (!is.null(manual_cache[[key]])) return(manual_cache[[key]])
  s <- jsonlite::fromJSON(spec, simplifyVector = TRUE)
  ds <- example_dataset()
  st <- utils::modifyList(default_settings(), list(lang = lang, results_lang = lang))
  res <- run_analysis(s$analysis, ds, s$options %||% list(), lang = lang, settings = results_settings(st))
  html <- as.character(render_results(res, results_settings(st)))
  html <- paste0("<div class=\"cm-man-result cm-document\">", html, "</div>")
  assign(key, html, envir = manual_cache)
  html
}

# Capítulo en HTML.
manual_chapter_html <- function(id, lang = "es", img_prefix = "comet-manual/img/") {
  ch <- Filter(function(x) identical(x$id, id), manual_index(lang))
  if (!length(ch)) return("")
  ch <- ch[[1]]
  md <- readLines(file.path(manual_dir(lang), ch$file), warn = FALSE, encoding = "UTF-8")
  # Directivas: se guardan aparte y se reponen después de convertir el Markdown.
  blocks <- character(0)
  for (i in seq_along(md)) {
    m <- regmatches(md[i], regexec("^\\s*<!--\\s*comet:(opciones|resultado)\\s+(.*?)\\s*-->\\s*$", md[i]))[[1]]
    if (!length(m)) next
    html <- tryCatch(switch(m[2],
      opciones = manual_options_html(strsplit(trimws(m[3]), "\\s+")[[1]], lang),
      resultado = manual_result_html(m[3], lang)),
      error = function(e) sprintf("<p class=\"cm-man-error\">%s</p>", htmltools::htmlEscape(conditionMessage(e))))
    blocks <- c(blocks, html)
    md[i] <- sprintf("\n<div data-cm-block=\"%d\"></div>\n", length(blocks))
  }
  html <- commonmark::markdown_html(manual_subscripts(paste(md, collapse = "\n")), extensions = TRUE, smart = TRUE)
  html <- gsub("src=\"img/", paste0("src=\"", img_prefix), html, fixed = TRUE)
  html <- manual_heading_ids(html)
  for (k in seq_along(blocks))
    html <- sub(sprintf("<div data-cm-block=\"%d\"></div>", k), blocks[k], html, fixed = TRUE)
  html
}

# Identificadores en los títulos (## Título {#id} o, si no, a partir del texto).
manual_heading_ids <- function(html) {
  m <- gregexpr("<h([23])>(.*?)</h\\1>", html, perl = TRUE)
  found <- regmatches(html, m)[[1]]
  for (h in found) {
    lv <- sub("^<h([23])>.*", "\\1", h)
    inner <- sub("^<h[23]>(.*)</h[23]>$", "\\1", h)
    idm <- regmatches(inner, regexec("\\s*\\{#([A-Za-z0-9_-]+)\\}\\s*$", inner))[[1]]
    if (length(idm)) { id <- idm[2]; inner <- sub("\\s*\\{#[A-Za-z0-9_-]+\\}\\s*$", "", inner) }
    else id <- manual_slug(gsub("<[^>]+>", "", inner))
    html <- sub(h, sprintf("<h%s id=\"%s\">%s</h%s>", lv, id, inner, lv), html, fixed = TRUE)
  }
  html
}

manual_slug <- function(x) {
  x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = ""))
  x <- gsub("[^a-z0-9]+", "-", x)
  gsub("^-|-$", "", x)
}

#' Manual completo en un solo HTML
#'
#' Documento autónomo (estilos, letras e imágenes incrustados) con todos los
#' capítulos, listo para imprimir o convertir en PDF.
#' @param file Archivo de salida.
#' @param lang Idioma.
#' @return Invisiblemente, la ruta del archivo.
#' @export
manual_standalone <- function(file, lang = "es") {
  idx <- manual_index(lang)
  www <- system.file("app", "www", package = "comet")
  img_dir <- system.file("manual", "img", package = "comet")
  data_uri <- function(path, mime) paste0("data:", mime, ";base64,",
                                          gsub("[\r\n]", "", jsonlite::base64_enc(readBin(path, "raw", file.info(path)$size))))
  chapters <- vapply(idx, function(ch) {
    h <- manual_chapter_html(ch$id, lang, img_prefix = "img/")
    for (src in unique(regmatches(h, gregexpr("src=\"img/[^\"]+\"", h))[[1]])) {
      f <- file.path(img_dir, sub("^src=\"img/(.*)\"$", "\\1", src))
      if (file.exists(f)) h <- gsub(src, paste0("src=\"", data_uri(f, "image/png"), "\""), h, fixed = TRUE)
    }
    sprintf("<section class=\"cm-man-chapter\" id=\"cap-%s\">%s</section>", ch$id, h)
  }, "")
  css <- paste(readLines(file.path(www, "comet.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Letras incrustadas, para que el documento no dependa de otros archivos.
  for (f in unique(regmatches(css, gregexpr("vendor/fonts/[^\")]+", css))[[1]])) {
    path <- file.path(www, f)
    if (file.exists(path)) css <- gsub(f, data_uri(path, if (grepl("woff2$", f)) "font/woff2" else "font/ttf"), css, fixed = TRUE)
  }
  logo <- data_uri(file.path(www, "comet-logo.png"), "image/png")
  toc <- paste0("<ol class=\"cm-man-toc\">", paste0("<li><a href=\"#cap-", vapply(idx, `[[`, "", "id"), "\">",
                vapply(idx, function(ch) htmltools::htmlEscape(ch$title), ""), "</a></li>", collapse = ""), "</ol>")
  version <- as.character(utils::packageVersion("comet"))
  title <- if (lang == "es") "Manual de COMET" else "COMET manual"
  doc <- paste0(
    "<!DOCTYPE html><html lang=\"", lang, "\"><head><meta charset=\"utf-8\"><title>", title, "</title><style>", css,
    "\n", manual_print_css(), "</style></head><body class=\"cm-man-print\">",
    "<header class=\"cm-man-cover\"><img src=\"", logo, "\" alt=\"COMET\"><h1>", title, "</h1><p>",
    if (lang == "es") "Versi\u00f3n " else "Version ", version, "</p></header>",
    "<nav class=\"cm-man-print-toc\"><h2>", if (lang == "es") "\u00cdndice" else "Contents", "</h2>", toc, "</nav>",
    paste(chapters, collapse = "\n"), "</body></html>")
  writeLines(enc2utf8(doc), file, useBytes = TRUE)
  invisible(file)
}

# Estilos de impresión del manual (además de comet.css).
manual_print_css <- function() {
  paste(
    "@page { size: A4; margin: 22mm 20mm 20mm 20mm; }",
    "html, body, html body.cm-man-print { height: auto; overflow: visible; background: #fff; }",
    "body.cm-man-print { font-family: var(--cm-font-ui); color: var(--cm-ink); font-size: 10.5pt; }",
    ".cm-man-cover { height: 240mm; display: flex; flex-direction: column; justify-content: center; align-items: flex-start;",
    "  border-left: 6px solid var(--cm-hi); padding-left: 18mm; page-break-after: always; }",
    ".cm-man-cover img { width: 90mm; margin-bottom: 14mm; }",
    ".cm-man-cover h1 { font-family: var(--cm-font-serif); font-size: 30pt; color: var(--cm-slate); margin: 0 0 4mm; }",
    ".cm-man-cover p { color: var(--cm-muted); font-size: 12pt; }",
    ".cm-man-print-toc { page-break-after: always; }",
    ".cm-man-chapter { page-break-before: always; }",
    ".cm-man-print .cm-copy-obj, .cm-man-print .cm-result-actions { display: none !important; }",
    sep = "\n")
}

# Ventana del manual en el programa.
manual_modal <- function(L) {
  m <- shiny::modalDialog(
    title = htmltools::tagList(htmltools::tags$img(src = "comet-www/comet-logo-white.png", alt = "COMET"), L("manual.title"),
                               htmltools::tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal",
                                                      `aria-label` = L("common.close"))),
    htmltools::tags$nav(class = "cm-manual-nav", shiny::uiOutput("manual_nav")),
    htmltools::tags$div(class = "cm-manual-page", shiny::uiOutput("manual_page")),
    size = "xl", easyClose = TRUE, footer = NULL)
  htmltools::tagAppendAttributes(m, class = "cm-manual-modal")
}

# Índice de la ventana del manual, por partes.
manual_nav_ui <- function(current, lang = "es") {
  idx <- manual_index(lang)
  out <- list()
  part <- ""
  for (ch in idx) {
    if (!identical(ch$part %||% "", part)) {
      part <- ch$part %||% ""
      out[[length(out) + 1]] <- htmltools::tags$div(class = "cm-manual-part", part)
    }
    out[[length(out) + 1]] <- htmltools::tags$button(
      type = "button", class = paste("cm-manual-link", if (identical(ch$id, current)) "is-active"),
      `data-chapter` = ch$id, ch$title)
  }
  htmltools::tagList(out)
}
