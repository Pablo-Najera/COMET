# Formatos de publicación: APA (por defecto), AMA y Chicago -----------------------------
#
# El formato se elige en las opciones generales (`pub_style`) y lo fijan
# run_analysis(), render_results() y las exportaciones (with_style()). Cambia:
# - los números: APA (7.ª ed., 6.36) y Chicago (18.ª ed., 9.21) quitan el
#   cero inicial de los valores acotados por 1 (p, r, R², cargas, β...); AMA
#   (11.ª ed., 18.7.1) solo en las probabilidades (P, α; format_p());
# - el símbolo del valor p: *P* en AMA (style_text());
# - las tablas y las figuras: «Tabla 1» y el título en cursiva, encima (APA);
#   «Tabla 1. Título» encima y, en las figuras, «Figura 1. Título» debajo (AMA
#   y Chicago); las notas, con «*Nota.*» (APA), «*Nota*:» (Chicago) o sin
#   etiqueta (AMA, notas al pie);
# - las referencias (ref_format()): APA 7; AMA 11 (numeradas, estilo
#   Vancouver: «Apellido AB, Apellido CD. Título. Revista. Año;Vol(Núm):págs.»);
#   Chicago autor-fecha (18.ª ed.: «Apellido, A. B., y C. D. Apellido. Año.
#   "Título." *Revista* Vol (Núm): págs.»).
# Las referencias de la base (R/references.R) están escritas en APA; aquí se
# descomponen en sus partes y se vuelven a escribir. Si alguna no se puede
# descomponer, se deja como está.

# Texto de los resultados con el formato en uso (*P* en AMA).
style_text <- function(text) {
  if (pub_style() == "ama") text <- gsub("*p*", "*P*", text, fixed = TRUE)
  text
}

# Autores en APA ("Apellido, A. B., Apellido, C., & Apellido, D.") como lista
# de c(apellido, iniciales).
ref_authors <- function(x) {
  x <- gsub(",? &", ",", x)
  m <- gregexpr("([^,]+), ((?:[A-Z\u00c0-\u00de][a-z]?\\.(?:[- ]?[A-Z\u00c0-\u00de][a-z]?\\.)*))", x, perl = TRUE)
  parts <- regmatches(x, m)[[1]]
  lapply(parts, function(p) {
    sp <- regmatches(p, regexec("^\\s*([^,]+), (.+)$", p, perl = TRUE))[[1]]
    c(trimws(sp[2]), trimws(sp[3]))
  })
}

# Descompone una referencia APA: artículo, libro o capítulo de libro.
ref_parse <- function(s) {
  m <- regmatches(s, regexec("^(.+?) \\(([0-9]{4}[a-z]?)\\)\\. (.*)$", s, perl = TRUE))[[1]]
  if (!length(m)) return(NULL)
  out <- list(authors = ref_authors(m[2]), year = m[3])
  # Autor sin iniciales (p. ej., «Student.» o una institución).
  if (!length(out$authors)) out$authors <- list(c(sub("\\.$", "", trimws(m[2])), ""))
  rest <- m[4]
  doi <- regmatches(rest, regexpr("https?://\\S+$", rest))
  if (length(doi)) { out$url <- sub("\\.$", "", doi); rest <- trimws(sub("https?://\\S+$", "", rest)) }
  # Artículo: Título. *Revista, Vol*(Núm), págs.
  a <- regmatches(rest, regexec("^(.+?[.?!]) \\*(.+?), ([^*]+)\\*(\\(([^)]+)\\))?, (.+?)\\.?$", rest, perl = TRUE))[[1]]
  if (length(a)) return(c(out, list(type = "article", title = sub("\\.$", "", a[2]), journal = a[3], volume = a[4], issue = a[6], pages = a[7])))
  # Capítulo: Título. In A. Editor (Ed.), *Libro* (pp. x–y). Editorial.
  ch <- regmatches(rest, regexec("^(.+?)[.?!] In (.+?) \\((Eds?)\\.\\), \\*(.+?)\\* \\(pp\\. ([^)]+)\\)\\. (.+?)\\.?$", rest, perl = TRUE))[[1]]
  if (length(ch)) {
    eds <- trimws(strsplit(gsub(",? &", ",", ch[3]), ",\\s*")[[1]])
    eds <- lapply(eds[nzchar(eds)], function(e) {
      sp <- regmatches(e, regexec("^((?:[A-Z\u00c0-\u00de][a-z]?\\.[- ]?)+) ?(.+)$", e, perl = TRUE))[[1]]
      if (length(sp)) c(trimws(sp[3]), trimws(sp[2])) else c(e, "")
    })
    return(c(out, list(type = "chapter", title = ch[2], editors = eds, book = ch[5], pages = ch[6], publisher = ch[7])))
  }
  # Libro: *Título* (2nd ed.) [descripción]. Editorial.
  b <- regmatches(rest, regexec("^\\*(.+?)\\*( \\(([^)]+ ed\\.)\\))?( \\[[^]]+\\])?\\. (.+?)\\.?$", rest, perl = TRUE))[[1]]
  if (length(b)) return(c(out, list(type = "book", title = b[2], edition = b[4], publisher = b[6])))
  NULL
}

ref_initials <- function(x, dots = TRUE) {
  if (dots) return(x)
  gsub("[. ]", "", gsub("-", "", x))
}

# AMA: «Apellido AB»; hasta 6 autores, si no, los 3 primeros y «et al».
ref_ama_authors <- function(a) {
  nm <- vapply(a, function(x) trimws(paste(x[1], ref_initials(x[2], FALSE))), "")
  if (length(nm) > 6) nm <- c(nm[1:3], "et al")
  paste(nm, collapse = ", ")
}

# Chicago autor-fecha: el primero «Apellido, A. B.», los demás «A. B.
# Apellido», unidos con «y» / «and»; con más de 6, los 3 primeros y «et al.».
ref_chicago_authors <- function(a, and = "and") {
  nm <- vapply(seq_along(a), function(i) if (!nzchar(a[[i]][2])) a[[i]][1] else if (i == 1) paste0(a[[i]][1], ", ", a[[i]][2]) else paste(a[[i]][2], a[[i]][1]), "")
  if (length(nm) > 6) return(paste0(paste(nm[1:3], collapse = ", "), ", et al."))
  if (length(nm) == 1) return(nm)
  if (length(nm) == 2) return(paste0(nm[1], ", ", and, " ", nm[2]))
  paste0(paste(nm[-length(nm)], collapse = ", "), ", ", and, " ", nm[length(nm)])
}

ref_join <- function(x, and) if (length(x) < 2) x else paste0(paste(x[-length(x)], collapse = ", "), if (length(x) > 2) ",", " ", and, " ", x[length(x)])

ref_doi <- function(url, style) {
  if (is.null(url) || !length(url)) return("")
  if (style == "ama" && grepl("doi.org/", url)) return(paste0(" doi:", sub("^.*doi.org/", "", url)))
  paste0(" ", url, if (style == "chicago") "." else "")
}

# Una referencia de la base (APA) en el formato en uso.
ref_format <- function(s, style = pub_style(), lang = "es") {
  if (style == "apa") return(s)
  r <- ref_parse(s)
  if (is.null(r)) return(s)
  unstar <- function(x) gsub("*", "", x, fixed = TRUE)
  and <- if (lang == "es") "y" else "and"
  if (style == "ama") {
    au <- ref_ama_authors(r$authors)
    r$pages <- gsub("\u2013", "-", r$pages %||% "")
    switch(r$type,
      article = paste0(au, ". ", unstar(r$title), ". *", r$journal, "*. ", sub("[a-z]$", "", r$year), ";", r$volume,
                       if (!is.null(r$issue) && nzchar(r$issue)) paste0("(", r$issue, ")"), ":", r$pages, ".", ref_doi(r$url, style)),
      book = paste0(au, ". *", r$title, "*.", if (nzchar(r$edition %||% "")) paste0(" ", r$edition), " ", r$publisher, "; ",
                    sub("[a-z]$", "", r$year), ".", ref_doi(r$url, style)),
      chapter = paste0(au, ". ", unstar(r$title), ". In: ", paste(vapply(r$editors, function(e) paste(e[1], ref_initials(e[2], FALSE)), ""), collapse = ", "),
                       ", ", if (length(r$editors) > 1) "eds" else "ed", ". *", r$book, "*. ", r$publisher, "; ", sub("[a-z]$", "", r$year),
                       ":", r$pages, "."),
      s)
  } else {
    au <- ref_chicago_authors(r$authors, and)
    if (!grepl("\\.$", au)) au <- paste0(au, ".")
    q1 <- if (lang == "es") "\u00ab" else "\u201c"; q2 <- if (lang == "es") "\u00bb" else "\u201d"
    switch(r$type,
      article = paste0(au, " ", r$year, ". ", q1, unstar(r$title), ".", q2, " *", r$journal, "* ", r$volume,
                       if (!is.null(r$issue) && nzchar(r$issue)) paste0(" (", r$issue, ")"), ": ", r$pages, ".", ref_doi(r$url, style)),
      book = paste0(au, " ", r$year, ". *", r$title, "*.", if (nzchar(r$edition %||% "")) paste0(" ", r$edition), " ", r$publisher, ".",
                    ref_doi(r$url, style)),
      chapter = paste0(au, " ", r$year, ". ", q1, unstar(r$title), ".", q2, " ", if (lang == "es") "En" else "In", " *", r$book, "*, ",
                       if (lang == "es") "editado por " else "edited by ",
                       ref_join(vapply(r$editors, function(e) trimws(paste(e[2], e[1])), ""), and), ", ", r$pages, ". ", r$publisher, "."),
      s)
  }
}

# Cita de un paquete de R en AMA o Chicago, a partir de su entrada
# bibliográfica (citation()).
package_reference_style <- function(pkg, style = pub_style(), lang = "es") {
  cit <- tryCatch(suppressWarnings(utils::citation(pkg))[1], error = function(e) NULL)
  ver <- if (pkg == "base") paste(R.version$major, R.version$minor, sep = ".") else
    tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "")
  if (is.null(cit)) return(paste0(pkg, " (", ver, ")."))
  e <- unclass(cit)[[1]]
  pers <- e$author
  au <- lapply(seq_along(pers), function(i) {
    p <- pers[[i]]
    fam <- paste(p$family, collapse = " "); giv <- paste(p$given, collapse = " ")
    if (!nzchar(fam)) fam <- giv
    ini <- if (nzchar(giv) && fam != giv) paste0(paste0(substr(strsplit(giv, "[ -]")[[1]], 1, 1), "."), collapse = " ") else ""
    c(fam, ini)
  })
  title <- gsub("[{}]", "", e$title %||% pkg)
  year <- e$year %||% format(Sys.Date(), "%Y")
  url <- e$url %||% ""; url <- strsplit(url, ",\\s*")[[1]][1]
  doi <- e$doi %||% ""
  link <- if (nzchar(doi)) paste0("https://doi.org/", doi) else url
  org <- e$organization %||% ""
  rname <- function(x) if (!nzchar(x[2])) x[1] else if (style == "ama") paste(x[1], ref_initials(x[2], FALSE)) else x
  if (style == "ama") {
    who <- if (length(au)) paste(vapply(au, function(x) if (nzchar(x[2])) paste(x[1], ref_initials(x[2], FALSE)) else x[1], ""), collapse = ", ") else org
    return(paste0(who, ". *", title, "*. ", if (pkg == "base") "Version " else "R package version ", ver, ". ", if (nzchar(org)) paste0(org, "; ") else "",
                  year, ".", if (nzchar(link)) paste0(" ", link) else ""))
  }
  and <- if (lang == "es") "y" else "and"
  who <- if (length(au)) {
    if (all(vapply(au, function(x) nzchar(x[2]), TRUE))) ref_chicago_authors(au, and)
    else paste(vapply(au, `[`, "", 1), collapse = ", ")
  } else org
  paste0(who, ". ", year, ". *", title, "*. ", if (pkg == "base") "Version " else "R package version ", ver, ".",
         if (nzchar(org) && pkg == "base") paste0(" ", org, ".") else "", if (nzchar(link)) paste0(" ", link, ".") else "")
}

# Título del informe: «Informe APA» o, con otro formato, «Informe (AMA)».
report_label <- function(lang = "es") {
  if (pub_style() == "apa") return(tr("results.report", lang))
  paste0(if (lang == "es") "Informe (" else "Report (", if (pub_style() == "ama") "AMA" else "Chicago", ")")
}
