# Acerca de COMET: versión, créditos, licencia, cita y componentes de terceros -----
#
# La versión y la fecha se leen del propio paquete (DESCRIPTION), para que no
# se desfasen. Se muestran en la barra de estado y en la ventana «Acerca de
# COMET» (menú Archivo o pulsando la versión), y también en el manual.

comet_repo_url <- function() "https://github.com/Pablo-Najera/COMET"

# Versión y fecha de la versión instalada.
comet_info <- function() {
  desc <- tryCatch(utils::packageDescription("comet"), error = function(e) NULL)
  ver <- if (is.null(desc) || is.null(desc$Version)) "" else desc$Version
  date <- if (is.null(desc) || is.null(desc$Date)) NA else as.Date(desc$Date)
  list(version = ver, date = date)
}

# Fecha escrita, p. ej., «12 de diciembre de 2026» o «December 12, 2026».
comet_date_text <- function(date, lang = "es") {
  if (is.na(date)) return("")
  months <- list(
    es = c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre",
           "octubre", "noviembre", "diciembre"),
    en = c("January", "February", "March", "April", "May", "June", "July", "August", "September",
           "October", "November", "December"))
  m <- as.integer(format(date, "%m")); d <- as.integer(format(date, "%d")); y <- format(date, "%Y")
  if (identical(lang, "en")) paste0(months$en[m], " ", d, ", ", y)
  else paste0(d, " de ", months$es[m], " de ", y)
}

# Personas de la ventana «Acerca de COMET», según su papel en DESCRIPTION
# (Authors@R): creador y mantenedor (cre), coautores (los demás aut) y
# contribuidores (ctb). Para añadir a alguien basta con ponerlo allí.
comet_people <- function(people = NULL) {
  if (is.null(people)) {
    desc <- tryCatch(utils::packageDescription("comet"), error = function(e) NULL)
    people <- if (is.null(desc) || is.null(desc[["Authors@R"]])) NULL
      else tryCatch(eval(parse(text = desc[["Authors@R"]])), error = function(e) NULL)
  }
  if (is.null(people)) return(list(creator = "Pablo N\u00e1jera", coauthors = character(0), contributors = character(0)))
  name <- vapply(people, function(p) paste(c(p$given, p$family), collapse = " "), "")
  has <- function(r) vapply(people, function(p) r %in% p$role, TRUE)
  list(creator = name[has("cre")], coauthors = name[has("aut") & !has("cre")], contributors = name[has("ctb") & !has("aut") & !has("cre")])
}
# Textos: etiqueta y nombres (una raya si todavía no hay nadie).
comet_credits <- function(L, people = comet_people())
  lapply(stats::setNames(nm = names(people)), function(k) list(
    label = L(paste0("about.", k)), names = if (length(people[[k]])) paste(people[[k]], collapse = ", ") else "\u2014"))

# Autores (papel «aut») del paquete, como en APA: «Nájera, P.».
comet_authors <- function() {
  desc <- tryCatch(utils::packageDescription("comet"), error = function(e) NULL)
  people <- if (is.null(desc) || is.null(desc[["Authors@R"]])) NULL
    else tryCatch(eval(parse(text = desc[["Authors@R"]])), error = function(e) NULL)
  if (is.null(people)) return(list(full = "Pablo N\u00e1jera", apa = "N\u00e1jera, P."))
  aut <- people[vapply(people, function(p) "aut" %in% p$role, TRUE)]
  full <- vapply(aut, function(p) paste(p$given, p$family), "")
  apa <- vapply(aut, function(p) paste0(p$family, ", ",
                                        paste0(substr(strsplit(paste(p$given, collapse = " "), " ")[[1]], 1, 1), ".", collapse = " ")), "")
  apa_all <- if (length(apa) <= 1) apa
    else paste0(paste(apa[-length(apa)], collapse = ", "), ", & ", apa[length(apa)])
  list(full = full, apa = apa_all)
}

# Los mismos autores como pares (apellido, iniciales), para AMA y Chicago.
comet_author_pairs <- function() {
  a <- strsplit(sub(", & ", ", ", comet_authors()$apa, fixed = TRUE), "(?<=\\.), ", perl = TRUE)[[1]]
  strsplit(a, ", ", fixed = TRUE)
}

# Cita de COMET en formato APA (7.ª ed.), con *cursiva* para el título.
# Los autores (rol "aut" en DESCRIPTION) salen en la cita desde la 0.2.3 (Pablo,
# 23-12). Sin ellos, `comet_show_authors <- FALSE`.
comet_show_authors <- TRUE
comet_citation <- function(info = comet_info()) {
  year <- if (is.na(info$date)) format(Sys.Date(), "%Y") else format(info$date, "%Y")
  title <- "*COMET* "
  if (comet_show_authors)
    paste0(comet_authors()$apa, " (", year, "). ", title, "(Version ", info$version, ") [Computer software]. ", comet_repo_url())
  else paste0(title, "(Version ", info$version, ") [Computer software]. (", year, "). ", comet_repo_url())
}

# Enlace para informar de un problema: un issue nuevo en GitHub con la versión
# de COMET, el sistema operativo y la versión de R ya escritos (nunca datos del
# usuario).
about_issue_url <- function(lang = "es", info = comet_info()) {
  os <- tryCatch(utils::osVersion, error = function(e) NULL)
  if (is.null(os) || !nzchar(os)) os <- R.version$platform
  body <- if (identical(lang, "en")) paste0(
    "**COMET version:** ", info$version, "\n**Operating system:** ", os, "\n**R:** ", R.version$major, ".", R.version$minor,
    "\n\n**What happened?**\n\n\n**What did you expect?**\n\n\n**Steps to reproduce it** (analysis, options...):\n1. \n",
    "\n<!-- Please do not attach confidential data. -->\n")
  else paste0(
    "**Versi\u00f3n de COMET:** ", info$version, "\n**Sistema operativo:** ", os, "\n**R:** ", R.version$major, ".", R.version$minor,
    "\n\n**\u00bfQu\u00e9 ha pasado?**\n\n\n**\u00bfQu\u00e9 esperabas?**\n\n\n**Pasos para reproducirlo** (an\u00e1lisis, opciones...):\n1. \n",
    "\n<!-- Por favor, no adjuntes datos confidenciales. -->\n")
  paste0(comet_repo_url(), "/issues/new?body=", utils::URLencode(enc2utf8(body), reserved = TRUE))
}

# Componentes de terceros: los incluidos en COMET y los paquetes de R que usa
# al calcular (Imports), con su versión instalada y su licencia.
third_party_components <- function() {
  bundled <- data.frame(
    name = c("Bootstrap", "jQuery", "selectize.js", "Tabulator", "Bootstrap Icons", "Phosphor Icons",
             "IBM Plex Sans", "Source Serif 4", "Source Sans 3", "Atkinson Hyperlegible", "Major Mono Display",
             "Electron (Chromium, Node.js)"),
    what = c("ui", "ui", "ui", "ui", "icons", "icons", "font", "font", "font", "font", "font", "app"),
    license = c("MIT", "MIT", "Apache-2.0", "MIT", "MIT", "MIT", "SIL OFL 1.1", "SIL OFL 1.1", "SIL OFL 1.1", "SIL OFL 1.1", "SIL OFL 1.1", "MIT"),
    stringsAsFactors = FALSE)
  imports <- tryCatch(utils::packageDescription("comet")$Imports, error = function(e) NULL)
  pkgs <- if (is.null(imports)) character(0)
    else trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
  pkgs <- setdiff(pkgs[nzchar(pkgs)], c("stats", "utils", "tools"))
  r_pkgs <- do.call(rbind, lapply(sort(pkgs), function(p) {
    d <- tryCatch(utils::packageDescription(p), error = function(e) NULL)
    if (is.null(d) || !is.list(d)) return(NULL)
    data.frame(name = p, version = d$Version %||% "", license = gsub("\\s*\\|\\s*file LICEN[SC]E", "", d$License %||% ""),
               stringsAsFactors = FALSE)
  }))
  list(bundled = bundled, r = rbind(data.frame(name = "R", version = paste(R.version$major, R.version$minor, sep = "."),
                                               license = "GPL-2 | GPL-3", stringsAsFactors = FALSE), r_pkgs))
}

# Ventana «Acerca de COMET».
about_modal <- function(L, lang = "es") {
  info <- comet_info()
  tp <- third_party_components()
  cite <- comet_citation(info)
  link <- function(href, ...) htmltools::tags$a(href = href, target = "_blank", rel = "noopener", ...)
  cell <- htmltools::tags$td
  shiny::modalDialog(
    title = htmltools::tagList(cm_icon("info"), " ", L("about.title")),
    size = "l", easyClose = TRUE, footer = shiny::modalButton(L("common.close")),
    htmltools::tags$div(
      class = "cm-about",
      htmltools::tags$div(class = "cm-about-head",
        htmltools::tags$img(src = "comet-www/comet-logo.svg", alt = "COMET", class = "cm-about-logo"),
        htmltools::tags$div(
          htmltools::tags$div(class = "cm-about-version",
                              L("about.version", version = info$version, date = comet_date_text(info$date, lang))),
          htmltools::tags$div(class = "cm-about-tagline", L("about.tagline")))),
      htmltools::tags$p(L("about.group")),
htmltools::tags$dl(class = "cm-about-people", lapply(comet_credits(L), function(x)
        htmltools::tagList(htmltools::tags$dt(x$label), htmltools::tags$dd(x$names)))),
      htmltools::tags$p(class = "cm-about-ai", cm_icon("info"), " ", L("about.ai")),
      htmltools::tags$div(class = "cm-about-actions",
        link(about_issue_url(lang, info), class = "btn btn-primary btn-sm", cm_icon("bug"), " ", L("about.report")),
        link(comet_repo_url(), class = "btn btn-outline-secondary btn-sm", cm_icon("tree-structure"), " ", L("about.source")),
        htmltools::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm", `data-cm-manual` = "",
                               `data-bs-dismiss` = "modal", cm_icon("book-open"), " ", L("manual.title"))),
      htmltools::tags$p(class = "cm-muted cm-small", L("about.report_help")),
      htmltools::tags$h6(class = "cm-settings-heading", cm_icon("quotes"), " ", L("about.cite")),
      htmltools::tags$div(class = "cm-about-cite",
        htmltools::tags$div(class = "cm-about-cite-text", markup(cite)),
        htmltools::tags$button(class = "cm-copy btn btn-sm btn-outline-secondary", type = "button",
                               `data-done` = L("analysis.copied"), L("analysis.copy"))),
      htmltools::tags$h6(class = "cm-settings-heading", cm_icon("certificate"), " ", L("about.license")),
      htmltools::tags$p(L("about.license_text"), " ",
                        link("https://www.gnu.org/licenses/agpl-3.0.html", cm_icon("export"), " ", L("about.license_link"))),
      htmltools::tags$details(class = "cm-about-third",
        htmltools::tags$summary(L("about.third_party")),
        htmltools::tags$p(class = "cm-small", L("about.methods_code")),
        htmltools::tags$table(class = "cm-about-table",
          htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(L("about.component")), htmltools::tags$th(L("about.kind")),
                                                   htmltools::tags$th(L("about.license_col")))),
          htmltools::tags$tbody(lapply(seq_len(nrow(tp$bundled)), function(i) htmltools::tags$tr(
            cell(tp$bundled$name[i]), cell(L(paste0("about.kind_", tp$bundled$what[i]))), cell(tp$bundled$license[i]))))),
        htmltools::tags$table(class = "cm-about-table",
          htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(L("about.r_package")), htmltools::tags$th(L("about.pkg_version")),
                                                   htmltools::tags$th(L("about.license_col")))),
          htmltools::tags$tbody(lapply(seq_len(nrow(tp$r)), function(i) htmltools::tags$tr(
            cell(tp$r$name[i]), cell(tp$r$version[i]), cell(tp$r$license[i]))))))
    )
  )
}
