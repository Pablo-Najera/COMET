# Objetos de resultados -------------------------------------------------------
#
# Los análisis no producen HTML directamente: devuelven una lista ordenada de
# elementos (títulos, tablas, gráficos, notas, informes APA...). Así el mismo
# resultado puede mostrarse en la aplicación, imprimirse en la consola o
# exportarse a otros formatos.
#
# En los textos (notas, informes) se admite *cursiva* con asteriscos, como en
# APA para los símbolos estadísticos (*M*, *DT*, *t*, *p*...), ~subíndices~ y
# ^superíndices^.

#' Contenedor de resultados
#'
#' @param ... Elementos creados con `heading()`, `result_table()`,
#'   `result_plot()`, `apa_report()`, `note()` o `error_message()`.
#' @param save Lista opcional de variables que el análisis guarda en los
#'   datos: cada elemento, con el nombre de la variable, es una lista con
#'   `values` (un valor por caso), `label` y `measure`.
#' @export
results <- function(..., save = NULL) {
  items <- Filter(Negate(is.null), list(...))
  structure(list(items = items, save = save), class = "comet_results")
}

# Resultado de un cálculo cancelado: una nota; la aplicación añade el botón
# para calcular de nuevo.
cancelled_results <- function(lang = "es") {
  r <- results(note(tr("results.cancelled", lang)))
  r$cancelled <- TRUE
  r
}

#' Título de sección dentro de los resultados
#' @param text Texto (por idioma o clave de traducción).
#' @export
heading <- function(text) structure(list(type = "heading", text = text), class = "comet_item")

#' Nota explicativa
#' @param text Texto (por idioma o clave de traducción).
#' @export
note <- function(text) structure(list(type = "note", text = text), class = "comet_item")

#' Mensaje de error
#' @param text Texto (por idioma o clave de traducción).
#' @export
error_message <- function(text) structure(list(type = "error", text = text), class = "comet_item")

# Código (p. ej., la sintaxis de lavaan), en un bloque con botón de copiar.
code_block <- function(text, title = NULL) structure(list(type = "code", text = text, title = title), class = "comet_item")

#' Mini-informe en formato APA
#'
#' Texto listo para copiar en un manuscrito (p. ej., "*t*(58) = 2,31,
#' *p* = ,024"). Se muestra con un botón de copiar.
#' @param text Texto o vector de textos (un párrafo por elemento).
#' @export
apa_report <- function(text) {
  if (!length(text)) return(NULL)
  structure(list(type = "report", text = text), class = "comet_item")
}

#' Columna de una tabla de resultados
#'
#' @param name Nombre de la columna en el data.frame.
#' @param title Encabezado que se muestra.
#' @param format Formato de los valores:
#'   - "text": texto tal cual.
#'   - "integer": números sin decimales.
#'   - "number": números con los decimales elegidos por el usuario.
#'   - "number_nolead": como "number", sin cero inicial (valores acotados por
#'     1, como *r* o *p*).
#'   - "p": valor *p* al estilo APA ("< ,001").
#'   - "percent": porcentaje con un decimal.
#'   - "n_pct": frecuencia y porcentaje, "12 (10,0 %)"; cada celda es un
#'     vector `c(n, porcentaje)` en una columna de tipo lista.
#'   - "ci": intervalo de confianza "[a; b]" en una sola columna; cada celda
#'     es `c(inferior, superior)`. Si `data` no tiene esa columna pero tiene
#'     `low` y `high`, [result_table()] la construye a partir de ellas.
#'
#'   En una columna de tipo lista cada celda puede ser un número (que se
#'   formatea) o un texto (que se muestra tal cual).
#' @param markup Aplicar el formato de texto (`**negrita**`, `*cursiva*`) también
#'   en una columna numérica: las celdas que son texto (p. ej., un valor ya
#'   formateado con asteriscos) lo admiten.
#' @param heat Colorear el fondo de las celdas según el valor (de −1, azul,
#'   a 1, rojo; p. ej., cargas factoriales).
#' @param nolead Sin cero inicial en "number" y "ci" (como "number_nolead"):
#'   `TRUE` o un vector lógico, una posición por fila, si solo algunas filas
#'   son valores que no pueden pasar de 1.
#' @export
res_col <- function(name, title = name, format = "number", heat = FALSE, markup = FALSE, nolead = NULL) {
  stopifnot(format %in% c("text", "integer", "number", "p", "number_nolead", "percent", "n_pct", "ci"))
  c(list(name = name, title = title, format = format, heat = heat, markup = markup), if (any(nolead)) list(nolead = nolead))
}

# Color de fondo de una celda según su valor entre −1 (azul), 0 (blanco) y 1
# (rojo), p. ej., para las cargas factoriales.
heat_color <- function(v) {
  if (!is.numeric(v) || is.na(v)) return(NULL)
  v <- max(-1, min(1, v))
  mix <- function(a, b, t) round(a + (b - a) * t)
  col <- if (v >= 0) c(mix(255, 214, v), mix(255, 96, v), mix(255, 77, v)) else c(mix(255, 59, -v), mix(255, 110, -v), mix(255, 165, -v))
  sprintf("background-color: rgb(%d, %d, %d)%s", col[1], col[2], col[3], if (abs(v) > .6) "; color: #fff" else "")
}

#' Tabla de resultados
#'
#' @param data data.frame con los valores sin formatear.
#' @param columns Lista de columnas creadas con [res_col()]. Las columnas de
#'   `data` que no aparezcan aquí no se muestran.
#' @param title Título de la tabla.
#' @param notes Notas de la tabla (vector de textos); se muestran tras
#'   "*Nota.*", como en APA.
#' @param report Mini-informe APA que se muestra debajo de la tabla (ver
#'   [apa_report()]).
#' @export
result_table <- function(data, columns, title = NULL, notes = NULL, report = NULL) {
  stopifnot(is.data.frame(data))
  for (cl in columns) if (cl$format == "ci" && !cl$name %in% names(data) && all(c("low", "high") %in% names(data)))
    data[[cl$name]] <- Map(c, data$low, data$high)
  missing <- setdiff(vapply(columns, `[[`, "", "name"), names(data))
  if (length(missing)) stop("Columnas inexistentes: ", paste(missing, collapse = ", "))
  structure(list(type = "table", data = data, columns = columns, title = title,
                 notes = notes, report = report), class = "comet_item")
}

# Texto sin las marcas de formato (*, ^, ~).
plain_text <- function(x) gsub("[*^~]", "", x)

#' Gráfico de resultados
#'
#' @param plot Gráfico de ggplot2 (se recomienda [theme_apa()]).
#' @param title Título de la figura.
#' @param note Nota de la figura.
#' @param width,height Tamaño en pulgadas.
#' @param keep_aspect Si al cambiar el tamaño se conserva la proporción (diagramas).
#' @export

result_plot <- function(plot, title = NULL, note = NULL, width = 6, height = 4, keep_aspect = FALSE) {
  # Tamaño elegido arrastrando la esquina (run_analysis() deja los tamaños
  # guardados en el análisis): por número de gráfico, si el título coincide.
  pc <- getOption("comet.plot_ctx")
  idx <- NULL
  if (is.environment(pc)) {
    pc$n <- pc$n + 1L
    idx <- pc$n
    ttl <- plain_text(localize(if (is.null(title)) "" else title))
    # En QUALIA, por título: al marcar otros análisis cambia el número.
    sz <- if (isTRUE(pc$by_title)) pc$sizes[[ttl]] else pc$sizes[[as.character(idx)]]
    if (!is.null(sz) && identical(as.character(sz$title %||% ""), ttl)) {
      w0 <- width
      width <- min(30, max(2, as.numeric(sz$w)))
      height <- if (keep_aspect) height * width / w0 else min(30, max(1.5, as.numeric(sz$h)))
    }
  }
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  open_png(file, width, height)
  tryCatch(print(plot), finally = grDevices::dev.off())
  img <- paste0("data:image/png;base64,", base64_file(file))
  structure(list(type = "plot", src = img, title = title, note = note, width = width, height = height, plot_index = idx,
                 resizable = !is.null(idx)),
            class = "comet_item")
}

# Dispositivo PNG que funcione en cada sistema: ragg si está instalado; en
# macOS, Quartz (Cairo necesita XQuartz); si no, Cairo o el de serie.
open_png <- function(file, width, height, res = 144) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    return(ragg::agg_png(file, width = width, height = height, units = "in", res = res))
  }
  type <- if (Sys.info()[["sysname"]] == "Darwin" && capabilities("aqua")) "quartz"
          else if (capabilities("cairo")) "cairo" else NULL
  if (is.null(type)) grDevices::png(file, width = width, height = height, units = "in", res = res)
  else grDevices::png(file, width = width, height = height, units = "in", res = res, type = type)
}

base64_file <- function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  chars <- c(LETTERS, letters, 0:9, "+", "/")
  n <- length(bytes)
  pad <- (3 - n %% 3) %% 3
  v <- c(as.integer(bytes), rep(0L, pad))
  i <- seq(1, length(v), by = 3)
  b <- bitwOr(bitwOr(bitwShiftL(v[i], 16L), bitwShiftL(v[i + 1], 8L)), v[i + 2])
  out <- rbind(chars[bitwAnd(bitwShiftR(b, 18L), 63L) + 1], chars[bitwAnd(bitwShiftR(b, 12L), 63L) + 1],
               chars[bitwAnd(bitwShiftR(b, 6L), 63L) + 1], chars[bitwAnd(b, 63L) + 1])
  out <- paste(out, collapse = "")
  if (pad) out <- paste0(substr(out, 1, nchar(out) - pad), strrep("=", pad))
  out
}

# Formato de valores ------------------------------------------------------------

format_cell <- function(v, format, settings, nolead = FALSE) {
  lang <- settings$lang
  if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))) return("\u2014")
  if (is.character(v)) return(v[1])
  switch(format,
    text = as.character(v[1]),
    integer = format_number(v[1], 0, lang),
    number = format_number(v[1], settings$decimals, lang),
    number_nolead = format_number(v[1], settings$decimals, lang, leading_zero = FALSE),
    p = format_p(v[1], settings$p_decimals, lang),
    percent = paste0(format_number(v[1], 1, lang), "\u00a0%"),
    n_pct = paste0(format_number(v[1], 0, lang), " (", format_number(v[2], 1, lang), "\u00a0%)"),
    ci = if (all(is.na(v))) "\u2014" else format_ci(v[1], v[2], settings$decimals, lang, leading_zero = !nolead)
  )
}

# Columna de una tabla, con su formato (y las filas sin cero inicial, `nolead`).
format_res_col <- function(cl, data, settings) {
  x <- data[[cl$name]]
  out <- format_column(x, cl$format, settings)
  nl <- cl$nolead
  if (any(nl) && cl$format %in% c("number", "ci")) {
    i <- which(rep_len(nl, length(out)))
    fmt <- if (cl$format == "number") "number_nolead" else "ci"
    out[i] <- vapply(i, function(k) format_cell(x[[k]], fmt, settings, nolead = TRUE), "")
  }
  out
}

format_column <- function(x, format, settings) {
  if (is.list(x)) return(vapply(x, format_cell, "", format = format, settings = settings))
  lang <- settings$lang
  switch(format,
    text = ifelse(is.na(x), "\u2014", as.character(x)),
    integer = format_number(x, 0, lang),
    number = format_number(x, settings$decimals, lang),
    number_nolead = format_number(x, settings$decimals, lang, leading_zero = FALSE),
    p = format_p(x, settings$p_decimals, lang),
    percent = ifelse(is.na(x), "\u2014", paste0(format_number(x, 1, lang), "\u00a0%")),
    n_pct = vapply(x, format_cell, "", format = "integer", settings = settings)
  )
}

# Convierte **negrita** y *cursiva* en HTML (tras escapar el texto).
# "\\*" escribe un asterisco literal (p. ej., en las notas de significación).
markup <- function(text) {
  text <- style_text(text)
  html <- htmltools::htmlEscape(text)
  html <- gsub("\\*", "\u0001", html, fixed = TRUE)
  html <- gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", html)
  html <- gsub("\\*([^*]+)\\*", "<em>\\1</em>", html)
  html <- gsub("\u0001", "*", html, fixed = TRUE)
  html <- gsub("\\^([^^]+)\\^", "<sup>\\1</sup>", html)
  htmltools::HTML(gsub("~([^~]+)~", "<sub>\\1</sub>", html))
}

# HTML ----------------------------------------------------------------------------

#' Convierte los resultados en HTML
#' @param res Objeto creado con [results()].
#' @param settings Ajustes (idioma y decimales).
#' @export
render_results <- function(res, settings = default_settings()) {
  lang <- settings$lang
  old <- with_style(settings)
  on.exit(options(old))
  items <- lapply(res$items, function(it) {
    switch(it$type,
      heading = htmltools::tags$h3(class = "res-heading", localize(it$text, lang)),
      note = htmltools::tags$p(class = "res-note", markup(localize(it$text, lang))),
      error = htmltools::tags$div(class = "res-error", role = "alert", localize(it$text, lang)),
      code = htmltools::tags$div(
        class = "cm-syntax res-code",
        htmltools::tags$div(class = "cm-syntax-head",
                            htmltools::tags$span(htmltools::tags$i(class = "bi bi-code-slash"),
                                                 if (!is.null(it$title)) markup(localize(it$title, lang))),
                            htmltools::tags$button(class = "cm-copy", type = "button",
                                                   `data-done` = tr("analysis.copied", if (is.null(settings$ui_lang)) lang else settings$ui_lang),
                                                   tr("analysis.copy", if (is.null(settings$ui_lang)) lang else settings$ui_lang))),
        htmltools::tags$pre(htmltools::HTML(paste0("<code>", htmltools::htmlEscape(localize(it$text, lang)), "</code>")))),
      report = render_report(it, lang),
      references = render_references(it, lang),
      credits = render_credits(it, lang),
      plot = render_plot(it, lang, if (is.null(settings$ui_lang)) lang else settings$ui_lang),
      table = render_table(it, settings)
    )
  })
  htmltools::tagList(items)
}

render_report <- function(it, lang) {
  htmltools::tags$div(
    class = "res-report",
    htmltools::tags$div(
      class = "res-report-head",
      htmltools::tags$span(htmltools::tags$i(class = "bi bi-journal-text"), report_label(lang)),
      htmltools::tags$button(type = "button", class = "cm-copy cm-copy-report",
                             `data-done` = tr("analysis.copied", lang), tr("analysis.copy", lang))
    ),
    htmltools::tags$div(class = "res-report-body",
                        lapply(localize(it$text, lang), function(p) htmltools::tags$p(markup(p))))
  )
}

copy_button <- function(lang) {
  htmltools::tags$button(type = "button", class = "cm-copy-obj", title = tr("results.copy_object", lang),
                         `data-done` = tr("analysis.copied", lang),
                         htmltools::tags$i(class = "bi bi-clipboard"), htmltools::tags$span(tr("analysis.copy", lang)))
}

render_plot <- function(it, lang, ui_lang = lang) {
  # Los gráficos se pueden redimensionar arrastrando la esquina.
  resizable <- isTRUE(it$resizable)
  # Diagrama de SEM: posiciones de las variables para arrastrar efectos.
  sem <- if (!is.null(it$sem)) as.character(jsonlite::toJSON(it$sem, auto_unbox = TRUE, digits = 5)) else NULL
  htmltools::tags$figure(
    class = paste("res-figure res-copyable", if (resizable) "res-resizable", if (!is.null(sem)) "res-sem"),
    `data-sem` = sem, `data-plot-index` = it$plot_index,
    `data-plot-title` = if (!is.null(it$plot_index)) plain_text(localize(if (is.null(it$title)) "" else it$title, lang)),
    copy_button(ui_lang),
    # APA: número y título encima; AMA y Chicago: «Figura 1. Título» debajo.
    if (pub_style() == "apa" && !is.null(it$number)) htmltools::tags$div(class = "res-label", tr("export.figure", lang, n = it$number)),
    if (pub_style() == "apa" && !is.null(it$title)) htmltools::tags$figcaption(markup(localize(it$title, lang))),
    htmltools::tags$div(
      class = "res-plot-box",
      htmltools::tags$img(src = it$src, alt = localize(if (is.null(it$title)) "" else it$title, lang),
                          style = paste0("max-width:", it$width * 96, "px")),
      if (resizable) htmltools::tags$span(class = "res-resize-handle", title = tr("results.resize", ui_lang),
                                          htmltools::tags$i(class = "bi bi-arrows-angle-expand"))),
    if (pub_style() != "apa" && (!is.null(it$title) || !is.null(it$number)))
      htmltools::tags$figcaption(class = "res-caption-below",
                                 if (!is.null(it$number)) htmltools::tags$strong(paste0(tr("export.figure", lang, n = it$number), ". ")),
                                 if (!is.null(it$title)) markup(localize(it$title, lang))),
    if (!is.null(it$note)) htmltools::tags$div(class = "res-figure-note", note_label(lang), markup(localize(it$note, lang)))
  )
}

# Etiqueta de las notas de tablas y figuras: «*Nota.*» (APA), «Nota:»
# (Chicago) o ninguna (AMA: notas al pie de la tabla).
note_label <- function(lang) {
  switch(pub_style(),
    ama = NULL,
    chicago = htmltools::HTML(paste0("<em>", htmltools::htmlEscape(sub("\\.$", "", tr("results.note", lang))), "</em>: ")),
    htmltools::tagList(htmltools::tags$em(tr("results.note", lang)), " "))
}

render_table <- function(it, settings) {
  lang <- settings$lang
  cols <- it$columns
  align <- function(cl) if (cl$format == "text") "txt" else "num"
  header <- htmltools::tags$tr(lapply(cols, function(cl) {
    htmltools::tags$th(class = align(cl), markup(localize(cl$title, lang)))
  }))
  formatted <- lapply(cols, function(cl) format_res_col(cl, it$data, settings))
  body <- lapply(seq_len(nrow(it$data)), function(i) {
    htmltools::tags$tr(lapply(seq_along(cols), function(j) {
      v <- formatted[[j]][i]
      raw <- if (isTRUE(cols[[j]]$heat)) {
        r <- it$data[[cols[[j]]$name]][[i]]
        vv <- attr(it$data, "values")
        if (!is.numeric(r) && is.data.frame(vv) && !is.null(vv[[cols[[j]]$name]])) r <- vv[[cols[[j]]$name]][[i]]
        r
      }
      htmltools::tags$td(class = align(cols[[j]]), style = if (isTRUE(cols[[j]]$heat)) heat_color(raw),
                         if (cols[[j]]$format == "text" || isTRUE(cols[[j]]$markup)) markup(v) else v)
    }))
  })
  notes <- if (length(it$notes)) {
    texts <- vapply(it$notes, function(n) localize(n, lang), "")
    htmltools::tags$div(class = "res-table-note", note_label(lang), markup(paste(texts, collapse = " ")))
  }
  htmltools::tagList(
    htmltools::tags$figure(
      class = paste("res-table res-copyable", paste0("res-style-", pub_style())),
      copy_button(if (is.null(settings$ui_lang)) lang else settings$ui_lang),
      # Al exportar, las tablas y las figuras van numeradas: en APA, el número
      # en su línea y el título en cursiva; en AMA y Chicago, «Tabla 1. Título».
      if (pub_style() == "apa" && !is.null(it$number)) htmltools::tags$div(class = "res-label", tr("export.table", lang, n = it$number)),
      if (pub_style() == "apa" && !is.null(it$title)) htmltools::tags$figcaption(markup(localize(it$title, lang))),
      if (pub_style() != "apa" && (!is.null(it$title) || !is.null(it$number)))
        htmltools::tags$figcaption(if (!is.null(it$number)) htmltools::tags$strong(paste0(tr("export.table", lang, n = it$number), ". ")),
                                   if (!is.null(it$title)) markup(localize(it$title, lang))),
      htmltools::tags$div(class = "res-table-scroll",
                          htmltools::tags$table(htmltools::tags$thead(header), htmltools::tags$tbody(body))),
      notes
    ),
    if (!is.null(it$report)) render_report(it$report, lang)
  )
}

# Consola ---------------------------------------------------------------------------

#' @export
print.comet_results <- function(x, ...) {
  s <- default_settings()
  plain <- function(t) gsub("[*^~]", "", t)
  for (it in x$items) {
    if (it$type == "table") {
      if (!is.null(it$title)) cat("\n", plain(localize(it$title)), "\n", sep = "")
      shown <- as.data.frame(lapply(it$columns, function(cl) format_res_col(cl, it$data, s)),
                             stringsAsFactors = FALSE)
      names(shown) <- vapply(it$columns, function(cl) plain(localize(cl$title)), "")
      print(shown, row.names = FALSE, right = TRUE)
      if (length(it$notes)) cat("Nota.", plain(paste(vapply(it$notes, localize, ""), collapse = " ")), "\n")
      if (!is.null(it$report)) cat(plain(localize(it$report$text)), sep = "\n")
    } else if (it$type == "code") {
      if (!is.null(it$title)) cat(plain(localize(it$title)), "\n")
      cat(localize(it$text), "\n", sep = "")
    } else if (it$type == "plot") {
      cat("[Gr\u00e1fico]", plain(localize(if (is.null(it$title)) "" else it$title)), "\n")
    } else if (it$type == "report") {
      cat(plain(localize(it$text)), sep = "\n")
    } else {
      cat(if (it$type == "heading") "\n## " else "", plain(localize(it$text)), "\n", sep = "")
    }
  }
  invisible(x)
}

# Etiquetas de ejes numéricos con coma decimal en español.
axis_labels <- function(lang = "es") {
  function(x) {
    out <- format(x, trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
    out <- sub("^-", "\u2212", out)
    if (decimal_mark() == ",") chartr(".", ",", out) else out
  }
}
