# Objetos de resultados -------------------------------------------------------
#
# Los análisis no producen HTML directamente: devuelven una lista ordenada de
# elementos (títulos, tablas, notas...). El formato de los números se aplica
# al mostrarlos, de modo que cambiar los decimales no obliga a recalcular y
# el mismo resultado puede exportarse a otros formatos más adelante.

#' Contenedor de resultados
#' @param ... Elementos creados con `heading()`, `result_table()`, `note()`
#'   o `error_message()`.
#' @export
results <- function(...) {
  items <- Filter(Negate(is.null), list(...))
  structure(list(items = items), class = "comet_results")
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

#' Columna de una tabla de resultados
#'
#' @param name Nombre de la columna en el data.frame.
#' @param title Encabezado que se muestra.
#' @param format "text", "integer", "number" (con los decimales elegidos),
#'   "p" (valor p, estilo APA) o "number_nolead" (sin cero inicial, para
#'   valores acotados por 1 como r).
#' @export
res_col <- function(name, title = name, format = "number") {
  stopifnot(format %in% c("text", "integer", "number", "p", "number_nolead"))
  list(name = name, title = title, format = format)
}

#' Tabla de resultados
#'
#' @param data data.frame con los valores sin formatear.
#' @param columns Lista de columnas creadas con [res_col()]. Las columnas de
#'   `data` que no aparezcan aquí no se muestran.
#' @param title Título de la tabla.
#' @param notes Notas al pie (vector de textos).
#' @export
result_table <- function(data, columns, title = NULL, notes = NULL) {
  stopifnot(is.data.frame(data))
  missing <- setdiff(vapply(columns, `[[`, "", "name"), names(data))
  if (length(missing)) stop("Columnas inexistentes: ", paste(missing, collapse = ", "))
  structure(list(type = "table", data = data, columns = columns, title = title, notes = notes),
            class = "comet_item")
}

format_column <- function(x, format, settings) {
  lang <- settings$lang
  switch(format,
    text = ifelse(is.na(x), "\u2014", as.character(x)),
    integer = format_number(x, 0, lang),
    number = format_number(x, settings$decimals, lang),
    number_nolead = format_number(x, settings$decimals, lang, leading_zero = FALSE),
    p = format_p(x, settings$p_decimals, lang)
  )
}

#' Convierte los resultados en HTML
#' @param res Objeto creado con [results()].
#' @param settings Ajustes (idioma y decimales).
#' @export
render_results <- function(res, settings = default_settings()) {
  lang <- settings$lang
  items <- lapply(res$items, function(it) {
    switch(it$type,
      heading = htmltools::tags$h3(class = "res-heading", localize(it$text, lang)),
      note = htmltools::tags$p(class = "res-note", localize(it$text, lang)),
      error = htmltools::tags$div(class = "res-error", role = "alert", localize(it$text, lang)),
      table = render_table(it, settings)
    )
  })
  htmltools::tagList(items)
}

render_table <- function(it, settings) {
  lang <- settings$lang
  cols <- it$columns
  header <- htmltools::tags$tr(lapply(cols, function(cl) {
    htmltools::tags$th(class = if (cl$format == "text") "txt" else "num", localize(cl$title, lang))
  }))
  formatted <- lapply(cols, function(cl) format_column(it$data[[cl$name]], cl$format, settings))
  body <- lapply(seq_len(nrow(it$data)), function(i) {
    htmltools::tags$tr(lapply(seq_along(cols), function(j) {
      htmltools::tags$td(class = if (cols[[j]]$format == "text") "txt" else "num", formatted[[j]][i])
    }))
  })
  notes <- if (length(it$notes)) {
    htmltools::tags$tfoot(htmltools::tags$tr(htmltools::tags$td(
      colspan = length(cols),
      lapply(it$notes, function(n) htmltools::tags$div(class = "res-table-note", localize(n, lang)))
    )))
  }
  htmltools::tags$figure(
    class = "res-table",
    if (!is.null(it$title)) htmltools::tags$figcaption(localize(it$title, lang)),
    htmltools::tags$table(htmltools::tags$thead(header), htmltools::tags$tbody(body), notes)
  )
}

#' @export
print.comet_results <- function(x, ...) {
  for (it in x$items) {
    if (it$type == "table") {
      if (!is.null(it$title)) cat("\n", localize(it$title), "\n", sep = "")
      shown <- it$data[vapply(it$columns, `[[`, "", "name")]
      names(shown) <- vapply(it$columns, function(cl) localize(cl$title), "")
      print(shown, row.names = FALSE, digits = 4)
      for (n in it$notes) cat("Nota:", localize(n), "\n")
    } else {
      cat(if (it$type == "heading") "\n## " else "", localize(it$text), "\n", sep = "")
    }
  }
  invisible(x)
}
