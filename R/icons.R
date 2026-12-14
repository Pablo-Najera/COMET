# Iconos de la interfaz ------------------------------------------------------
#
# Iconos SVG en línea, guardados en inst/app/icons/. La mayoría son de
# Phosphor (estilo duotone, licencia MIT); boxplots, regression, irt-curve, sem y
# cdm-bars están dibujados para COMET con el mismo trazo. Toman el color del
# texto (currentColor), así que se colorean desde comet.css.

icon_cache <- new.env(parent = emptyenv())

# Código SVG de un icono (NULL si no existe).
icon_svg <- function(name) {
  if (!is.null(icon_cache[[name]])) return(icon_cache[[name]])
  f <- system.file("app", "icons", paste0(name, ".svg"), package = "comet")
  if (!nzchar(f)) return(NULL)
  svg <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "")
  svg <- sub("<svg ", "<svg aria-hidden=\"true\" focusable=\"false\" ", svg, fixed = TRUE)
  assign(name, svg, envir = icon_cache)
  svg
}

# Icono como etiqueta HTML. Si no existe, uno genérico.
cm_icon <- function(name, class = NULL) {
  svg <- icon_svg(name)
  if (is.null(svg)) svg <- icon_svg("puzzle-piece")
  htmltools::tags$span(class = paste(c("cm-ico", class), collapse = " "), htmltools::HTML(svg))
}
