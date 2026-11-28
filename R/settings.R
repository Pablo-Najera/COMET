# Ajustes de la sesión y formato de números ---------------------------------

#' Ajustes por defecto
#'
#' @return Lista con el idioma, los decimales para estadísticos y los
#'   decimales para valores p.
#' @export
default_settings <- function() {
  list(lang = "es", decimals = 2L, p_decimals = 3L)
}

#' Formatea números según el idioma y los decimales elegidos
#'
#' En español se usa la coma decimal. Los valores no finitos se muestran con
#' una raya.
#'
#' @param x Vector numérico.
#' @param digits Número de decimales.
#' @param lang Idioma.
#' @param leading_zero Si es `FALSE`, se elimina el cero inicial (estilo APA
#'   para valores que no pueden ser mayores que 1, como p o r).
#' @export
format_number <- function(x, digits = 2, lang = "es", leading_zero = TRUE) {
  x <- suppressWarnings(as.numeric(x))
  out <- formatC(x, format = "f", digits = digits, big.mark = "")
  if (!leading_zero) out <- sub("^(-?)0\\.", "\\1.", out)
  if (lang == "es") out <- chartr(".", ",", out)
  out <- sub("^-", "\u2212", out)
  out[is.na(x)] <- "\u2014"
  out[is.infinite(x) & x > 0] <- "\u221e"
  out[is.infinite(x) & x < 0] <- "\u2212\u221e"
  out
}

#' Formatea valores p al estilo APA
#'
#' Los valores por debajo del mínimo representable se muestran como
#' "< .001" (o "< ,001" en español).
#' @param p Valores p.
#' @param digits Número de decimales.
#' @param lang Idioma.
#' @export
format_p <- function(p, digits = 3, lang = "es") {
  limit <- 10^-digits
  out <- format_number(p, digits, lang, leading_zero = FALSE)
  small <- !is.na(p) & p < limit
  out[small] <- paste0("< ", format_number(limit, digits, lang, leading_zero = FALSE))
  out
}
