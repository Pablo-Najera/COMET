# Ajustes de la sesión y formato de números ---------------------------------

#' Ajustes por defecto
#'
#' @return Lista con el idioma del programa (`lang`), el de los resultados
#'   (`results_lang`), el separador decimal (`decimal`, punto por defecto,
#'   como en APA), los decimales para estadísticos y para valores p y la
#'   letra del programa (`ui_font`). La de los resultados y gráficos es la
#'   del estilo de los gráficos. El zoom de la interfaz lo guarda el
#'   navegador.
#' @export
default_settings <- function() {
  list(lang = "es", results_lang = "es", decimal = ".", decimals = 2L, p_decimals = 3L, ui_font = "plex", ui_theme = "light",
       pub_style = "apa")
}

# Ajustes con los que se calculan y muestran los resultados: idioma de los
# resultados (el del programa queda en ui_lang).
results_settings <- function(s) {
  s <- utils::modifyList(default_settings(), s)
  utils::modifyList(s, list(lang = if (is.null(s$results_lang)) s$lang else s$results_lang, ui_lang = s$lang))
}

# Formato de publicación en uso: "apa" (por defecto), "ama" o "chicago" (lo
# fijan run_analysis, render_results y las exportaciones). Cambia los números
# (cero inicial; *P* en AMA), las tablas, las figuras y las referencias
# (R/pub_style.R).
pub_style <- function() {
  s <- getOption("comet.style", "apa")
  if (isTRUE(s %in% c("ama", "chicago"))) s else "apa"
}
with_style <- function(settings) options(comet.decimal = if (is.null(settings$decimal)) "." else settings$decimal,
                                         comet.style = settings$pub_style %||% "apa")

# Separador decimal en uso (lo fijan run_analysis y render_results).
decimal_mark <- function() {
  d <- getOption("comet.decimal", ".")
  if (identical(d, ",")) "," else "."
}

#' Formatea números con los decimales elegidos
#'
#' El separador decimal es el de los ajustes (punto por defecto; véase
#' `default_settings()`). Los valores no finitos se muestran con una raya.
#'
#' @param x Vector numérico.
#' @param digits Número de decimales.
#' @param lang Idioma.
#' @param leading_zero Si es `FALSE`, se elimina el cero inicial (estilo APA
#'   y Chicago para valores que no pueden ser mayores que 1, como p o r). Con
#'   el formato AMA, el cero se mantiene salvo en los valores *P* (ver
#'   [format_p()]).
#' @param p Si es un valor *p* (sin cero inicial en APA y en AMA).
#' @export
format_number <- function(x, digits = 2, lang = "es", leading_zero = TRUE, p = FALSE) {
  # AMA quita el cero solo en las probabilidades (P, α, potencia); APA y Chicago,
  # en todo lo que no puede pasar de 1 (p, r, R²...).
  if (!leading_zero && !p && pub_style() == "ama") leading_zero <- TRUE
  x <- suppressWarnings(as.numeric(x))
  out <- formatC(x, format = "f", digits = digits, big.mark = "")
  if (!leading_zero) out <- sub("^(-?)0\\.", "\\1.", out)
  if (decimal_mark() == ",") out <- chartr(".", ",", out)
  out <- sub("^-", "\u2212", out)
  out[is.na(x)] <- "\u2014"
  out[is.infinite(x) & x > 0] <- "\u221e"
  out[is.infinite(x) & x < 0] <- "\u2212\u221e"
  out
}

# Nivel de confianza para los títulos y notas: sin decimales si es entero (95), con uno si no (99.9).
level_text <- function(level, lang = "es") format_number(level, if (level %% 1 == 0) 0 else 1, lang)
# Textos con valores escritos a mano (con punto): con la coma decimal en los ajustes, la usan.
# Con `p = FALSE`, no son probabilidades y en AMA llevan el cero inicial.
dec_text <- function(x, p = FALSE) {
  if (!p && pub_style() == "ama") x <- gsub("(?<![0-9A-Za-z)])\\.(?=[0-9])", "0.", x, perl = TRUE)
  if (decimal_mark() == ",") gsub("(?<![A-Za-z)])\\.(?=[0-9])", ",", x, perl = TRUE) else x
}
# Nota de los asteriscos, con el separador decimal y el estilo de los ajustes.
stars_note <- function(lang = "es") {
  p <- function(x, d) format_number(x, d, lang, leading_zero = FALSE, p = TRUE)
  sprintf("\\* *p* < %s. \\*\\* *p* < %s. \\*\\*\\* *p* < %s.", p(.05, 2), p(.01, 2), p(.001, 3))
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
  out <- format_number(p, digits, lang, leading_zero = FALSE, p = TRUE)
  small <- !is.na(p) & p < limit
  out[small] <- paste0("< ", format_number(limit, digits, lang, leading_zero = FALSE, p = TRUE))
  out
}

# Intervalo de confianza "[a, b]" con punto decimal o "[a; b]" con coma
# decimal (para no confundir los separadores).
# Separador de una lista de números (IC, grados de libertad): con coma decimal,
# punto y coma.
list_sep <- function() if (decimal_mark() == ",") "; " else ", "

format_ci <- function(lo, hi, digits, lang = "es", leading_zero = TRUE) {
  sep <- list_sep()
  paste0("[", format_number(lo, digits, lang, leading_zero), sep, format_number(hi, digits, lang, leading_zero), "]")
}

# Valor con su IC entre corchetes; sin IC si no se dan los límites.
format_est_ci <- function(v, lo = NA, hi = NA, digits, lang = "es", leading_zero = TRUE) {
  out <- format_number(v, digits, lang, leading_zero)
  has <- !is.na(lo) & !is.na(hi)
  out[has] <- paste(out[has], format_ci(lo[has], hi[has], digits, lang, leading_zero))
  out[is.na(v)] <- "\u2014"
  out
}
