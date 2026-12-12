# Letras de COMET -------------------------------------------------------------
#
# Las letras incluidas (inst/app/www/vendor/fonts, licencia SIL OFL 1.1) sirven
# para la interfaz (comet.css) y, registradas en systemfonts, para los
# gráficos que dibuja ragg. La letra del programa (`ui_font`) es solo de la
# interfaz; la de los resultados y gráficos es el elemento `font` del estilo
# de los gráficos (R/plot_style.R).

# Letras del programa (las aplica comet.js).
ui_font_choices <- function() {
  L <- function(es, en) list(es = es, en = en)
  list(plex = L("IBM Plex Sans (predeterminada)", "IBM Plex Sans (default)"),
       atkinson = L("Atkinson Hyperlegible (muy legible)", "Atkinson Hyperlegible (highly legible)"),
       source = "Source Sans 3",
       system = L("La del sistema", "System font"))
}

# Letras incluidas que pueden usar los gráficos.
bundled_fonts <- function() {
  c(plex = "IBM Plex Sans", sourceserif = "Source Serif 4")
}

# Registra las letras incluidas para ragg (al cargar el paquete).
register_comet_fonts <- function() {
  dir <- system.file("app", "www", "vendor", "fonts", package = "comet")
  f <- function(x) file.path(dir, x)
  ok <- nzchar(dir) && tryCatch({
    systemfonts::register_font("IBM Plex Sans", plain = f("IBMPlexSans-Regular.ttf"), bold = f("IBMPlexSans-Bold.ttf"),
                               italic = f("IBMPlexSans-Italic.ttf"), bolditalic = f("IBMPlexSans-BoldItalic.ttf"))
    systemfonts::register_font("Source Serif 4", plain = f("SourceSerif4-Regular.ttf"), bold = f("SourceSerif4-Bold.ttf"),
                               italic = f("SourceSerif4-Italic.ttf"), bolditalic = f("SourceSerif4-BoldItalic.ttf"))
    TRUE
  }, error = function(e) FALSE)
  options(comet.fonts_registered = ok)
  invisible(ok)
}

# Familia que reciben ggplot2 y el dispositivo gráfico para una letra del
# estilo. Si las letras incluidas no están registradas (o no se dibuja con
# ragg), su equivalente genérica.
plot_family <- function(font) {
  b <- bundled_fonts()
  if (!font %in% names(b)) return(font)
  if (isTRUE(getOption("comet.fonts_registered")) && requireNamespace("ragg", quietly = TRUE)) return(b[[font]])
  if (font == "sourceserif") "serif" else "sans"
}
