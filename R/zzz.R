# Análisis del módulo base: los definidos en R/catalog.R.
builtin_analyses <- function() catalog()

.onLoad <- function(libname, pkgname) {
  for (a in builtin_analyses()) register_analysis(a)
  register_comet_fonts()
}

#' @importFrom ggplot2 .data
#' @useDynLib comet, .registration = TRUE
NULL

# Variables calculadas por ggplot2 (after_stat).
utils::globalVariables(c("density", "count"))
