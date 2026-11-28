# Análisis del módulo base: los definidos en R/catalog.R.
builtin_analyses <- function() catalog()

.onLoad <- function(libname, pkgname) {
  for (a in builtin_analyses()) register_analysis(a)
}
