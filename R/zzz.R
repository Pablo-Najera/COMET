# Análisis del módulo base. Para añadir uno nuevo: crear su archivo
# R/analysis_<nombre>.R con una función que devuelva comet_analysis() e
# incluirla en esta lista.
builtin_analyses <- function() {
  list(
    analysis_descriptives()
  )
}

.onLoad <- function(libname, pkgname) {
  for (a in builtin_analyses()) register_analysis(a)
}
