# Validación: ejecuta COMET con los datos y los análisis comunes y guarda todas
# las tablas en un JSON. Uso: Rscript dev-docs/validacion/comet.R salida.json
suppressMessages(library(comet))
out <- commandArgs(TRUE)[1]
options(comet.background = FALSE)
d <- utils::read.csv(Sys.getenv("DATOS", "dev-docs/validacion/datos/validacion.csv"))
source("tests/testthat/validacion/casos.R", encoding = "UTF-8")
ds <- preparar(d)
st <- utils::modifyList(default_settings(), list(decimals = 10, p_decimals = 10))
tabla <- function(x) {
  n <- max(lengths(x))
  x <- lapply(as.list(x), function(v) if (is.list(v)) vapply(v, function(w) paste(format(w, digits = 15, trim = TRUE), collapse = "; "), "") else v)
  as.data.frame(x[lengths(x) == n], check.names = FALSE, stringsAsFactors = FALSE)
}
res <- list()
for (n in names(casos)) {
  k <- casos[[n]]
  sobra <- setdiff(names(k$o), names(default_options(k$id)))
  if (length(sobra)) cat(n, ": opciones que no existen:", sobra, "\n")
  r <- tryCatch(suppressWarnings(run_analysis(k$id, ds, k$o, settings = st)), error = function(e) e)
  if (inherits(r, "error")) { cat(n, ": ERROR", conditionMessage(r), "\n"); next }
  t <- Filter(function(i) identical(i$type, "table"), r$items)
  otros <- Filter(function(i) i$type %in% c("note", "message", "warning", "error"), r$items)
  cat(n, ":", length(t), "tablas", if (length(otros)) paste("|", paste(vapply(otros, function(i) paste(i$type, substr(paste(unlist(i[setdiff(names(i), "type")]), collapse = " "), 1, 160)), ""), collapse = " // ")), "\n")
  res[[n]] <- list(analisis = k$id, opciones = k$o, tablas = lapply(t, function(i) list(titulo = i$title, datos = tabla(i$data), valores = if (is.list(attr(i$data, "values"))) tabla(attr(i$data, "values")), nota = i$note)), notas = lapply(otros, function(i) as.character(unlist(i[setdiff(names(i), "type")]))))
}
jsonlite::write_json(list(programa = "COMET", version = as.character(utils::packageVersion("comet")), R = R.version.string, casos = res), out, auto_unbox = TRUE, digits = 15, na = "null", null = "null", dataframe = "rows")
