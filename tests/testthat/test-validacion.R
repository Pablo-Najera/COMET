# Validación externa: los resultados de COMET con los datos de
# tests/testthat/validacion/datos.csv coinciden con los de jamovi (jmv 2.8.0) y
# JASP (0.96.0). Cómo se obtuvieron las referencias: dev-docs/validacion/README.md.
numeros_de <- function(x) {
  if (is.list(x)) x <- unlist(x)
  if (is.numeric(x)) return(as.numeric(x))
  s <- gsub("\u2212", "-", as.character(x), fixed = TRUE)
  as.numeric(regmatches(s, gregexpr("(?<![0-9A-Za-z_.])-?[0-9]*\\.?[0-9]+(e[+-]?[0-9]+)?", s, perl = TRUE))[[1]])
}

test_that("los resultados coinciden con los de jamovi y JASP", {
  skip_on_cran()
  dir <- test_path("validacion")
  ref <- utils::read.csv(file.path(dir, "referencias.csv"), encoding = "UTF-8", stringsAsFactors = FALSE)
  e <- new.env()
  source(file.path(dir, "casos.R"), local = e, encoding = "UTF-8")
  ds <- e$preparar(utils::read.csv(file.path(dir, "datos.csv")))
  st <- utils::modifyList(default_settings(), list(decimals = 10, p_decimals = 10))
  for (caso in unique(ref$caso)) {
    k <- e$casos[[caso]]
    # Las referencias se obtuvieron con *d* de Cohen (la opción por defecto hasta la 0.2.6).
    if (startsWith(k$id, "ttest")) k$o <- utils::modifyList(list(es_d = TRUE, es_g = FALSE), k$o)
    r <- suppressWarnings(run_analysis(k$id, ds, k$o, settings = st))
    tablas <- Filter(function(i) identical(i$type, "table"), r$items)
    titulos <- enc2utf8(vapply(tablas, function(i) as.character(i$title), ""))
    q <- ref[ref$caso == caso, ]
    obtenido <- vapply(seq_len(nrow(q)), function(i) {
      d <- tablas[[match(enc2utf8(q$tabla[i]), titulos)]]$data
      if (q$parte[i] == "valores") d <- attr(d, "values")
      abs(numeros_de(d[[q$columna[i]]][q$fila[i]])[q$numero[i]])
    }, 0)
    mal <- which(!(abs(obtenido - q$valor) <= 1e-4 * q$valor + 1e-9))
    expect(length(mal) == 0, paste0(caso, ": ", paste(utils::head(sprintf("%s/%s[%d] = %.8g (%s, %s: %.8g)", q$tabla[mal], q$columna[mal],
      q$fila[mal], obtenido[mal], q$programa[mal], q$celda_ref[mal], q$valor[mal]), 5), collapse = "; ")))
  }
})
