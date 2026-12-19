# Barrido de opciones del Análisis factorial (con lavaan, en la integración
# continua): cada casilla cambiada y cada valor de cada elección, en varios
# modelos; ninguno debe dar un error de R ni un error inesperado.

test_that("barrido de opciones del An\u00e1lisis factorial sin errores", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("semTools")
  skip_on_cran()
  old <- options(comet.debug = TRUE); on.exit(options(old), add = TRUE)
  base <- example_dataset()
  d <- analysis_data(base)
  ds <- comet_dataset(d[setdiff(names(d), "id")], "sweep")
  items <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  fs <- list(list(name = "A", items = paste0("apo", 1:4)), list(name = "P", items = paste0("pro", 1:4)),
             list(name = "E", items = paste0("evi", 1:4)))
  bases <- list(
    efa = list(items = items, model = "efa", n_factors = 3),
    cfa = list(items = items, model = "cfa", factors = fs),
    bif_efa = list(items = items, model = "efa", n_factors = 3, structure = "bifactor"),
    bif_cfa = list(items = items, model = "cfa", factors = fs, structure = "bifactor"),
    hi_cfa = list(items = items, model = "cfa", factors = fs, structure = "higher"),
    inv = list(items = items, model = "cfa", factors = fs, inv_type = "groups", inv_group = "grupo")
  )
  a <- get_analysis("factor")
  fl <- flatten_options(a$options)
  def <- default_options(a)
  # Errores esperables por la configuración (no son fallos del programa).
  expected <- "WLSM y WLSMV|target|define los factores|Define the factors|lavaan no pudo|could not fit|necesita|needs|ocasiones|occasions|tres factores|three|No se pudo estimar"
  problems <- character(0)
  for (b in names(bases)) {
    vs <- list(defaults = bases[[b]])
    for (o in fl) {
      if (o$type == "checkbox") vs[[paste0(o$id, "=", !isTRUE(def[[o$id]]))]] <- utils::modifyList(bases[[b]], stats::setNames(list(!isTRUE(def[[o$id]])), o$id))
      if (o$type == "choice" && !o$id %in% c("model", "structure", "inv_type"))
        for (ch in setdiff(names(o$choices), def[[o$id]])) vs[[paste0(o$id, "=", ch)]] <- utils::modifyList(bases[[b]], stats::setNames(list(ch), o$id))
    }
    for (v in names(vs)) {
      r <- tryCatch(suppressWarnings(run_analysis("factor", ds, vs[[v]])), error = function(e) e)
      if (inherits(r, "error")) { problems <- c(problems, paste(b, v, "R:", conditionMessage(r))); next }
      for (it in r$items) if (identical(it$type, "error") && !grepl(expected, it$text))
        problems <- c(problems, paste(b, v, ":", substr(it$text, 1, 150)))
    }
  }
  expect_true(length(problems) == 0, info = paste(problems, collapse = "\n"))
})
