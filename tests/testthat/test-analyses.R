test_that("el registro contiene los an\u00e1lisis b\u00e1sicos", {
  ids <- vapply(list_analyses(), `[[`, "", "id")
  expect_true("descriptives" %in% ids)
})

test_that("resolve_options completa valores y limpia variables no v\u00e1lidas", {
  ds <- example_dataset()
  a <- get_analysis("descriptives")
  o <- comet:::resolve_options(a, list(vars = c("edad", "id", "no_existe"), mean = "x"), ds)
  expect_equal(o$vars, "edad")          # id es identificador; no_existe no existe
  expect_false(o$mean)                  # valor no lógico -> FALSE
  expect_true(o$sd)                     # valor por defecto
})

test_that("sin variables obligatorias se pide completarlas", {
  r <- run_analysis("descriptives", example_dataset())
  expect_equal(r$items[[1]]$type, "note")
})

test_that("los errores de un an\u00e1lisis se muestran como resultado, no rompen la app", {
  register_analysis(comet_analysis(
    "test_error", list(es = "Prueba", en = "Test"), "descriptives",
    options = list(), run = function(data, options, ctx) stop("fallo"), extension = "test"
  ))
  r <- run_analysis("test_error", example_dataset())
  expect_equal(r$items[[1]]$type, "error")
  rm("test_error", envir = comet:::.registry)
})

test_that("la sintaxis de R reproduce el resultado", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = "edad", skew = TRUE, plot_hist = FALSE))
  code <- analysis_syntax("descriptives", r$options, "ds")
  r2 <- eval(parse(text = code))
  expect_equal(r2$items, r$items)
})

test_that("formato de n\u00fameros: punto decimal por defecto y coma opcional", {
  expect_equal(format_number(1234.567, 2, "es"), "1234.57")
  old <- options(comet.decimal = ",")
  expect_equal(format_number(1234.567, 2, "en"), "1234,57")
  expect_equal(format_ci(0.1, 0.25, 2), "[0,10; 0,25]")
  options(old)
  expect_equal(format_ci(0.1, 0.25, 2), "[0.10, 0.25]")
  expect_equal(format_number(-0.5, 2, "en"), "\u22120.50")
  expect_equal(format_p(c(0.0001, 0.042), 3, "en"), c("< .001", ".042"))
  expect_equal(format_number(NA, 2), "\u2014")
})

test_that("idioma de los resultados y separador decimal en los ajustes", {
  s <- results_settings(utils::modifyList(default_settings(), list(lang = "es", results_lang = "en", decimal = ",")))
  expect_equal(s$lang, "en")
  expect_equal(s$ui_lang, "es")
  r <- run_analysis("ttest_one", example_dataset(), list(vars = "edad", mu = 20), lang = s$lang, settings = s)
  html <- as.character(render_results(r, s))
  expect_match(html, "One-sample t-test", fixed = TRUE)
  expect_match(html, "Copiar", fixed = TRUE)
  expect_match(html, "\\d,\\d{2}")
})

test_that("los resultados se convierten en HTML", {
  r <- run_analysis("descriptives", example_dataset(), list(vars = "edad"), lang = "en")
  html <- as.character(render_results(r, utils::modifyList(default_settings(), list(lang = "en"))))
  expect_match(html, "<table>")
  expect_match(html, "Mean")
})
