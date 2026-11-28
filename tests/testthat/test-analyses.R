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
    options = list(), run = function(data, options, ctx) stop("fallo"), module = "test"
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

test_that("formato de n\u00fameros en espa\u00f1ol y en ingl\u00e9s", {
  expect_equal(format_number(1234.567, 2, "es"), "1234,57")
  expect_equal(format_number(-0.5, 2, "en"), "\u22120.50")
  expect_equal(format_p(c(0.0001, 0.042), 3, "en"), c("< .001", ".042"))
  expect_equal(format_number(NA, 2), "\u2014")
})

test_that("los resultados se convierten en HTML", {
  r <- run_analysis("descriptives", example_dataset(), list(vars = "edad"), lang = "en")
  html <- as.character(render_results(r, utils::modifyList(default_settings(), list(lang = "en"))))
  expect_match(html, "<table>")
  expect_match(html, "Mean")
})
