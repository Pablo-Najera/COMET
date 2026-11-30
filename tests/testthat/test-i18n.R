flatten_keys <- function(x, prefix = "") {
  unlist(lapply(names(x), function(n) {
    key <- if (nzchar(prefix)) paste0(prefix, ".", n) else n
    if (is.list(x[[n]])) flatten_keys(x[[n]], key) else key
  }))
}

test_that("todos los idiomas tienen las mismas claves", {
  dict <- comet:::translations()
  es <- sort(flatten_keys(dict$es))
  for (l in setdiff(comet_languages(), "es")) {
    expect_identical(sort(flatten_keys(dict[[l]])), es, info = l)
  }
})

test_that("tr traduce, sustituye marcadores y recurre a la clave si no existe", {
  expect_equal(tr("tabs.data", "es"), "Datos")
  expect_equal(tr("tabs.data", "en"), "Data")
  expect_equal(tr("data.cases", "es", n = 5), "5 casos")
  expect_equal(tr("no.existe", "en"), "no.existe")
})

test_that("localize acepta listas por idioma, claves y texto libre", {
  expect_equal(localize(list(es = "Media", en = "Mean"), "en"), "Mean")
  expect_equal(localize("tabs.analyses", "es"), "An\u00e1lisis")
  expect_equal(localize("edad", "en"), "edad")
})
