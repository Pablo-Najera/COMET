test_that("el conjunto de ejemplo se carga con las medidas esperadas", {
  ds <- example_dataset()
  expect_s3_class(ds, "comet_dataset")
  expect_equal(nrow(ds$data), 120)
  m <- stats::setNames(ds$variables$measure, ds$variables$name)
  expect_equal(unname(m[c("id", "grupo", "edad")]), c("id", "nominal", "continuous"))
  expect_true(is.factor(ds$data$grupo))
})

test_that("CSV con punto y coma y coma decimal (Excel en español)", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("grupo;puntuacion", "A;3,5", "B;4,25", "A;"), f, useBytes = TRUE)
  ds <- read_data(f)
  expect_equal(ds$data$puntuacion, c(3.5, 4.25, NA))
  expect_equal(ds$variables$measure, c("nominal", "continuous"))
})

test_that("CSV en latin1 se lee correctamente", {
  f <- tempfile(fileext = ".csv")
  con <- file(f, open = "w", encoding = "latin1")
  writeLines(c("sexo,años", "Mujer,20", "Hombre,21"), con)
  close(con)
  ds <- read_data(f)
  expect_equal(names(ds$data), c("sexo", "años"))
})

test_that("Excel y SPSS conservan valores y etiquetas", {
  skip_if_not_installed("haven")
  f <- tempfile(fileext = ".sav")
  d <- data.frame(
    sexo = haven::labelled(c(1, 2, 1), c(Mujer = 1, Hombre = 2), label = "Sexo"),
    edad = c(20, 21, 22)
  )
  haven::write_sav(d, f)
  ds <- read_data(f)
  expect_equal(as.character(ds$data$sexo), c("Mujer", "Hombre", "Mujer"))
  expect_equal(ds$variables$label[1], "Sexo")
  expect_equal(ds$variables$measure, c("nominal", "continuous"))
})

test_that("formatos no admitidos producen un error con clase", {
  f <- tempfile(fileext = ".pdf"); file.create(f)
  expect_error(read_data(f), class = "comet_bad_format")
})

test_that("set_measure convierte y rechaza conversiones imposibles", {
  ds <- example_dataset()
  ds2 <- set_measure(ds, "edad", "ordinal")
  expect_true(is.ordered(ds2$data$edad))
  ds3 <- set_measure(ds2, "edad", "continuous")
  expect_equal(ds3$data$edad, ds$data$edad)
  expect_error(set_measure(ds, "grupo", "continuous"), class = "comet_not_numeric")
})
