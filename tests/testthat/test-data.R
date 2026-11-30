measure_of <- function(ds, v) ds$vars[[v]]$measure

test_that("el conjunto de ejemplo se carga con medidas, etiquetas y perdidos", {
  ds <- example_dataset()
  expect_s3_class(ds, "comet_dataset")
  expect_equal(nrow(ds$data), 120)
  expect_equal(measure_of(ds, "id"), "id")
  expect_equal(measure_of(ds, "sexo"), "nominal")
  expect_equal(measure_of(ds, "satisfaccion"), "ordinal")
  expect_equal(ds$vars$item4$missing, "9")
  a <- analysis_data(ds)
  expect_equal(levels(a$sexo), c("Mujer", "Hombre"))
  expect_equal(levels(a$satisfaccion), c("Baja", "Media", "Alta"))
  expect_true(is.ordered(a$satisfaccion))
  expect_equal(sum(is.na(a$item4)), 2)          # los 9 pasan a NA
  expect_true(all(ds$data$item4[is.na(a$item4)] == 9))  # pero se conservan en los datos
})

test_that("CSV con punto y coma y coma decimal (Excel en espa\u00f1ol)", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("grupo;puntuacion", "A;3,5", "B;4,25", "A;"), f, useBytes = TRUE)
  ds <- read_data(f)
  expect_equal(ds$data$puntuacion, c(3.5, 4.25, NA))
  expect_equal(unname(vapply(ds$vars, `[[`, "", "measure")), c("nominal", "continuous"))
})

test_that("CSV en latin1 se lee correctamente", {
  f <- tempfile(fileext = ".csv")
  con <- file(f, open = "w", encoding = "latin1")
  writeLines(c("sexo,a\u00f1os", "Mujer,20", "Hombre,21"), con)
  close(con)
  ds <- read_data(f)
  expect_equal(names(ds$data), c("sexo", "a\u00f1os"))
})

test_that("SPSS conserva etiquetas de variable y de valores y los perdidos", {
  f <- tempfile(fileext = ".sav")
  d <- data.frame(
    sexo = haven::labelled_spss(c(1, 2, 9, 1), c(Mujer = 1, Hombre = 2, NC = 9), na_values = 9, label = "Sexo"),
    edad = c(20, 21, 22, 23)
  )
  haven::write_sav(d, f)
  ds <- read_data(f)
  expect_equal(ds$data$sexo, c(1, 2, 9, 1))
  expect_equal(ds$vars$sexo$label, "Sexo")
  expect_equal(ds$vars$sexo$missing, "9")
  expect_equal(measure_of(ds, "sexo"), "nominal")
  a <- analysis_data(ds)
  expect_equal(as.character(a$sexo), c("Mujer", "Hombre", NA, "Mujer"))
  expect_equal(levels(a$sexo), c("Mujer", "Hombre"))   # la etiqueta del perdido no es categoría
})

test_that("formatos no admitidos producen un error con clase", {
  f <- tempfile(fileext = ".pdf"); file.create(f)
  expect_error(read_data(f), class = "comet_bad_format")
})

test_that("set_measure no altera los datos y rechaza conversiones imposibles", {
  ds <- example_dataset()
  ds2 <- set_measure(ds, "edad", "ordinal")
  expect_true(is.ordered(analysis_data(ds2)$edad))
  expect_equal(ds2$data$edad, ds$data$edad)
  expect_error(set_measure(ds, "grupo", "continuous"), class = "comet_not_numeric")
  # Texto que en realidad son números: se convierte al pasar a continua.
  t <- comet_dataset(data.frame(x = c("1", "2,5", NA)))
  expect_equal(set_measure(t, "x", "continuous")$data$x, c(1, 2.5, NA))
})

test_that("edici\u00f3n de celdas, como en una hoja de c\u00e1lculo", {
  ds <- comet_dataset(data.frame(x = c(1, 2), g = c("a", "b")))
  ds <- set_cell(ds, 1, "x", "3,5")
  expect_equal(ds$data$x[1], 3.5)
  ds <- set_cell(ds, 2, "x", "")
  expect_true(is.na(ds$data$x[2]))
  expect_error(set_cell(ds, 1, "x", "hola"), class = "comet_not_numeric")
  ds <- set_cell(ds, 4, "g", "c")              # fila nueva: se añaden casos
  expect_equal(nrow(ds$data), 4)
  expect_equal(ds$data$g, c("a", "b", NA, "c"))
  n <- set_measure(ds, "x", "nominal")
  n <- set_cell(n, 1, "x", "otro")             # nominal numérica admite texto
  expect_equal(n$vars$x$type, "text")
})

test_that("variables: crear, renombrar, etiquetar y eliminar", {
  ds <- comet_dataset(data.frame(a = 1:3))
  ds <- add_variable(ds)
  expect_equal(names(ds$data), c("a", "V2"))
  ds <- add_variable(ds, "b", after = 0)
  expect_equal(names(ds$data), c("b", "a", "V2"))
  ds <- rename_variable(ds, "V2", "c")
  expect_equal(names(ds$vars), c("b", "a", "c"))
  expect_error(rename_variable(ds, "c", "a"), class = "comet_bad_name")
  expect_error(rename_variable(ds, "c", " "), class = "comet_bad_name")
  ds <- set_variable_info(ds, "a", label = "Edad",
                          values = data.frame(value = c("3", "1"), label = c("Tres", "")), missing = c("2"))
  expect_equal(ds$vars$a$values$label, c("Tres", "1"))
  expect_error(set_variable_info(ds, "a", missing = "x"), class = "comet_not_numeric")
  a <- analysis_data(set_measure(ds, "a", "ordinal"))
  expect_equal(levels(a$a), c("Tres", "1"))
  expect_equal(as.character(a$a), c("1", NA, "Tres"))
  ds <- remove_variables(ds, "b")
  expect_equal(names(ds$data), c("a", "c"))
})

test_that("casos: insertar y eliminar", {
  ds <- comet_dataset(data.frame(a = 1:3))
  ds <- insert_rows(ds, 2)
  expect_equal(ds$data$a, c(1, NA, 2, 3))
  ds <- remove_rows(ds, c(1, 2))
  expect_equal(ds$data$a, c(2, 3))
  ds <- add_rows(ds, 2)
  expect_equal(nrow(ds$data), 4)
})

test_that("una hoja vac\u00eda admite crear variables y casos", {
  ds <- comet_dataset(data.frame(), "vacia")
  expect_equal(ncol(ds$data), 0)
  ds <- add_variable(ds)
  ds <- set_cell(ds, 2, "V1", "7")
  expect_equal(ds$data$V1, c(NA, 7))
})
