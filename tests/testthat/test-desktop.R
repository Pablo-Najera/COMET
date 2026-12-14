# Programa de escritorio (R/desktop.R): proyectos abiertos con doble clic.

test_that("el proyecto del arranque se entrega una sola vez", {
  desktop_state$project <- "a.comet"
  expect_equal(desktop_take_project(), "a.comet")
  expect_null(desktop_take_project())
})

test_that("archivo de avisos: se lee la ruta (UTF-8 con BOM) y se vac\u00eda", {
  f <- tempfile(fileext = ".txt")
  old <- desktop_state$inbox
  on.exit(desktop_state$inbox <- old)
  desktop_state$inbox <- f
  expect_null(desktop_inbox_read())
  ruta <- "C:\\Users\\Ana\\Documents\\Estudio a\u00f1o 2.comet"
  con <- file(f, "wb")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(ruta)), charToRaw("\r\n")), con)
  close(con)
  expect_equal(enc2utf8(desktop_inbox_read()), enc2utf8(ruta))
  expect_false(file.exists(f))
  expect_null(desktop_inbox_read())
})

test_that("el instalador incluye la pantalla de carga y asocia los proyectos .comet", {
  inst <- testthat::test_path("..", "..", "installer")
  skip_if_not(dir.exists(inst), "Sin la carpeta installer (paquete instalado)")
  iss <- readLines(file.path(inst, "comet.iss"), warn = FALSE, encoding = "UTF-8")
  expect_true(any(grepl("Software\\Classes\\.comet", iss, fixed = TRUE)))
  expect_true(any(grepl("%1", iss, fixed = TRUE)))
  vbs <- readLines(file.path(inst, "COMET.vbs"), warn = FALSE)
  expect_true(any(grepl("splash.html", vbs, fixed = TRUE)))
  expect_true(any(grepl("AppActivate", vbs, fixed = TRUE)))
  expect_true(all(file.exists(file.path(inst, c("splash.html", "splash.gif", "comet.ico", "comet-proyecto.ico", "favicon.svg", "ventana.cs")))))
  expect_true(any(grepl("AppUserModelID: \"Comillas.COMET\"", iss, fixed = TRUE)))
})
