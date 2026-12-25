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
  main <- paste(readLines(file.path(inst, "app", "main.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  for (x in c("splash.html", "requestSingleInstanceLock", "open-file", "will-prevent-unload", "CometProject.saveAndTell()", "'Comillas.COMET'"))
    expect_true(grepl(x, main, fixed = TRUE), info = x)
  expect_true(all(file.exists(file.path(inst, c("splash.html", "splash.gif", "launch.R", "comet.ico", "comet-proyecto.ico", "favicon.svg")))))
  expect_true(any(grepl("AppUserModelID: \"Comillas.COMET\"", iss, fixed = TRUE)))
})

test_that("el programa instalado indica su carpeta y crea los PDF", {
  old <- Sys.getenv(c("COMET_DATA", "COMET_APP"), names = TRUE)
  on.exit(do.call(Sys.setenv, as.list(old)))
  Sys.setenv(COMET_DATA = tempdir(), COMET_APP = file.path(R.home("bin"), "R"))
  expect_equal(desktop_dir(), tempdir())
  expect_equal(pdf_browser(), Sys.getenv("COMET_APP"))
})
