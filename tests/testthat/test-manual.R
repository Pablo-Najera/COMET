test_that("el \u00edndice del manual apunta a cap\u00edtulos y an\u00e1lisis que existen", {
  idx <- manual_index()
  expect_gt(length(idx), 3)
  ids <- vapply(idx, `[[`, "", "id")
  expect_false(anyDuplicated(ids) > 0)
  for (ch in idx) {
    expect_true(file.exists(file.path(manual_dir(), ch$file)), info = ch$id)
    for (a in ch$analyses) expect_equal(get_analysis(a)$status, "available", info = a)
  }
  expect_equal(manual_chapter_of("ttest_ind"), "pruebas-t")
  expect_null(manual_chapter_of("no_existe"))
})

test_that("toda opci\u00f3n de los an\u00e1lisis del manual tiene descripci\u00f3n (y no sobran descripciones)", {
  texts <- manual_option_texts()
  for (ch in manual_index()) for (a in ch$analyses) {
    expect_false(is.null(texts[[a]]), info = a)
    for (r in manual_option_rows(a)) expect_true(nzchar(manual_option_text(texts, a, r$option)), info = paste(a, r$id))
  }
  # Descripciones de opciones que ya no existen en ningún análisis del archivo.
  for (f in list.files(file.path(manual_dir(), "opciones"), full.names = TRUE)) {
    y <- yaml::read_yaml(f)
    all_ids <- unique(unlist(lapply(unlist(y$analyses), function(a) vapply(manual_option_rows(a), `[[`, "", "id"))))
    expect_equal(setdiff(c(names(y$options), unlist(lapply(y$overrides, names))), all_ids), character(0), info = basename(f))
  }
})

test_that("los cap\u00edtulos se convierten en HTML, con sus tablas de opciones y resultados reales", {
  for (ch in manual_index()) {
    h <- manual_chapter_html(ch$id)
    expect_false(grepl("cm-man-error", h, fixed = TRUE), info = ch$id)
    expect_false(grepl("<!-- comet:", h, fixed = TRUE), info = ch$id)
    expect_match(h, "<h1", fixed = TRUE)
    # Las imágenes que cita existen.
    for (src in regmatches(h, gregexpr("comet-manual/img/[^\"]+", h))[[1]])
      expect_true(file.exists(system.file("manual", sub("^comet-manual/", "", src), package = "comet")), info = src)
  }
  h <- manual_chapter_html("pruebas-t")
  expect_match(h, "class=\"cm-man-options\"", fixed = TRUE)
  expect_match(h, "Diferencias nulas en Wilcoxon", fixed = TRUE)
  expect_match(h, "<sub>av</sub>", fixed = TRUE)
  expect_false(grepl("<del>", h, fixed = TRUE))
  expect_match(h, "cm-man-result", fixed = TRUE)
  # Los valores del ejemplo que cita el texto coinciden con el resultado.
  for (v in c("104.55", "2.46", ".015", "0.46 [0.09, 0.82]", ".466", ".354", ".165"))
    expect_match(h, v, fixed = TRUE, info = v)
})

test_that("tabla de opciones: valores por defecto y opciones de un solo dise\u00f1o", {
  h <- manual_options_html(c("ttest_one", "ttest_ind", "ttest_paired"))
  expect_match(h, "Disponible en", fixed = TRUE)
  expect_match(h, "Independientes</td>", fixed = TRUE)
  expect_match(h, "Mediana (Brown-Forsythe)", fixed = TRUE)
  expect_match(h, "10\u00a0000", fixed = TRUE)
  # Variables: las de cada diseño, antes de las especificaciones iniciales.
  pos <- function(x) regexpr(x, h, fixed = TRUE)
  expect_lt(pos("Primera medida"), pos("Especificaciones iniciales"))
  expect_lt(pos("Variable de agrupaci"), pos("Especificaciones iniciales"))
})

test_that("el manual completo se guarda como un solo HTML", {
  f <- tempfile(fileext = ".html")
  manual_standalone(f)
  h <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  for (ch in manual_index()) expect_match(h, paste0("id=\"cap-", ch$id, "\""), fixed = TRUE)
  expect_false(grepl("src=\"img/", h, fixed = TRUE))
  expect_false(grepl("url(\"vendor/fonts", h, fixed = TRUE))
})

test_that("el manual en inglés tiene los mismos capítulos, opciones e imágenes que el español", {
  es <- manual_index("es"); en <- manual_index("en")
  expect_equal(vapply(en, `[[`, "", "id"), vapply(es, `[[`, "", "id"))
  expect_equal(lapply(en, `[[`, "analyses"), lapply(es, `[[`, "analyses"))
  expect_equal(vapply(en, `[[`, "", "file"), vapply(es, `[[`, "", "file"))
  expect_true(all(file.exists(file.path(manual_dir("en"), vapply(en, `[[`, "", "file")))))
  expect_equal(manual_chapter_of("ttest_ind", "en"), "pruebas-t")
  # Descripciones de todas las opciones, también en inglés.
  texts <- manual_option_texts("en")
  for (ch in en) for (a in ch$analyses) {
    expect_false(is.null(texts[[a]]), info = a)
    for (r in manual_option_rows(a, "en")) expect_true(nzchar(manual_option_text(texts, a, r$option, "en")), info = paste(a, r$id))
  }
  # Mismas directivas (tablas de opciones y resultados) en los dos idiomas.
  dirs <- function(lang, f) grep("^\\s*<!--\\s*comet:", readLines(file.path(manual_dir(lang), f), encoding = "UTF-8", warn = FALSE), value = TRUE)
  for (ch in es) {
    d_es <- dirs("es", ch$file); d_en <- dirs("en", ch$file)
    expect_equal(length(d_en), length(d_es), info = ch$id)
    expect_equal(sub("\\{.*", "", d_en), sub("\\{.*", "", d_es), info = ch$id)
  }
})

test_that("los capítulos en inglés se convierten en HTML, con texto e imágenes en inglés", {
  for (ch in manual_index("en")) {
    h <- manual_chapter_html(ch$id, "en")
    expect_false(grepl("cm-man-error", h, fixed = TRUE), info = ch$id)
    expect_false(grepl("<!-- comet:", h, fixed = TRUE), info = ch$id)
    for (src in regmatches(h, gregexpr("comet-manual/img/[^\"]+", h))[[1]]) {
      expect_true(file.exists(system.file("manual", sub("^comet-manual/", "", src), package = "comet")), info = src)
      expect_match(src, "img/en/", fixed = TRUE)
    }
  }
  h <- manual_chapter_html("pruebas-t", "en")
  expect_match(h, "Zero differences in Wilcoxon", fixed = TRUE)
  for (v in c("104.55", "2.46", ".015", "0.46 [0.09, 0.82]")) expect_match(h, v, fixed = TRUE, info = v)
  h <- manual_chapter_html("visualizacion", "en")
  expect_match(h, "Titles and axes", fixed = TRUE)
})
