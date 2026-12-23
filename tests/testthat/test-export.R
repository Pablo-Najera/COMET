# Exportar resultados (R/export.R) y «Acerca de COMET» (R/about.R).

export_items <- function() {
  ds <- example_dataset()
  list(
    list(title = "Prueba t", result = run_analysis("ttest_ind", ds, list(vars = "ansiedad_pre", group = "grupo", apa_report = TRUE))),
    list(title = "Descriptivos", result = run_analysis("descriptives", ds, list(vars = c("ans1", "ans2"), plot_hist = TRUE))))
}

test_that("las tablas y las figuras se numeran en todo el documento", {
  it <- export_number(export_items())
  types <- unlist(lapply(it, function(x) vapply(x$result$items, `[[`, "", "type")))
  nums <- unlist(lapply(it, function(x) lapply(x$result$items, function(i) if (!is.null(i$number)) paste0(i$type, i$number))))
  expect_equal(sum(types == "table"), sum(grepl("^table", nums)))
  expect_equal(nums[grepl("^table", nums)], paste0("table", seq_len(sum(types == "table"))))
  expect_equal(nums[grepl("^plot", nums)], paste0("plot", seq_len(sum(types == "plot"))))
})

test_that("p\u00e1gina web: estilos, numeraci\u00f3n APA y botones de copiar incluidos", {
  html <- export_results_html(export_items(), default_settings(), "Mi proyecto")
  expect_match(html, "(?s)<head>.*<style>.*\\.res-table thead tr", perl = TRUE)
  expect_match(html, "Tabla 1")
  expect_match(html, "Figura 1")
  expect_match(html, "navigator.clipboard", fixed = TRUE)
  expect_match(html, "Mi proyecto")
  # En la versión para imprimir no hay botones ni código.
  pr <- export_results_html(export_items(), default_settings(), "Mi proyecto", print = TRUE)
  expect_false(grepl("navigator.clipboard", pr, fixed = TRUE))
  expect_match(pr, "cm-export-print")
})

test_that("Word: documento v\u00e1lido con tablas APA, figuras, informe y referencias", {
  f <- tempfile(fileext = ".docx")
  export_results_docx(export_items(), f, default_settings(), "Mi proyecto")
  files <- zip::zip_list(f)$filename
  expect_true(all(c("[Content_Types].xml", "word/document.xml", "word/styles.xml", "word/_rels/document.xml.rels") %in% files))
  expect_true(any(grepl("^word/media/image1.png$", files)))
  dir <- tempfile(); zip::unzip(f, exdir = dir)
  doc <- paste(readLines(file.path(dir, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "")
  if (requireNamespace("xml2", quietly = TRUE)) {
    x <- xml2::read_xml(file.path(dir, "word", "document.xml"))
    ns <- xml2::xml_ns(x)
    expect_equal(length(xml2::xml_find_all(x, "//w:tbl", ns)), 4)
    expect_equal(length(xml2::xml_find_all(x, "//w:drawing", ns)), 2)
    texts <- xml2::xml_text(xml2::xml_find_all(x, "//w:p", ns))
    expect_true("Tabla 1" %in% texts)
    expect_true("Figura 2" %in% texts)
    expect_true("Referencias" %in% texts)
    expect_true(any(grepl("^Nota\\. ", texts)))
    # Bordes APA: arriba y bajo la cabecera, y abajo; sin líneas verticales.
    expect_match(doc, "w:top w:val=\"single\" w:sz=\"12\"", fixed = TRUE)
    expect_false(grepl("w:left w:val=\"single\"", doc, fixed = TRUE))
    for (p in c("word/styles.xml", "word/header1.xml", "[Content_Types].xml")) expect_silent(xml2::read_xml(file.path(dir, p)))
  }
  expect_match(doc, "<w:i/>", fixed = TRUE)
})

test_that("formato del texto en Word: cursiva, negrita, sub- y super\u00edndices", {
  r <- markup_runs("*t*(58) = 2,31, **p** < ,05; h^2^ y \u03bc~1~ con \\* literal")
  txt <- vapply(r, `[[`, "", "text")
  expect_equal(paste(txt, collapse = ""), "t(58) = 2,31, p < ,05; h2 y \u03bc1 con * literal")
  expect_true(r[[1]]$i)
  expect_true(r[[which(txt == "p")]]$b)
  expect_true(r[[which(txt == "2")]]$sup)
  expect_true(r[[which(txt == "1")]]$sub)
  expect_equal(length(markup_runs("sin formato")), 1)
  expect_equal(markup_runs("un * suelto")[[1]]$text, "un * suelto")
})

test_that("PDF con Chrome o Edge (si hay alguno)", {
  skip_if(is.null(pdf_browser()), "Sin Chrome ni Edge")
  skip_on_cran()
  f <- tempfile(fileext = ".pdf")
  export_results_pdf(export_items(), f, default_settings(), "Mi proyecto")
  expect_true(file.exists(f))
  expect_identical(readBin(f, "raw", 4), charToRaw("%PDF"))
})

test_that("Acerca de COMET: versi\u00f3n, cita, licencia e incidencias", {
  info <- comet_info()
  expect_match(info$version, "^[0-9]+\\.[0-9]+\\.[0-9]+")
  expect_false(is.na(info$date))
  expect_equal(comet_date_text(as.Date("2026-12-12"), "es"), "12 de diciembre de 2026")
  expect_equal(comet_date_text(as.Date("2026-12-12"), "en"), "December 12, 2026")
  cite <- comet_citation(info)
  expect_match(cite, paste0("(Version ", info$version, ")"), fixed = TRUE)
  expect_match(cite, "https://github.com/Pablo-Najera/COMET", fixed = TRUE)
  expect_equal(package_reference("comet"), cite)
  # De momento, sin autores en la cita; sí en «Acerca de COMET» y el manual.
  expect_false(grepl("N\u00e1jera", cite, fixed = TRUE))
  expect_true(grepl("N\u00e1jera", manual_about_html("es"), fixed = TRUE))
  url <- about_issue_url("es", info)
  expect_match(url, "^https://github.com/Pablo-Najera/COMET/issues/new\\?body=")
  body <- utils::URLdecode(sub(".*body=", "", url))
  expect_match(body, info$version, fixed = TRUE)
  expect_match(body, "Sistema operativo")
  tp <- third_party_components()
  expect_true(all(c("Tabulator", "Phosphor Icons", "IBM Plex Sans") %in% tp$bundled$name))
  expect_true(all(c("R", "shiny", "lavaan") %in% tp$r$name))
  # Mismos datos en el manual.
  m <- manual_about_html("es")
  expect_match(m, info$version, fixed = TRUE)
  expect_match(m, "Claude (Anthropic)", fixed = TRUE)
  expect_match(m, "AGPL-3", fixed = TRUE)
  html <- as.character(about_modal(function(k, ...) tr(k, "es", ...), "es"))
  expect_match(html, "Informar de un problema")
  expect_match(html, "MECC")
})
