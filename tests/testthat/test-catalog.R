test_that("el cat\u00e1logo sigue la estructura de men\u00fas acordada", {
  a <- list_analyses("analysis")
  menus <- vapply(a, `[[`, "", "menu")
  expect_setequal(unique(menus), c("descriptives", "ttests", "anova", "regression", "frequencies", "psychometrics", "sem", "irt", "cdm", "clustering", "classification", "single_case", "mixed", "state_space", "meta"))
  expect_equal(sum(menus == "ttests"), 3)
  expect_equal(sum(menus == "anova"), 2)
  expect_equal(sum(menus == "regression"), 3)  # Path analysis pasa a SEM
  expect_equal(sum(menus == "sem"), 1)
  expect_equal(sum(menus == "frequencies"), 4)
  expect_equal(sum(menus == "psychometrics"), 5)  # ítems y escalas (une ítems y fiabilidad), dimensionalidad, factorial, baremos, acuerdo
  v <- list_analyses("visual")
  expect_setequal(unique(vapply(v, `[[`, "", "menu")),
                  c("distribution", "relation", "comparison", "composition", "evolution"))
})

test_that("todos los an\u00e1lisis tienen t\u00edtulo y palabras clave en los dos idiomas", {
  for (a in list_analyses()) {
    expect_true(all(c("es", "en") %in% names(a$title)), info = a$id)
    expect_true(length(a$keywords$es) > 0 && length(a$keywords$en) > 0, info = a$id)
  }
})

test_that("el \u00edndice de b\u00fasqueda encuentra t\u00e9rminos de las palabras clave", {
  idx <- comet:::search_index("es", "analysis")
  hit <- Filter(function(x) grepl("riesgo relativo", x$terms), idx)
  expect_equal(hit[[1]]$id, "chisq_ind")
  expect_equal(hit[[1]]$group, "Frecuencias")
  desc <- Filter(function(x) x$id == "descriptives", idx)[[1]]
  expect_true(desc$single && desc$available)
})

test_that("un an\u00e1lisis previsto devuelve una nota en lugar de fallar", {
  r <- run_analysis("irt_models", example_dataset())
  expect_equal(r$items[[1]]$type, "note")
})

test_that("los m\u00f3dulos previstos est\u00e1n en \u00abPr\u00f3ximamente\u00bb, en gris y en su orden", {
  shiny::testServer(comet:::app_server, {
    html <- as.character(output$ribbon_analysis$html %||% "")
    if (!nzchar(html)) skip("sin cinta renderizada")
    soon <- regmatches(html, gregexpr('data-soon="[a-z_]+">[^<]+<', html))[[1]]
    expect_equal(sub(".*>([^<]+)<", "\\1", soon), c("Modelos mixtos", "Agrupaci\u00f3n", "Clasificaci\u00f3n", "TRI", "MDC", "Caso \u00fanico (N = 1)",
                                                    "Modelos de estado-espacio", "Meta-an\u00e1lisis"))
    expect_match(html, "cm-soon"); expect_false(grepl("Modelos de TRI</button>|cm-badge", html))
    # Un grupo (con su separador) para cada uno: an\u00e1lisis, Pr\u00f3ximamente y asistente.
    groups <- strsplit(html, 'class="cm-rgroup"', fixed = TRUE)[[1]][-1]
    expect_length(groups, 3)
    expect_match(groups[2], "cm-soon")
  })
})

test_that("los estilos y programas llevan la marca de su contenido", {
  # Sin ella, tras actualizar, el navegador mezcla archivos de dos versiones.
  ui <- app_ui("es")
  html <- paste(as.character(htmltools::renderTags(ui)$head), as.character(ui))
  own <- unique(unlist(regmatches(html, gregexpr('comet-www/[a-z]+\\.(js|css)[^"]*', html))))
  expect_gte(length(own), 3)
  expect_true(all(grepl("\\?v=[0-9a-f]{10}$", own)), info = paste(own, collapse = " "))
})
