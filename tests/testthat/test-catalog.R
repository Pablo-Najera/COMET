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

test_that("los m\u00f3dulos previstos est\u00e1n en \u00abPr\u00f3ximamente\u00bb, en gris y en su orden, y los m\u00f3dulos van aparte", {
  shiny::testServer(comet:::app_server, {
    html <- as.character(output$ribbon_analysis$html %||% "")
    if (!nzchar(html)) skip("sin cinta renderizada")
    soon <- regmatches(html, gregexpr('data-soon="[a-z_]+">[^<]+<', html))[[1]]
    expect_equal(sub(".*>([^<]+)<", "\\1", soon), c("Clasificaci\u00f3n", "Agrupaci\u00f3n", "Meta-an\u00e1lisis", "TRI", "MDC",
                                                    "Caso \u00fanico (N = 1)", "Modelos de estado-espacio"))
    # Orden de la cinta (Pablo, 27-12).
    pos <- vapply(c("Descriptivos", "Frecuencias", "Pruebas t", "ANOVA", "Regresi\u00f3n", "Modelos mixtos", "Psicometr\u00eda", "SEM"), function(x) regexpr(paste0("<span>\\s*", x), html)[1], 0)
    expect_true(all(pos > 0)); expect_false(is.unsorted(pos))
    expect_match(html, "cm-soon"); expect_false(grepl("Modelos de TRI</button>|cm-badge", html))
    # An\u00e1lisis y Pr\u00f3ximamente juntos; asistente; m\u00f3dulos, tras dos rayas.
    groups <- strsplit(html, 'class="cm-rgroup', fixed = TRUE)[[1]][-1]
    expect_length(groups, 3)
    expect_match(groups[1], 'data-analysis="sem".*cm-soon'); expect_match(groups[2], "assistant_analysis")
    expect_match(groups[3], '^ cm-rgroup-modules.*data-module="quali".*<span>QUALIA</span>')
  })
})

test_that("QUALIA es un m\u00f3dulo, no un an\u00e1lisis, y sale en el buscador", {
  expect_false(any(vapply(list_analyses(), `[[`, "", "id") %in% c("quali", "qualitative")))
  expect_equal(vapply(list_modules(), `[[`, "", "id"), "quali")
  for (l in c("es", "en")) {
    hit <- Filter(function(x) grepl("nvivo", x$terms), search_index(l, "analysis"))
    expect_equal(vapply(hit, `[[`, "", "id"), "quali"); expect_true(hit[[1]]$module && hit[[1]]$available)
  }
  expect_length(Filter(function(x) isTRUE(x$module), search_index("es", "visual")), 0)
})
