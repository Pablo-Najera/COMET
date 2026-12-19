test_that("la aplicaci\u00f3n se construye y responde a los flujos b\u00e1sicos", {
  app <- comet_app()
  expect_s3_class(app, "shiny.appobj")

  shiny::testServer(
    comet:::app_server,
    {
      session$setInputs(ribbon_action = list(action = "example", nonce = 1))
      expect_equal(nrow(dataset()$data), 120)

      session$setInputs(new_analysis = list(id = "descriptives", nonce = 1))
      expect_equal(ids$analysis, "a1")
      expect_equal(active$analysis, "a1")

      # Un análisis previsto no se abre.
      session$setInputs(new_analysis = list(id = "irt_models", nonce = 2))
      expect_length(ids$analysis, 1)

      # Edición de una celda y de una variable.
      session$setInputs(grid_edits = list(edits = list(list(row = 1, var = "edad", value = "30")), nonce = 1))
      expect_equal(dataset()$data$edad[1], 30)
      session$setInputs(var_edit = list(var = "edad", field = "measure", value = "ordinal", nonce = 1))
      expect_equal(dataset()$vars$edad$measure, "ordinal")
      session$setInputs(var_edit = list(var = "edad", field = "name", value = "anios", nonce = 2))
      expect_true("anios" %in% names(dataset()$data))
      session$setInputs(var_edit = list(var = "ans1", field = "missing", value = "1; 5", nonce = 3))
      expect_equal(dataset()$vars$ans1$missing, c("1", "5"))

      # Acciones del menú contextual.
      session$setInputs(grid_action = list(action = "delete_case", row = 1, nonce = 1))
      expect_equal(nrow(dataset()$data), 119)
      nv <- paste0("V", ncol(dataset()$data) + 1)
      session$setInputs(grid_action = list(action = "new_variable_with_value", row = 2, value = "hola", nonce = 2))
      expect_equal(utils::tail(names(dataset()$data), 1), nv)
      expect_equal(dataset()$vars[[nv]]$measure, "nominal")

      # Duplicar un análisis (menú del botón derecho): mismas opciones, justo detrás.
      session$setInputs(new_analysis = list(id = "descriptives", nonce = 3))
      st$inst[["a1"]]$options$vars <- "ans1"
      session$setInputs(rename_instance = list(id = "a1", title = "  Ansiedad\npor grupo ", nonce = 1))
      expect_equal(st$inst[["a1"]]$title, "Ansiedad por grupo")
      session$setInputs(duplicate_instance = list(id = "a1", nonce = 1))
      expect_length(ids$analysis, 3)
      dup <- ids$analysis[2]
      expect_false(dup %in% c("a1", ids$analysis[3]))
      expect_equal(st$inst[[dup]]$options$vars, "ans1")
      expect_equal(st$inst[[dup]]$title, "Ansiedad por grupo")
      session$setInputs(rename_instance = list(id = dup, title = "", nonce = 2))
      expect_null(st$inst[[dup]]$title)
      expect_equal(active$analysis, dup)

      # Reordenar arrastrando en el índice.
      rev_ids <- rev(ids$analysis)
      session$setInputs(reorder_instances = list(ids = as.list(rev_ids), nonce = 1))
      expect_equal(ids$analysis, rev_ids)
      # Plegar en el visor y eliminar con confirmaci\u00f3n.
      session$setInputs(collapse_instance = list(id = "a1", collapsed = TRUE, nonce = 1))
      expect_true(st$inst[["a1"]]$collapsed)
      n_before <- length(ids$analysis)
      session$setInputs(new_analysis = list(id = "descriptives", nonce = 99))
      extra <- utils::tail(ids$analysis, 1)
      session$setInputs(remove_request = list(id = extra, nonce = 1))
      expect_length(ids$analysis, n_before + 1)
      session$setInputs(confirm_remove = 1)
      expect_length(ids$analysis, n_before)
      expect_false(extra %in% ids$analysis)
      session$setInputs(remove_instance = "a1")
      expect_length(ids$analysis, 2)
    }
  )
})

test_that("el panel conserva el orden en que se eligieron las variables", {
  ds <- example_dataset()
  a <- get_analysis("ttest_paired")
  html <- as.character(build_option_ui(flatten_options(a$options)[[1]], "a9",
                                       list(vars1 = c("ansiedad_post", "ansiedad_pre")), ds, "es"))
  pos <- function(v) regexpr(paste0('value="', v, '"'), html, fixed = TRUE)
  expect_lt(pos("ansiedad_post"), pos("ansiedad_pre"))
  expect_lt(pos("ansiedad_pre"), pos("edad"))
})

test_that("los ajustes recordados se comprueban antes de aplicarse", {
  expect_equal(clean_settings(list(lang = "en", decimal = ",", decimals = 3, p_decimals = 9, show_syntax = TRUE, x = 1)),
               list(lang = "en", decimal = ",", decimals = 3L, show_syntax = TRUE))
  expect_equal(clean_settings(NULL), list())
  expect_equal(clean_settings(list(ui_font = "atkinson", plot_style = list(font = "sourceserif")))[c("ui_font")], list(ui_font = "atkinson"))
  expect_null(clean_settings(list(ui_font = "comic"))$ui_font)
  expect_equal(names(stored_settings(default_settings())), c("lang", "results_lang", "pub_style", "decimal", "decimals", "p_decimals", "ui_font", "ui_theme"))
  expect_equal(clean_settings(list(pub_style = "ama"))$pub_style, "ama")
  expect_null(clean_settings(list(pub_style = "mla"))$pub_style)
})

test_that("proyecto .comet: datos, análisis y resultados se guardan y se recuperan", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = c("edad", "ansiedad_pre")))
  f <- tempfile(fileext = ".comet")
  save_project(f, ds, list(list(analysis = "descriptives", options = r$options, title = "Mis descriptivos", result = r),
                           list(analysis = "no_existe", options = list())))
  p <- read_project(f)
  expect_equal(p$dataset$data, ds$data)
  expect_equal(p$dataset$vars$ans4$missing, "9")
  expect_length(p$analyses, 1)
  expect_equal(p$analyses[[1]]$title, "Mis descriptivos")
  expect_identical(p$analyses[[1]]$result, r)
  expect_true(p$same_version)
  expect_equal(p$unknown, "no_existe")
  bad <- tempfile(); saveRDS(list(a = 1), bad)
  expect_error(read_project(bad), class = "comet_bad_project")
  html <- export_results_html(list(list(title = "Mis descriptivos", result = r)), default_settings())
  expect_match(html, "Mis descriptivos")
  expect_match(html, "<table")
})

test_that("referencias: procedimientos según las opciones y paquetes con su versión", {
  ds <- example_dataset()
  r <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_pre", group = "grupo", mann_whitney = TRUE, apa_report = TRUE))
  types <- vapply(r$items, `[[`, "", "type")
  it <- r$items[[which(types == "references")]]
  # Los paquetes de R van siempre al final, en su recuadro.
  expect_equal(types[length(types)], "credits")
  cr <- r$items[[length(r$items)]]
  expect_equal(cr$packages[[1]]$name, "COMET")
  expect_equal(cr$packages[[2]]$name, "R")
  expect_true(any(grepl("R Core Team", vapply(cr$packages, `[[`, "", "citation"))))
  expect_true(any(grepl("^Mann, H. B.", it$methods)))
  expect_true(any(grepl("^Kerby", it$methods)))
  # Welch, por defecto (con Delacre et al., 2017); sin Welch, no se cita.
  expect_true(any(grepl("^Welch", it$methods)))
  r0 <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_pre", group = "grupo", welch = FALSE, apa_report = TRUE))
  ref0 <- Filter(function(x) x$type == "references", r0$items)[[1]]
  expect_false(any(grepl("^Welch", ref0$methods)))
  expect_true(any(grepl("COMET", vapply(cr$packages, `[[`, "", "citation"))))
  # Sin el informe APA, no hay referencias.
  r2 <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_pre", group = "grupo"))
  expect_false(any(vapply(r2$items, `[[`, "", "type") == "references"))
  expect_equal(r2$items[[length(r2$items)]]$type, "credits")
  # Todas las claves de todos los análisis existen en la base de referencias.
  db <- names(ref_db())
  for (a in list_analyses(available_only = TRUE)) {
    o <- default_options(a)
    for (nm in names(o)) if (is.logical(o[[nm]])) o[[nm]] <- TRUE
    keys <- analysis_references(a$id, o)$methods
    expect_true(all(keys %in% db), info = paste(a$id, paste(setdiff(keys, db), collapse = ", ")))
  }
  html <- as.character(render_results(r, default_settings()))
  expect_match(html, "res-refs")
})
