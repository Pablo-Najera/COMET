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
      session$setInputs(new_analysis = list(id = "manova", nonce = 2))
      expect_length(ids$analysis, 1)

      # Edición de una celda y de una variable.
      session$setInputs(grid_edits = list(edits = list(list(row = 1, var = "edad", value = "30")), nonce = 1))
      expect_equal(dataset()$data$edad[1], 30)
      session$setInputs(var_edit = list(var = "edad", field = "measure", value = "ordinal", nonce = 1))
      expect_equal(dataset()$vars$edad$measure, "ordinal")
      session$setInputs(var_edit = list(var = "edad", field = "name", value = "anios", nonce = 2))
      expect_true("anios" %in% names(dataset()$data))
      session$setInputs(var_edit = list(var = "item1", field = "missing", value = "1; 5", nonce = 3))
      expect_equal(dataset()$vars$item1$missing, c("1", "5"))

      # Acciones del menú contextual.
      session$setInputs(grid_action = list(action = "delete_case", row = 1, nonce = 1))
      expect_equal(nrow(dataset()$data), 119)
      session$setInputs(grid_action = list(action = "new_variable_with_value", row = 2, value = "hola", nonce = 2))
      expect_equal(utils::tail(names(dataset()$data), 1), "V15")
      expect_equal(dataset()$vars$V15$measure, "nominal")

      # Duplicar un análisis (menú del botón derecho): mismas opciones, justo detrás.
      session$setInputs(new_analysis = list(id = "descriptives", nonce = 3))
      st$inst[["a1"]]$options$vars <- "item1"
      session$setInputs(rename_instance = list(id = "a1", title = "  Ansiedad\npor grupo ", nonce = 1))
      expect_equal(st$inst[["a1"]]$title, "Ansiedad por grupo")
      session$setInputs(duplicate_instance = list(id = "a1", nonce = 1))
      expect_length(ids$analysis, 3)
      dup <- ids$analysis[2]
      expect_false(dup %in% c("a1", ids$analysis[3]))
      expect_equal(st$inst[[dup]]$options$vars, "item1")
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
  expect_equal(names(stored_settings(default_settings())), c("lang", "results_lang", "decimal", "decimals", "p_decimals"))
})
