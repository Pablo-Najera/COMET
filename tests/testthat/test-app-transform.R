# Calcular, transformar y filtrar desde la aplicación

test_that("se calcula, se transforma y se filtra desde la aplicaci\u00f3n", {
  shiny::testServer(
    comet:::app_server,
    {
      session$setInputs(ribbon_action = list(action = "example", nonce = 1))
      n <- nrow(dataset()$data)

      # Calcular: con la puntuación de escala.
      session$setInputs(ribbon_action = list(action = "compute", nonce = 2))
      session$setInputs(tf_items = c("ans1", "ans2", "ans3"), tf_stat = "mean", tf_min_valid = 2, tf_scale_write = 1)
      session$setInputs(tf_name = "ans_m", tf_label = "Ansiedad", tf_measure = "auto",
                        tf_formula = "row_mean(ans1, ans2, ans3, min = 2)")
      expect_match(output$tf_preview$html, "1 de|of|V\u00e1lidos")
      session$setInputs(tf_compute_ok = 1)
      ds <- dataset()
      expect_true("ans_m" %in% names(ds$vars))
      expect_equal(ds$vars$ans_m$label, "Ansiedad")
      expect_equal(selected_var(), "ans_m")
      expect_equal(ds$data$ans_m, compute_variable(example_dataset(), "x", "row_mean(ans1, ans2, ans3, min = 2)")$data$x)

      # Al editar una celda, la calculada se actualiza.
      session$setInputs(grid_edits = list(edits = list(list(row = 1, var = "ans1", value = "5")), nonce = 1))
      ds <- dataset()
      expect_equal(ds$data$ans_m[1], mean(c(5, ds$data$ans2[1], ds$data$ans3[1]), na.rm = TRUE))
      # Sus celdas no se editan.
      before <- ds$data$ans_m[2]
      session$setInputs(grid_edits = list(edits = list(list(row = 2, var = "ans_m", value = "9")), nonce = 2))
      expect_equal(dataset()$data$ans_m[2], before)

      # Fórmula con error: no se crea nada.
      session$setInputs(ribbon_action = list(action = "compute", nonce = 3))
      session$setInputs(tf_name = "mal", tf_formula = "ans1 +", tf_measure = "auto", tf_compute_ok = 2)
      expect_false("mal" %in% names(dataset()$vars))
      session$setInputs(tf_formula = "system('ls')")
      expect_match(output$tf_preview$html, "permitida")

      # Recodificar en una variable nueva.
      session$setInputs(ribbon_action = list(action = "recode", nonce = 4))
      session$setInputs(tf_kind = "recode", tf_source = "pro1", tf_old_1 = "1:2", tf_new_1 = "0",
                        tf_old_2 = "3:hi", tf_new_2 = "1", tf_otherwise = "copy", tf_dest = "new",
                        tf_recode_name = "pro1_b", tf_recode_measure = "nominal")
      expect_match(output$tf_recode_preview$html, "0: ")
      session$setInputs(tf_transform_ok = 1)
      ds <- dataset()
      expect_equal(ds$vars$pro1_b$measure, "nominal")
      x <- example_dataset()$data$pro1
      expect_equal(ds$data$pro1_b, ifelse(x <= 2, 0, 1))

      # Invertir ítems.
      session$setInputs(ribbon_action = list(action = "recode", nonce = 5))
      session$setInputs(tf_kind = "reverse", tf_rev_items = c("apo1", "apo2"), tf_rev_min = 1, tf_rev_max = 5,
                        tf_rev_dest = "new", tf_rev_suffix = "_r")
      session$setInputs(tf_transform_ok = 2)
      ds <- dataset()
      expect_equal(ds$data$apo2_r, 6 - ds$data$apo2)

      # Agrupar en intervalos.
      session$setInputs(ribbon_action = list(action = "recode", nonce = 6))
      session$setInputs(tf_kind = "cut", tf_cut_source = "ans_m", tf_cut_name = "ans_g", tf_cut_method = "groups", tf_groups = 3)
      session$setInputs(tf_transform_ok = 3)
      expect_equal(dataset()$vars$ans_g$measure, "ordinal")
      expect_setequal(stats::na.omit(unique(dataset()$data$ans_g)), 1:3)

      # Editar una calculada desde el editor de variables y fijar sus valores.
      session$setInputs(var_edit = list(var = "ans_m", field = "edit_derived", value = "", nonce = 1))
      session$setInputs(tf_formula = "row_sum(ans1, ans2, ans3)", tf_measure = "continuous", tf_label = "Suma")
      session$setInputs(tf_compute_ok = 3)
      ds <- dataset()
      expect_equal(ds$vars$ans_m$derive$formula, "row_sum(ans1, ans2, ans3)")
      expect_equal(ds$vars$ans_g$derive$source, "ans_m")
      session$setInputs(var_edit = list(var = "apo1_r", field = "freeze", value = "", nonce = 2))
      expect_null(dataset()$vars$apo1_r$derive)

      # Filtrar.
      session$setInputs(ribbon_action = list(action = "filter", nonce = 7))
      session$setInputs(tf_filter_mode = "text", tf_condition = "ans_g == 3 & !is.na(ans1)", tf_filter_active = TRUE)
      expect_match(output$tf_filter_preview$html, as.character(n))
      session$setInputs(tf_filter_ok = 1)
      ds <- dataset()
      keep <- filter_rows(ds)
      expect_lt(sum(keep), n)
      session$setInputs(new_analysis = list(id = "descriptives", nonce = 1))
      id <- ids$analysis
      st$inst[[id]]$options$vars <- "ans2"
      compute(id)
      r <- shiny::isolate(st$res[[id]]())
      expect_equal(r$items[[1]]$type, "note")
      expect_match(r$items[[1]]$text, paste(sum(keep), "de", n))
      expect_match(r$items[[1]]$text, "ans_g == 3 & !is.na(ans1)", fixed = TRUE)
      # La sintaxis carga los datos y repite las transformaciones y el filtro.
      code <- dataset_code(ds)
      expect_match(code[1], "example_dataset")
      expect_true(any(grepl("compute_variable", code)) && any(grepl("set_filter", code)) &&
                    any(grepl("cut_variable", code)) && any(grepl("freeze_variable", code)))
      # Quitar el filtro.
      session$setInputs(ribbon_action = list(action = "filter", nonce = 8))
      session$setInputs(tf_filter_remove = 1)
      expect_null(dataset()$filter)
    }
  )
})

test_that("filtro por condiciones, varias variables y actualización manual desde la aplicación", {
  shiny::testServer(
    comet:::app_server,
    {
      session$setInputs(ribbon_action = list(action = "example", nonce = 1))
      # Transformar varias variables con un sufijo.
      session$setInputs(ribbon_action = list(action = "recode", nonce = 2))
      session$setInputs(tf_kind = "recode", tf_source = c("pro1", "pro2"), tf_old_1 = "1:2", tf_new_1 = "0",
                        tf_old_2 = "3:hi", tf_new_2 = "1", tf_otherwise = "copy", tf_dest = "new",
                        tf_recode_suffix = "_b", tf_recode_measure = "nominal", tf_transform_ok = 1)
      expect_true(all(c("pro1_b", "pro2_b") %in% names(dataset()$vars)))
      # Con nombres que ya existen, no se crea nada.
      n_vars <- length(dataset()$vars)
      session$setInputs(ribbon_action = list(action = "recode", nonce = 3))
      session$setInputs(tf_kind = "recode", tf_source = c("pro1", "pro3"), tf_old_3 = "1", tf_new_3 = "0",
                        tf_dest = "new", tf_recode_suffix = "_b", tf_transform_ok = 2)
      expect_equal(length(dataset()$vars), n_vars)

      # Filtro por condiciones.
      session$setInputs(ribbon_action = list(action = "filter", nonce = 4))
      rid <- tfs$state$frows[[1]]$id
      session$setInputs(tf_filter_mode = "builder")
      args <- stats::setNames(list("ans1", ">=", "3"), paste0(c("tf_fvar_", "tf_fop_", "tf_fvalue_"), rid))
      do.call(session$setInputs, args)
      session$setInputs(tf_add_frow = 1)
      rid2 <- tfs$state$frows[[2]]$id
      args <- stats::setNames(list("not", "pro1", "na"), paste0(c("tf_fconn_", "tf_fvar_", "tf_fop_"), rid2))
      do.call(session$setInputs, args)
      expect_match(output$tf_filter_preview$html, "ans1 &gt;= 3 &amp; !(is.na(pro1))", fixed = TRUE)
      session$setInputs(tf_filter_active = TRUE, tf_filter_ok = 1)
      f <- dataset()$filter
      expect_equal(f$condition, "ans1 >= 3 & !(is.na(pro1))")
      expect_length(f$rows, 2)
      # Al reabrir, vuelven las filas.
      session$setInputs(ribbon_action = list(action = "filter", nonce = 5))
      expect_equal(tfs$state$frows[[1]]$var, "ans1")

      # Actualización manual.
      session$setInputs(new_analysis = list(id = "descriptives", nonce = 1))
      id <- ids$analysis
      compute(id)
      settings(utils::modifyList(settings(), list(auto_update = FALSE)))
      session$flushReact()
      before <- shiny::isolate(st$res[[id]]())
      request(id)
      expect_true(isTRUE(st$stale[[id]]))
      expect_identical(shiny::isolate(st$res[[id]]()), before)
      session$setInputs(cm_update = list(id = id, t = 1))
      expect_null(st$stale[[id]])
    }
  )
})
