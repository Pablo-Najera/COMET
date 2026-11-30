test_that("el nombre para los resultados aparece en el visor y el nombre, en las opciones", {
  ds <- example_dataset()
  ds <- set_display_name(ds, "ansiedad_pre", "Ansiedad (pre)")
  ds <- set_display_name(ds, "grupo", "Grupo")
  expect_equal(display_name(ds, c("ansiedad_pre", "edad")), c("Ansiedad (pre)", "edad"))
  # Igual al nombre o vacío: vuelve al nombre.
  expect_equal(display_name(set_display_name(ds, "grupo", ""), "grupo"), "grupo")

  r <- run_analysis("descriptives", ds, list(vars = c("ansiedad_pre", "edad"), save_z = TRUE, apa_report = TRUE))
  html <- as.character(render_results(r))
  expect_match(html, "Ansiedad (pre)", fixed = TRUE)
  expect_false(grepl(">ansiedad_pre<", html, fixed = TRUE))
  expect_match(utils::tail(r$items, 1)[[1]]$text[1], "Ansiedad (pre)", fixed = TRUE)
  expect_equal(r$options$vars, c("ansiedad_pre", "edad"))
  # Las variables guardadas llevan el nombre, no el de los resultados.
  expect_setequal(names(r$save), c("z_ansiedad_pre", "z_edad"))

  r2 <- run_analysis("anova", ds, list(dv = "ansiedad_pre", between = "grupo", posthoc_terms = "grupo"))
  tabs <- Filter(function(it) it$type == "table", r2$items)
  expect_true("Grupo" %in% tabs[[which(vapply(tabs, function(t) t$title == "ANOVA", TRUE))]]$data$effect)
  r3 <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_pre", group = "grupo"))
  expect_match(as.character(render_results(r3)), "Ansiedad (pre)", fixed = TRUE)
})
