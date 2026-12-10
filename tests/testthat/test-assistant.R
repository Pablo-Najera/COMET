cands_of <- function(area, ds, goal, vars, ...) {
  measures <- vapply(names(ds$vars), function(v) ds$vars[[v]]$measure %||% "continuous", "")
  roles <- modifyList(assistant_default_roles(area, goal, vars, measures), list(...))
  cs <- assistant_candidates(area, ds, goal, roles)
  stats::setNames(cs, vapply(cs, `[[`, "", "id"))
}

test_that("todo an\u00e1lisis y gr\u00e1fico disponible tiene firma en el asistente", {
  ids <- vapply(Filter(function(a) a$status == "available", list_analyses("analysis")), `[[`, "", "id")
  expect_setequal(ids, names(assistant_signatures()))
  vids <- vapply(Filter(function(a) a$status == "available", list_analyses("visual")), `[[`, "", "id")
  expect_setequal(vids, names(assistant_signatures_visual()))
})

test_that("comparar dos grupos, varios grupos y medidas repetidas", {
  ds <- example_dataset()
  c2 <- cands_of("analysis", ds, "compare", c("ansiedad_post", "grupo"))
  expect_true(c2$ttest_ind$ok); expect_true(c2$anova$ok)
  expect_false(c2$ttest_one$ok); expect_false(c2$ttest_paired$ok)
  expect_equal(c2$ttest_ind$options, list(vars = "ansiedad_post", group = "grupo"))
  expect_identical(names(c2)[1:2], c("ttest_ind", "anova"))
  c3 <- cands_of("analysis", ds, "compare", c("ansiedad_post", "satisfaccion"))
  expect_false(c3$ttest_ind$ok); expect_match(c3$ttest_ind$reason$es, "ANOVA")
  rep <- cands_of("analysis", ds, "compare", c("ansiedad_pre", "ansiedad_post"))
  expect_true(rep$ttest_paired$ok); expect_true(rep$anova$ok)
  mixed <- cands_of("analysis", ds, "compare", c("ansiedad_pre", "ansiedad_post", "grupo"), repeated = TRUE)
  expect_true(mixed$anova$ok); expect_false(mixed$ttest_paired$ok)
  expect_match(mixed$anova$why$es, "mixto")
  man <- cands_of("analysis", ds, "compare", c("ansiedad_pre", "ansiedad_post", "grupo"))
  expect_true(man$manova$ok); expect_false(man$anova$ok)
  cat2 <- cands_of("analysis", ds, "compare", c("satisfaccion", "grupo"))
  expect_true(cat2$chisq_ind$ok)
})

test_that("relacionar, predecir, escalas y acuerdo", {
  ds <- example_dataset()
  rel <- cands_of("analysis", ds, "relate", c("edad", "ansiedad_pre", "ansiedad_post"))
  expect_true(rel$correlation$ok); expect_false(rel$chisq_ind$ok)
  pr <- cands_of("analysis", ds, "predict", c("ansiedad_post", "ansiedad_pre", "grupo"))
  expect_true(pr$linreg$ok); expect_false(pr$logreg$ok)
  expect_equal(pr$linreg$options, list(dv = "ansiedad_post", block1 = c("ansiedad_pre", "grupo")))
  pl <- cands_of("analysis", ds, "predict", c("grupo", "ansiedad_pre"))
  expect_true(pl$logreg$ok); expect_false(pl$linreg$ok)
  sc <- cands_of("analysis", ds, "scale", paste0("apo", 1:4))
  expect_true(all(vapply(sc[c("items", "dimensionality", "factor", "norms")], `[[`, TRUE, "ok")))
  ag <- cands_of("analysis", ds, "agreement", c("apo1", "apo2"))
  expect_true(ag$agreement$ok)
})

test_that("las opciones propuestas abren un an\u00e1lisis que funciona", {
  ds <- example_dataset()
  for (case in list(list("compare", c("ansiedad_post", "grupo")), list("compare", c("ansiedad_pre", "ansiedad_post")),
                    list("predict", c("ansiedad_post", "ansiedad_pre")), list("relate", c("edad", "ansiedad_pre")))) {
    cs <- Filter(function(x) x$ok, cands_of("analysis", ds, case[[1]], case[[2]]))
    for (cnd in cs) {
      opts <- assistant_options(cnd$id, cnd$options, ds)
      r <- run_analysis(cnd$id, ds, opts)
      expect_false(any(vapply(r$items, `[[`, "", "type") == "error"), info = cnd$id)
      expect_false(any(grepl("completa|complete", vapply(r$items, function(it) it$text %||% "", ""))), info = cnd$id)
    }
  }
})

test_that("\u00bfQu\u00e9 gr\u00e1fico uso? con las mismas firmas", {
  ds <- example_dataset()
  d1 <- cands_of("visual", ds, "distribution", "edad")
  expect_true(d1$viz_hist$ok); expect_false(d1$viz_ridge$ok)
  cmp <- cands_of("visual", ds, "comparison", c("ansiedad_post", "grupo"))
  expect_true(cmp$viz_box$ok); expect_true(cmp$viz_means$ok)
  rel <- cands_of("visual", ds, "relation", c("ansiedad_pre", "ansiedad_post"))
  expect_true(rel$viz_scatter$ok); expect_false(rel$viz_corrheat$ok)
  ev <- cands_of("visual", ds, "evolution", c("ansiedad_pre", "ansiedad_post", "grupo"))
  expect_true(ev$viz_lines$ok)
  for (cnd in Filter(function(x) x$ok, c(d1, cmp, rel, ev))) {
    r <- run_analysis(cnd$id, ds, assistant_options(cnd$id, cnd$options, ds))
    expect_true(any(vapply(r$items, `[[`, "", "type") == "plot"), info = cnd$id)
  }
})

test_that("\u00abAbrir con estas variables\u00bb crea el an\u00e1lisis con las variables puestas", {
  shiny::testServer(comet:::app_server, {
    session$setInputs(ribbon_action = list(action = "example", nonce = 1))
    session$setInputs(ribbon_action = list(action = "assistant_analysis", nonce = 2))
    session$setInputs(assistant_goal = "compare", assistant_vars = c("ansiedad_post", "grupo"))
    session$setInputs(assistant_open = list(id = "ttest_ind", nonce = 1))
    expect_equal(length(ids$analysis), 1)
    inst <- st$inst[[ids$analysis]]
    expect_equal(inst$analysis, "ttest_ind")
    expect_equal(inst$options$vars, "ansiedad_post"); expect_equal(inst$options$group, "grupo")
  })
})
