vals <- function(r, title) attr(Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data, "values")

test_that("regresi\u00f3n: coeficientes, R\u00b2, F, AIC y BIC como lm", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("linreg", ds, list(dv = "ansiedad_post", block1 = c("ansiedad_pre", "grupo", "edad"), ic = TRUE))
  dd <- d[stats::complete.cases(d[c("ansiedad_post", "ansiedad_pre", "grupo", "edad")]), ]
  fit <- lm(ansiedad_post ~ ansiedad_pre + grupo + edad, dd)
  sm <- summary(fit)
  ct <- vals(r, "Coeficientes")
  expect_equal(ct$B, unname(coef(fit)))
  expect_equal(ct$se, unname(sm$coefficients[, 2]))
  expect_equal(ct$p, unname(sm$coefficients[, 4]))
  expect_equal(c(ct$low[2], ct$high[2]), unname(confint(fit)[2, ]))
  f <- vals(r, "Resumen del modelo")[[1]]
  expect_equal(f$r2, sm$r.squared)
  expect_equal(f$adj, sm$adj.r.squared)
  expect_equal(f$sigma, sm$sigma)
  expect_equal(f$F, unname(sm$fstatistic[1]))
  expect_equal(f$aic, AIC(fit))
  expect_equal(f$bic, BIC(fit))
  # Beta como parameters::standardize_parameters(method = "basic") en las cuantitativas;
  # en las ficticias (0/1), parcialmente tipificado: B / DT(y).
  sp <- parameters::standardize_parameters(fit, method = "basic")
  dummy <- grepl("^grupo", names(coef(fit)))
  expect_equal(ct$beta[-1][!dummy[-1]], sp$Std_Coefficient[-1][!dummy[-1]], tolerance = 1e-8)
  expect_equal(ct$beta[dummy], unname(coef(fit)[dummy]) / sd(dd$ansiedad_post), tolerance = 1e-10)
})

test_that("bloques: cambio en R\u00b2 como anova(m1, m2); parcial, semiparcial, VIF y HC3", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("linreg", ds, list(dv = "ansiedad_post", block1 = "edad", block2 = c("ansiedad_pre", "grupo"),
                                       interactions = "ansiedad_pre \u00d7 grupo", partial = TRUE, hc3 = TRUE, f2 = TRUE))
  dd <- d[stats::complete.cases(d[c("ansiedad_post", "ansiedad_pre", "grupo", "edad")]), ]
  m1 <- lm(ansiedad_post ~ edad, dd)
  m2 <- lm(ansiedad_post ~ edad + ansiedad_pre + grupo + ansiedad_pre:grupo, dd)
  av <- anova(m1, m2)
  ms <- Filter(function(it) it$type == "table" && identical(it$title, "Resumen del modelo"), r$items)[[1]]$data
  expect_equal(ms$Fc[2], av$F[2])
  expect_equal(ms$pc[2], av$`Pr(>F)`[2])
  expect_equal(ms$dr2[2], summary(m2)$r.squared - summary(m1)$r.squared)
  ct <- vals(r, "Coeficientes")
  expect_equal(ct$B, unname(coef(m2)))
  # Parcial y semiparcial por residualización.
  X <- model.matrix(m2)
  rx <- resid(lm(X[, "ansiedad_pre"] ~ X[, -c(1, 3)]))
  ry <- resid(lm(dd$ansiedad_post ~ X[, -c(1, 3)]))
  expect_equal(ct$partial[3], cor(rx, ry))
  expect_equal(ct$semipartial[3], cor(dd$ansiedad_post, rx))
  # HC3 por la fórmula.
  e <- resid(m2); h <- hatvalues(m2); XtXi <- solve(crossprod(X))
  V <- XtXi %*% crossprod(X * (e^2 / (1 - h)^2), X) %*% XtXi
  expect_equal(ct$se, unname(sqrt(diag(V))))
  # VIF como performance::check_collinearity (modelo sin factores ni interacciones).
  r2 <- run_analysis("linreg", ds, list(dv = "ansiedad_post", block1 = c("ansiedad_pre", "edad", "ans1")))
  vt <- vals(r2, "Colinealidad")
  ref <- performance::check_collinearity(lm(ansiedad_post ~ ansiedad_pre + edad + ans1, analysis_data(ds)))
  expect_equal(vt$vif, ref$VIF, tolerance = 1e-6)
})

test_that("supuestos, guardar y nombres para los resultados", {
  ds <- example_dataset()
  ds <- set_display_name(ds, "ansiedad_pre", "Ansiedad (pre)")
  r <- run_analysis("linreg", ds, list(dv = "ansiedad_post", block1 = c("ansiedad_pre", "grupo"),
                                       interactions = "ansiedad_pre \u00d7 grupo", save_pred = TRUE, save_cook = TRUE,
                                       plot_resid = TRUE, plot_qq = TRUE, plot_cook = TRUE, influence = TRUE, apa_report = TRUE))
  d <- analysis_data(ds)
  dd <- d[stats::complete.cases(d[c("ansiedad_post", "ansiedad_pre", "grupo")]), ]
  fit <- lm(ansiedad_post ~ ansiedad_pre * grupo, dd)
  sup <- Filter(function(it) it$type == "table" && identical(it$title, "Comprobaci\u00f3n de supuestos"), r$items)[[1]]$data
  expect_equal(sup$p[1], shapiro.test(resid(fit))$p.value)
  bp <- nrow(dd) * summary(lm(resid(fit)^2 ~ model.matrix(fit)[, -1]))$r.squared
  expect_equal(sup$stat[2], bp)
  expect_setequal(names(r$save), c("pred_ansiedad_post", "cook_ansiedad_post"))
  ok <- !is.na(r$save$cook_ansiedad_post$values)
  expect_equal(r$save$cook_ansiedad_post$values[ok], unname(cooks.distance(fit)))
  html <- as.character(render_results(r))
  expect_match(html, "Ansiedad (pre) \u00d7 grupo: Tratamiento", fixed = TRUE)
  expect_equal(sum(vapply(r$items, function(it) it$type == "plot", TRUE)), 3)
  expect_equal(report_item(r)$type, "report")
})
