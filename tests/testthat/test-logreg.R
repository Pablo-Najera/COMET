vals <- function(r, title) attr(Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data, "values")

test_that("binaria: coeficientes como glm; pseudo-R\u00b2 y Hosmer-Lemeshow como performance", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("logreg", ds, list(dv = "grupo", block1 = c("ansiedad_pre", "ansiedad_post", "sexo"), ic = TRUE))
  dd <- d[stats::complete.cases(d[c("grupo", "ansiedad_pre", "ansiedad_post", "sexo")]), ]
  fit <- eval(bquote(glm(grupo ~ ansiedad_pre + ansiedad_post + sexo, binomial, .(dd))))
  sm <- summary(fit)$coefficients
  ct <- vals(r, "Coeficientes")
  expect_equal(ct$B, unname(coef(fit)), tolerance = 1e-6)
  expect_equal(ct$se, unname(sm[, 2]), tolerance = 1e-6)
  expect_equal(ct$p, unname(sm[, 4]), tolerance = 1e-6)
  # IC por verosimilitud perfilada (por defecto), como confint() de glm; Wald como opci\u00f3n.
  ci <- suppressMessages(confint(fit))
  expect_equal(ct$low, unname(ci[, 1]), tolerance = 1e-4)
  expect_equal(ct$high, unname(ci[, 2]), tolerance = 1e-4)
  rw <- run_analysis("logreg", ds, list(dv = "grupo", block1 = c("ansiedad_pre", "ansiedad_post", "sexo"), ci_method = "wald"))
  cw <- vals(rw, "Coeficientes")
  expect_equal(cw$low, unname(confint.default(fit)[, 1]), tolerance = 1e-6)
  fv <- vals(r, "Ajuste del modelo")
  ms <- Filter(function(it) it$type == "table" && identical(it$title, "Ajuste del modelo"), r$items)[[1]]$data
  expect_equal(ms$m2ll, deviance(fit), tolerance = 1e-6)
  expect_equal(ms$chi, fit$null.deviance - fit$deviance, tolerance = 1e-6)
  expect_equal(ms$aic, AIC(fit), tolerance = 1e-6)
  expect_equal(ms$bic, BIC(fit), tolerance = 1e-6)
  expect_equal(ms$mcfadden, unname(performance::r2_mcfadden(fit)$R2), tolerance = 1e-6)
  expect_equal(ms$nagelkerke, unname(performance::r2_nagelkerke(fit)), tolerance = 1e-6)
  expect_equal(ms$coxsnell, unname(performance::r2_coxsnell(fit)), tolerance = 1e-6)
  expect_equal(ms$tjur, unname(performance::r2_tjur(fit)), tolerance = 1e-6)
  sup <- Filter(function(it) it$type == "table" && identical(it$title, "Comprobaci\u00f3n de supuestos"), r$items)[[1]]$data
  hl <- performance::performance_hosmer(fit)
  expect_equal(sup$stat[1], hl$chisq, tolerance = 1e-6)
  expect_equal(sup$p[1], hl$p.value, tolerance = 1e-6)
  # AUC por comparación de todos los pares.
  cl <- vals(r, "Tabla de clasificaci\u00f3n")
  p <- fitted(fit); yy <- dd$grupo == levels(dd$grupo)[2]
  cmp <- outer(p[yy], p[!yy], ">") + 0.5 * outer(p[yy], p[!yy], "==")
  expect_equal(cl$auc[["auc"]], mean(cmp), tolerance = 1e-8)
  expect_equal(sum(diag(cl$table)), sum((p >= .5) == yy))
})

test_that("ordinal: como MASS::polr; Brant sin diferencias con datos de odds proporcionales", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("logreg", ds, list(dv = "satisfaccion", block1 = c("edad", "grupo")))
  dd <- d[stats::complete.cases(d[c("satisfaccion", "edad", "grupo")]), ]
  fit <- MASS::polr(factor(satisfaccion, ordered = TRUE) ~ edad + grupo, dd, Hess = TRUE)
  ct <- vals(r, "Coeficientes")
  expect_equal(ct$B[1:2], unname(coef(fit)), tolerance = 1e-5)
  expect_equal(ct$B[3:4], unname(fit$zeta), tolerance = 1e-5)
  # Errores típicos, z y p, también de los umbrales (hasta la 0.2.2, mal desde el segundo).
  ref <- coef(summary(fit))
  expect_equal(ct$se, unname(ref[, 2]), tolerance = 1e-4)
  expect_equal(ct$z, unname(ref[, 3]), tolerance = 1e-4)
  ci <- suppressMessages(confint(fit))
  expect_equal(ct$low[1:2], unname(ci[, 1]), tolerance = 2e-3)
  expect_equal(ct$high[1:2], unname(ci[, 2]), tolerance = 2e-3)
  ms <- Filter(function(it) it$type == "table" && identical(it$title, "Ajuste del modelo"), r$items)[[1]]$data
  expect_equal(ms$m2ll, deviance(fit), tolerance = 1e-6)
  sup <- Filter(function(it) it$type == "table" && identical(it$title, "Comprobaci\u00f3n de supuestos"), r$items)[[1]]$data
  expect_equal(nrow(sup), 3)
  # Brant: datos simulados con odds proporcionales (no se rechaza) y sin ellas (sí).
  set.seed(9); n <- 3000; x <- rnorm(n)
  y_po <- cut(x + rlogis(n), c(-Inf, -1, 1, Inf), labels = 1:3, ordered_result = TRUE)
  b1 <- brant_test(cbind(1, x), y_po)
  expect_gt(pchisq(b1$omnibus, b1$df, lower.tail = FALSE), .01)
  z <- ifelse(x + rlogis(n) > -1, 1, 0) + ifelse(3 * x + rlogis(n) > 1, 1, 0)
  b2 <- brant_test(cbind(1, x), factor(pmin(z, 2) + 1, ordered = TRUE))
  expect_lt(pchisq(b2$omnibus, b2$df, lower.tail = FALSE), .001)
})

test_that("multinomial: con dos categor\u00edas equivale a la binaria; las proporciones ajustadas cuadran", {
  set.seed(2)
  n <- 300
  d <- data.frame(x = rnorm(n), g = sample(c("a", "b"), n, TRUE))
  eta1 <- 0.5 + d$x; eta2 <- -0.3 - 0.8 * d$x + (d$g == "b")
  pr <- cbind(1, exp(eta1), exp(eta2)); pr <- pr / rowSums(pr)
  d$y <- c("r", "s", "t")[apply(pr, 1, function(p) sample(3, 1, prob = p))]
  ds <- comet_dataset(d, "m")
  ds <- set_measure(set_measure(ds, "y", "nominal"), "g", "nominal")
  X <- cbind(1, d$x, d$g == "b")
  f2 <- multinom_fit(X[d$y != "t", ], factor(d$y[d$y != "t"]), "r")
  g2 <- glm(I(y == "s") ~ x + g, binomial, d[d$y != "t", ])
  expect_equal(unname(f2$B[, 1]), unname(coef(g2)), tolerance = 1e-6)
  expect_equal(unname(sqrt(diag(f2$V))), unname(sqrt(diag(vcov(g2)))), tolerance = 1e-5)
  # Perfil de verosimilitud del multinomial = el de la binaria.
  sub <- d$y != "t"
  ci2 <- t(vapply(1:3, function(j) profile_ci(profile_llp("multinomial", X[sub, ], factor(d$y[sub]), j, ref = "r", fit = f2),
                                             f2$B[j, 1], sqrt(f2$V[j, j]), f2$ll, .95), c(0, 0)))
  expect_equal(ci2, unname(suppressMessages(confint(g2))), tolerance = 1e-4)
  r <- run_analysis("logreg", ds, list(dv = "y", block1 = c("x", "g")))
  fit <- attr(Filter(function(it) it$type == "table" && identical(it$title, "Ajuste del modelo"), r$items)[[1]]$data, "values")$fits[[1]]
  expect_equal(unname(colMeans(fit$probs)), as.vector(prop.table(table(d$y))), tolerance = 1e-8)
  ct <- vals(r, "Coeficientes")
  expect_equal(nrow(ct), 6)
  # Gradiente nulo en la solución (máximo de verosimilitud).
  Xf <- cbind(1, d$x, as.numeric(d$g == "b"))
  Y <- sapply(c("s", "t"), function(l) as.numeric(d$y == l))
  expect_lt(max(abs(crossprod(Xf, Y - fit$probs[, 2:3]))), 1e-6)
})

test_that("bloques, guardar y gr\u00e1fico ROC", {
  ds <- example_dataset()
  r <- run_analysis("logreg", ds, list(dv = "grupo", block1 = "ansiedad_pre", block2 = "ansiedad_post", lrt = TRUE,
                                       save_prob = TRUE, save_class = TRUE, plot_roc = TRUE, apa_report = TRUE))
  ms <- Filter(function(it) it$type == "table" && identical(it$title, "Ajuste del modelo"), r$items)[[1]]$data
  d <- analysis_data(ds); dd <- d[stats::complete.cases(d[c("grupo", "ansiedad_pre", "ansiedad_post")]), ]
  m1 <- glm(grupo ~ ansiedad_pre, binomial, dd); m2 <- glm(grupo ~ ansiedad_pre + ansiedad_post, binomial, dd)
  expect_equal(ms$dchi[2], deviance(m1) - deviance(m2), tolerance = 1e-6)
  expect_setequal(names(r$save), c("prob_grupo", "pred_grupo"))
  expect_equal(sum(vapply(r$items, function(it) it$type == "plot", TRUE)), 1)
  expect_equal(report_item(r)$type, "report")
})

test_that("multinomial: los IC por verosimilitud perfilada son finitos y cercanos a Wald con efectos peque\u00f1os", {
  base <- example_dataset(); d <- analysis_data(base)
  d$nivel <- factor(cut(d$edad, c(-Inf, 19, 22, Inf), labels = c("bajo", "medio", "alto")))
  ds <- comet_dataset(d[setdiff(names(d), "id")], "x")
  r <- run_analysis("logreg", ds, list(dv = "nivel", block1 = "ansiedad_post"))
  ct <- Filter(function(it) it$type == "table" && identical(it$title, "Coeficientes"), r$items)[[1]]
  v <- attr(ct$data, "values")
  expect_true(all(is.finite(c(v$low, v$high))))
  w_lo <- v$B - qnorm(.975) * v$se
  expect_lt(max(abs(v$low - w_lo) / v$se), .3)
})
