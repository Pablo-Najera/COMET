tbl <- function(r, title) Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data

test_that("binomial: p, IC de Clopper-Pearson y de Wilson, h", {
  ds <- example_dataset()
  x <- stats::na.omit(analysis_data(ds)$sexo)
  k <- sum(x == "Mujer"); n <- length(x)
  r <- run_analysis("binomial", ds, list(vars = "sexo", p0 = 0.4, alternative = "greater", ci_method = "clopper"))
  v <- attr(tbl(r, "Prueba binomial"), "values")
  bt <- binom.test(k, n, 0.4, alternative = "greater")
  expect_equal(v$p[1], bt$p.value)
  expect_equal(c(v$low[1], v$high[1]), as.numeric(bt$conf.int))
  expect_equal(v$h[1], 2 * asin(sqrt(k / n)) - 2 * asin(sqrt(0.4)))
  # Wilson, por defecto.
  r2 <- run_analysis("binomial", ds, list(vars = "sexo"))
  v2 <- attr(tbl(r2, "Prueba binomial"), "values")
  expect_equal(c(v2$low[1], v2$high[1]), as.numeric(prop.test(k, n, correct = FALSE)$conf.int))
})

test_that("bondad de ajuste: \u03c7\u00b2, proporciones personalizadas, exacta multinomial y w", {
  ds <- example_dataset()
  x <- stats::na.omit(analysis_data(ds)$satisfaccion)
  obs <- as.vector(table(x))
  r <- run_analysis("chisq_gof", ds, list(var = "satisfaccion", expected = "custom", proportions = "1; 2; 1", exact = TRUE))
  v <- attr(tbl(r, "Prueba \u03c7\u00b2 de bondad de ajuste"), "values")
  ref <- chisq.test(obs, p = c(.25, .5, .25))
  expect_equal(unname(v$chisq$statistic), unname(ref$statistic))
  expect_equal(v$chisq$p.value, ref$p.value)
  expect_equal(v$w[1], sqrt(unname(ref$statistic) / sum(obs)))
  # IC exacto de w: deja (1 ± nivel)/2 en la χ² no centrada.
  ncp <- v$w[2:3]^2 * sum(obs)
  # (con el l\u00edmite inferior en 0 cuando la \u03c7\u00b2 observada es peque\u00f1a).
  if (pchisq(unname(ref$statistic), 2) < 0.975) expect_equal(ncp[1], 0) else
    expect_equal(pchisq(unname(ref$statistic), 2, ncp[1]), 0.975, tolerance = 1e-6)
  expect_equal(pchisq(unname(ref$statistic), 2, ncp[2]), 0.025, tolerance = 1e-6)
  # Exacta multinomial con dos categorías = binomial exacta.
  expect_equal(exact_multinomial(c(7, 13), c(.5, .5))$p, binom.test(7, 20)$p.value)
  bad <- run_analysis("chisq_gof", ds, list(var = "satisfaccion", expected = "custom", proportions = "1; 2"))
  expect_equal(bad$items[[1]]$type, "error")
})

test_that("independencia: \u03c7\u00b2, Yates, Fisher, G\u00b2, lineal por lineal, V, tau-b, gamma, riesgo y Mantel-Haenszel", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("chisq_ind", ds, list(rows = "satisfaccion", cols = "grupo", lr = TRUE, fisher = TRUE, linear = TRUE,
                                          taub = TRUE, gamma = TRUE, tauc = TRUE, somers = TRUE))
  ok <- !is.na(d$satisfaccion) & !is.na(d$grupo)
  tab <- table(d$satisfaccion[ok], d$grupo[ok])
  tt <- attr(tbl(r, "Pruebas de independencia"), "values")
  ch <- chisq.test(tab, correct = FALSE)
  expect_equal(tt$stat[1], unname(ch$statistic))
  expect_equal(tt$p[1], ch$p.value)
  E <- ch$expected
  expect_equal(tt$stat[2], 2 * sum(tab * log(tab / E)))
  expect_equal(tt$p[3], fisher.test(tab)$p.value)
  xs <- as.numeric(d$satisfaccion[ok]); ys <- as.numeric(d$grupo[ok])
  expect_equal(tt$p[4], fisher_midp(tab)$p)
  expect_equal(tt$stat[5], (sum(ok) - 1) * cor(xs, ys)^2)
  es <- attr(tbl(r, "Medidas de asociaci\u00f3n"), "values")
  expect_equal(es$est[1], sqrt(unname(ch$statistic) / (sum(tab) * 1)))
  expect_equal(es$est[es$measure == "Tau-b de Kendall"], cor(xs, ys, method = "kendall"))
  # Gamma por recuento directo de pares.
  pairs <- utils::combn(sum(ok), 2)
  sgn <- sign(xs[pairs[1, ]] - xs[pairs[2, ]]) * sign(ys[pairs[1, ]] - ys[pairs[2, ]])
  expect_equal(es$est[es$measure == "Gamma"], (sum(sgn > 0) - sum(sgn < 0)) / (sum(sgn > 0) + sum(sgn < 0)))
  # 2 x 2 con riesgo y Yates; capas con Mantel-Haenszel.
  r2 <- run_analysis("chisq_ind", ds, list(rows = "grupo", cols = "sexo", yates = TRUE, phi = TRUE, or = TRUE, rr = TRUE, rd = TRUE))
  ok2 <- !is.na(d$grupo) & !is.na(d$sexo)
  t2 <- table(d$grupo[ok2], d$sexo[ok2])
  tt2 <- attr(tbl(r2, "Pruebas de independencia"), "values")
  expect_equal(tt2$stat[2], unname(chisq.test(t2)$statistic))
  rk <- attr(tbl(r2, "Estimaci\u00f3n del riesgo"), "values")
  a <- unclass(t2)
  expect_equal(rk$est[1], a[1, 1] * a[2, 2] / (a[1, 2] * a[2, 1]))
  expect_equal(rk$est[2], (a[1, 1] / sum(a[1, ])) / (a[2, 1] / sum(a[2, ])))
  r3 <- run_analysis("chisq_ind", ds, list(rows = "grupo", cols = "sexo", layers = "satisfaccion", mh = TRUE))
  mh <- attr(tbl(r3, "Mantel-Haenszel"), "values")
  ok3 <- ok2 & !is.na(d$satisfaccion)
  ref <- mantelhaen.test(table(d$grupo[ok3], d$sexo[ok3], d$satisfaccion[ok3]), correct = FALSE)
  expect_equal(mh$p.value, ref$p.value)
  expect_equal(unname(mh$estimate), unname(ref$estimate))
})

test_that("McNemar, exacta, Bowker y Q de Cochran", {
  set.seed(4)
  d <- data.frame(pre = sample(c("s\u00ed", "no"), 60, TRUE), post = sample(c("s\u00ed", "no"), 60, TRUE),
                  seg = sample(c("s\u00ed", "no"), 60, TRUE), a = sample(c("x", "y", "z"), 60, TRUE), b = sample(c("x", "y", "z"), 60, TRUE))
  ds <- comet_dataset(d, "mc")
  for (v in names(d)) ds <- set_measure(ds, v, "nominal")
  r <- run_analysis("mcnemar", ds, list(vars = c("pre", "post"), chisq = TRUE, correct = TRUE, exact = TRUE))
  tt <- tbl(r, "Prueba de McNemar")
  lv <- freq_levels(analysis_data(ds)$pre)
  tab <- table(factor(d$pre, lv), factor(d$post, lv))
  # Orden: mid-p (por defecto), exacta, \u03c7\u00b2 sin y con correcci\u00f3n.
  expect_equal(tt$p[1], mcnemar_midp(tab[1, 2], tab[2, 1]))
  expect_equal(tt$p[2], binom.test(tab[1, 2], tab[1, 2] + tab[2, 1])$p.value)
  expect_equal(tt$stat[3], unname(mcnemar.test(tab, correct = FALSE)$statistic))
  expect_equal(tt$p[4], mcnemar.test(tab, correct = TRUE)$p.value)
  rb <- run_analysis("mcnemar", ds, list(vars = c("a", "b")))
  tb <- table(factor(d$a, c("x", "y", "z")), factor(d$b, c("x", "y", "z")))
  expect_equal(tbl(rb, "Prueba de simetr\u00eda")$p, mcnemar.test(tb)$p.value)
  # Q de Cochran con dos variables = McNemar sin corrección; con tres, la fórmula.
  q3 <- run_analysis("mcnemar", ds, list(vars = c("pre", "post", "seg")))
  expect_equal(tbl(q3, "Prueba de Cochran")$df, 2)
  X <- sapply(d[c("pre", "post")], function(v) as.numeric(v == lv[1]))
  k <- 2; Cj <- colSums(X); Ri <- rowSums(X); N <- sum(X)
  expect_equal((k - 1) * (k * sum(Cj^2) - N^2) / (k * N - sum(Ri^2)), unname(mcnemar.test(tab, correct = FALSE)$statistic))
  bad <- run_analysis("mcnemar", ds, list(vars = c("pre", "a")))
  expect_equal(bad$items[[1]]$type, "error")
})

test_that("la tabla de contingencia conserva las marginales de las filas con cualquier casilla", {
  tab <- table(c("a", "a", "b", "b", "b", "a"), c("x", "y", "x", "x", "y", "y"))
  s <- list(decimals = 2)
  # Solo residuos: se añaden los recuentos para no perder las marginales.
  t1 <- contingency_table(tab, "R", "C", "adj", "t", "es", s)
  expect_equal(unlist(t1$data$total), c("3", "", "3", "", "6"))
  # Esperadas y % de columna también tienen marginal (como SPSS).
  t2 <- contingency_table(tab, "R", "C", c("expected", "col"), "t", "es", s)
  expect_equal(unlist(t2$data$total)[1:2], c("3.00", "50.0\u00a0%"))
})
