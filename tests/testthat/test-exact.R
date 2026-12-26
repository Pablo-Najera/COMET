tab_of <- function(r, title) {
  Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data
}

test_that("sin empates, el p exacto coincide con wilcox.test(exact = TRUE)", {
  set.seed(1); x <- rnorm(14); y <- rnorm(11) + 0.6
  for (alt in c("two.sided", "greater", "less")) {
    expect_equal(ranksum_test(x, y, alt)$p, wilcox.test(x, y, alternative = alt, exact = TRUE)$p.value)
    expect_equal(ranksum_test(y, x, alt)$p, wilcox.test(y, x, alternative = alt, exact = TRUE)$p.value)
    expect_equal(signrank_test(x - 0.3, alt)$p, wilcox.test(x, mu = 0.3, alternative = alt, exact = TRUE)$p.value)
  }
  expect_equal(ranksum_test(x, y)$stat, unname(wilcox.test(x, y)$statistic))
  expect_equal(signrank_test(x)$stat, unname(wilcox.test(x)$statistic))
})

test_that("con empates, el p exacto coincide con la enumeraci\u00f3n completa de las permutaciones", {
  x <- c(1, 2, 2, 3, 3, 4, 5, 5); y <- c(3, 4, 4, 5, 5, 5, 2)
  r <- rank(c(x, y)); m <- length(x)
  sums <- combn(length(r), m, function(i) sum(r[i]))
  t <- sum(r[seq_len(m)]); mu <- m * mean(r)
  expect_equal(ranksum_test(x, y)$p, mean(abs(sums - mu) >= abs(t - mu) - 1e-9))
  expect_equal(ranksum_test(x, y, "less")$p, mean(sums <= t + 1e-9))
  expect_equal(ranksum_test(x, y, "greater")$p, mean(sums >= t - 1e-9))
  d <- c(1, -1, 2, 2, -2, 3, 3, -1, 4, 1, 0, 2)
  dd <- d[d != 0]; rr <- rank(abs(dd))
  signs <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), length(rr))))
  V <- as.vector(signs %*% rr); v <- sum(rr[dd > 0]); muv <- sum(rr) / 2
  expect_equal(signrank_test(d)$p, mean(abs(V - muv) >= abs(v - muv) - 1e-9))
  expect_equal(signrank_test(d, "greater")$p, mean(V >= v - 1e-9))
})

test_that("p exactos como coin (distribution = 'exact')", {
  skip_if_not_installed("coin")
  set.seed(3)
  x <- sample(1:5, 25, TRUE); y <- sample(2:6, 20, TRUE)
  g <- factor(rep(c("a", "b"), c(25, 20)))
  for (alt in c("two.sided", "less", "greater")) {
    cw <- coin::wilcox_test(c(x, y) ~ g, distribution = "exact", alternative = alt)
    expect_equal(ranksum_test(x, y, alt)$p, as.numeric(coin::pvalue(cw)), tolerance = 1e-6)
  }
  a <- sample(1:7, 30, TRUE); b <- sample(1:7, 30, TRUE)
  for (alt in c("two.sided", "less", "greater")) {
    cs <- coin::wilcoxsign_test(a ~ b, distribution = "exact", zero.method = "Wilcoxon", alternative = alt)
    expect_equal(signrank_test(a - b, alt)$p, as.numeric(coin::pvalue(cs)), tolerance = 1e-6)
  }
})

test_that("Monte Carlo: reproducible, cerca del exacto y con un IC que lo contiene", {
  set.seed(5); x <- sample(1:5, 40, TRUE); y <- sample(1:5, 35, TRUE)
  ex <- ranksum_test(x, y)
  old <- exact_limits
  assignInNamespace("exact_limits", list(ops = 0, mem = 0), "comet")
  on.exit(assignInNamespace("exact_limits", old, "comet"))
  pc7 <- perm_control(list(perm_n = 20000, perm_seed = 7)); mc1 <- ranksum_test(x, y, pc = pc7); mc2 <- ranksum_test(x, y, pc = pc7)
  expect_equal(mc1$method, "montecarlo")
  expect_identical(mc1$p, mc2$p)
  expect_true(mc1$p_ci[1] <= ex$p && ex$p <= mc1$p_ci[2])
  sr <- signrank_test(x - 3, pc = perm_control(list(perm_n = 20000)))
  assignInNamespace("exact_limits", old, "comet")
  expect_lt(abs(sr$p - signrank_test(x - 3)$p), 0.02)
  # Kruskal-Wallis, Dunn, Friedman y Durbin-Conover: cerca de los asintóticos con muestras grandes.
  set.seed(6); yk <- rnorm(300); gk <- rep(letters[1:3], 100); yk[gk == "c"] <- yk[gk == "c"] + 0.3
  kp <- kruskal_perm(yk, gk, perm_control(list(perm_n = 20000)))
  expect_lt(abs(kp$p - kruskal.test(yk, factor(gk))$p.value), 0.01)
  expect_equal(kp$pair_p, dunn_test(yk, gk)$p, tolerance = 0.05)
  Y <- matrix(rnorm(600), 200); Y[, 3] <- Y[, 3] + 0.2
  fp <- friedman_perm(Y, perm_control(list(perm_n = 20000)))
  expect_lt(abs(fp$p - friedman.test(Y)$p.value), 0.01)
  expect_equal(fp$pair_p, conover_friedman(Y, 1:3)$p, tolerance = 0.05)
})

test_that("McNemar mid-p, Fisher mid-p y Newcombe", {
  # mid-p = p exacto menos la probabilidad del resultado observado (bilateral).
  expect_equal(mcnemar_midp(3, 11), binom.test(3, 14)$p.value - dbinom(3, 14, 0.5))
  tb <- matrix(c(3, 1, 1, 3), 2)
  d <- dhyper(0:4, 4, 4, 4); dx <- dhyper(3, 4, 4, 4)
  expect_equal(fisher_midp(tb)$p, sum(d[d < dx * (1 - 1e-7)]) + 0.5 * sum(d[abs(d - dx) < 1e-12]))
  expect_equal(fisher_midp(tb)$p, fisher.test(tb)$p.value - dx, tolerance = 1e-12)
  # Newcombe (1998), ejemplo (a): 56/70 frente a 48/80, método 10.
  expect_equal(newcombe_ci(56, 70, 48, 80, qnorm(.975)), c(0.0524, 0.3339), tolerance = 2e-3)
  # Diferencia de riesgos con IC de Newcombe en la tabla de contingencia.
  d <- data.frame(f = rep(c("a", "b"), c(70, 80)), y = c(rep(c("s", "n"), c(56, 14)), rep(c("s", "n"), c(48, 32))))
  ds <- comet_dataset(d, "nw")
  for (v in names(d)) ds <- set_measure(ds, v, "nominal")
  r <- run_analysis("chisq_ind", ds, list(rows = "f", cols = "y", or = FALSE, rd = TRUE))
  rk <- attr(tab_of(r, "Estimaci\u00f3n del riesgo"), "values")
  expect_equal(c(rk$low, rk$high), newcombe_ci(14, 70, 32, 80, qnorm(.975)))
})

test_that("Benjamini-Hochberg y Benjamini-Yekutieli en post hoc y correlaciones", {
  ds <- example_dataset()
  r <- run_analysis("anova", ds, list(dv = "edad", between = "satisfaccion", posthoc_terms = "satisfaccion",
                                      ph_holm = TRUE, ph_bh = TRUE, ph_by = TRUE, ph_none = TRUE))
  ph <- tab_of(r, "Comparaciones post hoc")
  expect_equal(ph$p_bh, p.adjust(ph$p_none, "BH"))
  expect_equal(ph$p_by, p.adjust(ph$p_none, "BY"))
  vars <- c("edad", "ansiedad_pre", "ansiedad_post", "satisfaccion")
  r0 <- run_analysis("correlation", ds, list(vars = vars[1:3], p_adjust = "none"))
  r1 <- run_analysis("correlation", ds, list(vars = vars[1:3], p_adjust = "bh"))
  p0 <- vapply(attr(r0$items[[2]]$data, "values"), function(v) v[["p"]], 0)
  p1 <- vapply(attr(r1$items[[2]]$data, "values"), function(v) v[["p"]], 0)
  expect_equal(p1, p.adjust(p0, "BH"))
})

test_that("las referencias de los nuevos procedimientos aparecen en el informe", {
  k <- analysis_references("ttest_ind", list(welch = TRUE, student = TRUE, mann_whitney = TRUE))$methods
  expect_true(all(c("delacre2017", "hothorn2006", "streitberg1986") %in% k))
  k <- analysis_references("anova", list(kruskal = TRUE, posthoc_terms = "g", ph_bh = TRUE))$methods
  expect_true(all(c("phipson2010", "benjamini1995") %in% k))
  k <- analysis_references("mcnemar", list(midp = TRUE))$methods
  expect_true("fagerland2013" %in% k)
})

test_that("Dunn y Durbin-Conover: p de Monte Carlo, Holm sobre ellos y p asint\u00f3tico aparte", {
  ds <- example_dataset()
  d <- analysis_data(ds); d <- d[!is.na(d$edad) & !is.na(d$satisfaccion), ]
  r <- run_analysis("anova", ds, list(dv = "edad", between = "satisfaccion", posthoc_terms = "satisfaccion",
                                      ph_dunn = TRUE, p_asymptotic = TRUE, perm_n = 5000, perm_seed = 11))
  dn <- tab_of(r, "Dunn: satisfaccion")
  kp <- kruskal_perm(d$edad, d$satisfaccion, perm_control(list(perm_n = 5000, perm_seed = 11)))
  expect_equal(dn$p, kp$pair_p)
  expect_equal(dn$p_holm, p.adjust(kp$pair_p, "holm"))
  expect_equal(dn$p_asym, dunn_test(d$edad, d$satisfaccion)$p)
  set.seed(2); Y <- matrix(sample(1:5, 90, TRUE), 30)
  dd <- comet_dataset(as.data.frame(Y), "f")
  r2 <- run_analysis("anova", dd, list(dv = c("V1", "V2", "V3"), friedman = TRUE, posthoc_terms = "Medida", ph_conover = TRUE))
  cv <- Filter(function(it) it$type == "table" && startsWith(it$title %||% "", "Durbin-Conover"), r2$items)[[1]]$data
  expect_equal(cv$p, friedman_perm(Y)$pair_p)
})
