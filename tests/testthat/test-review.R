tab_of <- function(r, title) Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data

test_that("Kruskal-Wallis y Friedman exactos por enumeraci\u00f3n (casos con soluci\u00f3n conocida)", {
  # Con dos grupos, Kruskal-Wallis exacto = Mann-Whitney exacto bilateral.
  x <- c(1.2, 3.4, 2.2, 5.1, 4.4); y <- c(6.3, 2.9, 7.7, 8.1, 5.5, 6.9)
  kp <- kruskal_perm(c(x, y), rep(c("a", "b"), c(5, 6)), perm_control(list()))
  expect_equal(kp$method, "exact")
  expect_equal(kp$p, wilcox.test(x, y, exact = TRUE)$p.value)
  # Con dos condiciones y sin empates, Friedman exacto = prueba de los signos exacta.
  set.seed(4); Y <- cbind(rnorm(9), rnorm(9) + .8)
  fp <- friedman_perm(Y, perm_control(list()))
  expect_equal(fp$method, "exact")
  expect_equal(fp$p, binom.test(sum(Y[, 2] > Y[, 1]), 9)$p.value)
  # Método elegido: Monte Carlo a petición; exacto inviable -> Monte Carlo con aviso.
  expect_equal(kruskal_perm(c(x, y), rep(c("a", "b"), c(5, 6)), perm_control(list(p_method = "montecarlo")))$method, "montecarlo")
  big <- kruskal_perm(rnorm(90), rep(1:3, 30), perm_control(list(p_method = "exact", perm_n = 2000)))
  expect_equal(big$method, "montecarlo"); expect_true(big$fallback)
  expect_equal(ranksum_test(x, y, pc = perm_control(list(p_method = "montecarlo")))$method, "montecarlo")
  # IC del p de Monte Carlo con el nivel elegido.
  w <- kruskal_perm(rnorm(60), rep(1:3, 20), perm_control(list(mc_ci_level = 90, perm_n = 2000)))
  b <- round(w$p * 2001 - 1)
  expect_equal(w$p_ci, as.numeric(binom.test(b, 2000, conf.level = .9)$conf.int))
})

test_that("Fisher mid-p en tablas r x c: enumeraci\u00f3n completa y Monte Carlo", {
  tb <- matrix(c(3, 1, 2, 0, 4, 3), 2)
  ex <- fisher_midp(tb, perm_control(list()))
  expect_equal(ex$method, "exact")
  # La parte exacta coincide con fisher.test: p de Fisher = p mid + mitad de las igual de probables.
  mc <- fisher_midp(tb, perm_control(list(p_method = "montecarlo", perm_n = 50000)))
  expect_lt(abs(mc$p - ex$p), .01)
  expect_lte(ex$p, fisher.test(tb)$p.value)
})

test_that("Wilcoxon con el m\u00e9todo de Pratt", {
  d <- c(0, 0, 1, -2, 3, 4, 5, -1, 2, 6)
  pr <- signrank_test(d, pc = perm_control(list(zero_method = "pratt")))
  r <- rank(abs(d)); keep <- d != 0
  expect_equal(pr$stat, sum(r[keep][d[keep] > 0]))
  signs <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), sum(keep))))
  V <- as.vector(signs %*% r[keep]); mu <- sum(r[keep]) / 2
  expect_equal(pr$p, mean(abs(V - mu) >= abs(pr$stat - mu) - 1e-9))
  skip_if_not_installed("coin")
  cs <- coin::wilcoxsign_test(d ~ rep(0, length(d)), distribution = "exact", zero.method = "Pratt")
  expect_equal(pr$p, as.numeric(coin::pvalue(cs)), tolerance = 1e-6)
})

test_that("Spearman y Kendall: p exacto (como cor.test sin empates) y IC de Bonett y Wright", {
  x <- c(2.1, 3.5, 1.2, 4.8, 3.9, 5.5, 0.7); y <- c(1.9, 2.5, 2.2, 4.1, 5.2, 4.9, 1.1)
  pc <- perm_control(list())
  s <- cor_pair(x, y, method = "spearman", pc = pc)
  expect_equal(s[["p"]], cor.test(x, y, method = "spearman", exact = TRUE)$p.value, tolerance = 1e-6)
  k <- cor_pair(x, y, method = "kendall", pc = pc)
  expect_equal(k[["p"]], cor.test(x, y, method = "kendall", exact = TRUE)$p.value, tolerance = 1e-6)
  r <- s[["r"]]
  expect_equal(unname(s[c("low", "high")]), tanh(atanh(r) + c(-1, 1) * qnorm(.975) * sqrt((1 + r^2 / 2) / (7 - 3))))
})

test_that("umbrales de la regresi\u00f3n ordinal: IC por verosimilitud perfilada", {
  set.seed(3)
  x <- rnorm(150); y <- cut(x + rlogis(150), c(-Inf, -1, 0.5, Inf), labels = c("b", "m", "a"))
  X <- cbind(1, x)
  f <- ordinal_fit(X, factor(y, ordered = TRUE), "logit")
  for (j in 1:2) {
    llp <- ordinal_threshold_llp(X, factor(y, ordered = TRUE), j, "logit", f)
    expect_equal(llp(f$zeta[[j]]), f$ll, tolerance = 1e-6)
    ci <- profile_ci(llp, f$zeta[[j]], sqrt(f$V[1 + j, 1 + j]), f$ll, .95)
    for (b in ci) expect_equal(2 * (f$ll - llp(b)), qchisq(.95, 1), tolerance = 1e-4)
  }
})

test_that("\u00edndice D: los empates en el l\u00edmite no dependen del orden de las filas", {
  set.seed(1)
  X <- matrix(sample(1:5, 300, TRUE), 60)
  tot <- rowSums(X)
  eg <- extreme_groups(tot)
  expect_equal(sum(eg$high), .27 * 60); expect_equal(sum(eg$low), .27 * 60)
  o <- sample(60)
  eg2 <- extreme_groups(tot[o])
  expect_equal(group_mean(X[o, ], eg2$high) - group_mean(X[o, ], eg2$low), group_mean(X, eg$high) - group_mean(X, eg$low))
})

test_that("d_av con IC BCa como boot::boot.ci", {
  skip_if_not_installed("boot")
  set.seed(8); x <- rnorm(30, 10, 2); y <- x - rnorm(30, 1, 1.5)
  v <- d_av(x, y, .95, "two.sided")
  est <- function(d, i) mean(d$x[i] - d$y[i]) / ((sd(d$x[i]) + sd(d$y[i])) / 2)
  bt <- with_seed(20261128, boot::boot(data.frame(x = x, y = y), est, R = 5000))
  ci <- boot::boot.ci(bt, conf = .95, type = "bca")$bca[4:5]
  expect_equal(unname(v[c("low", "high")]), ci, tolerance = .02)
})

test_that("barras intra-sujetos de Cousineau-Morey en el gr\u00e1fico del ANOVA", {
  set.seed(2)
  n <- 20; Y <- cbind(t1 = rnorm(n, 10), t2 = rnorm(n, 11), t3 = rnorm(n, 12)) + rnorm(n, 0, 3)
  ds <- comet_dataset(as.data.frame(Y), "rm")
  r <- run_analysis("anova", ds, list(dv = c("t1", "t2", "t3"), plot_means = TRUE, plot_error = "ci"))
  pl <- Filter(function(it) it$type == "plot", r$items)[[1]]
  expect_match(pl$note, "Cousineau-Morey", fixed = TRUE)
  # Cálculo directo: normalizar por caso y corregir por sqrt(J / (J - 1)).
  Z <- Y - rowMeans(Y) + mean(Y)
  half <- qt(.975, n - 1) * apply(Z, 2, sd) / sqrt(n) * sqrt(3 / 2)
  d <- pl$values
  expect_equal(unname(d$high - d$m), unname(half), tolerance = 1e-8)
})

test_that("AUC de DeLong, le Cessie-van Houwelingen, \u03b2 de ficticias y Durbin-Watson", {
  set.seed(5); p <- runif(40); y <- rbinom(40, 1, p)
  a <- auc_delong(p, y)
  pos <- p[y == 1]; neg <- p[y == 0]
  psi <- outer(pos, neg, function(a, b) (a > b) + .5 * (a == b))
  v10 <- rowMeans(psi); v01 <- colMeans(psi)
  expect_equal(a[["auc"]], mean(psi))
  expect_equal(a[["se"]], sqrt(var(v10) / length(pos) + var(v01) / length(neg)))
  # le Cessie-van Houwelingen: formula de rms::residuals.lrm(type = "gof").
  x <- rnorm(40); fit <- glm(y ~ x, binomial); P <- fitted(fit); X <- cbind(1, x)
  lc <- lecessie_test(X, y, P)
  wt <- P * (1 - P); zz <- lm.wfit(X, 1 - 2 * P, wt)
  expect_equal(lc[["z"]], (sum((y - P)^2) - sum(wt)) / sqrt(sum(zz$residuals^2 * wt)))
  expect_true(lc[["p"]] > 0 && lc[["p"]] <= 1)
  ds <- example_dataset()
  r <- run_analysis("logreg", ds, list(dv = "grupo", block1 = c("ansiedad_pre", "edad")))
  sup <- tab_of(r, "Comprobaci\u00f3n de supuestos")
  expect_true(any(grepl("le Cessie", sup[[1]])))
  rl <- run_analysis("linreg", ds, list(dv = "ansiedad_post", block1 = "ansiedad_pre"))
  sl <- tab_of(rl, "Comprobaci\u00f3n de supuestos")
  expect_false(any(grepl("Durbin", sl[[1]])))
})

test_that("IC de \u03c9\u00b2: contiene la estimaci\u00f3n, tambi\u00e9n con medidas repetidas", {
  ci0 <- es_ci(0, 2, 60, .95, F_obs = .5, omega = list(mse = 1, D = 61))
  expect_equal(ci0[1], 0)
  # Un factor entre grupos: lambda / (lambda + N), como antes.
  expect_equal(es_ci(.1, 2, 60, .95, F_obs = 4, omega = list(mse = 1, D = 61)), es_ci(.1, 2, 60, .95, F_obs = 4))
  ds <- example_dataset()
  for (dv in list(c("ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"), "ansiedad_post")) {
    r <- run_analysis("anova", ds, list(dv = dv, between = "grupo", es_omegap = TRUE, es_omega = TRUE, es_ci = TRUE))
    for (it in Filter(function(it) it$type == "table", r$items)) for (col in intersect(c("omega2p", "omega2"), names(it$data))) {
      for (cell in it$data[[col]]) if (is.character(cell) && grepl("\\[", cell)) {
        v <- as.numeric(sub(",", ".", sub("^,", "0,", regmatches(cell, gregexpr("[0-9]*[.,][0-9]+", cell))[[1]])))
        if (length(v) == 3) expect_true(v[2] <= v[1] + 1e-8 && v[1] <= v[3] + 1e-8, info = cell)
      }
    }
  }
})

test_that("kappa de Fleiss y alfa de Krippendorff con IC bootstrap", {
  set.seed(6)
  truth <- sample(1:3, 40, TRUE)
  R <- sapply(1:4, function(j) ifelse(runif(40) < .75, truth, sample(1:3, 40, TRUE)))
  d <- as.data.frame(R); names(d) <- paste0("j", 1:4)
  ds <- comet_dataset(d, "jueces")
  for (v in names(d)) ds <- set_measure(ds, v, "nominal")
  r <- run_analysis("agreement", ds, list(raters = names(d), fleiss = TRUE, kripp = TRUE))
  tb <- attr(tab_of(r, "Acuerdo entre jueces"), "values")
  i <- grep("Fleiss|Krippendorff", tb$coef)
  expect_true(all(tb$low[i] < tb$value[i] & tb$value[i] < tb$high[i]))
})
