# Versión 0.1.11: propuestas de la revisión estadística (E1-E12), cada una
# validada contra su referencia.

v11_tab <- function(r, title, values = TRUE) {
  it <- Filter(function(it) it$type == "table" && grepl(title, localize(it$title, "es")), r$items)
  if (!length(it)) return(NULL)
  v <- if (values) attr(it[[1]]$data, "values") else NULL
  if (is.null(v)) it[[1]]$data else v
}
v11_notes <- function(r) unlist(lapply(r$items, function(it) c(it$text, it$notes)))
v11_sem <- function(d, o) {
  a <- get_analysis("sem")
  o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, comet_dataset(d))))
  run_analysis("sem", d, o)
}
v11_med <- function() {
  set.seed(11); n <- 300
  x <- rnorm(n); m1 <- .5 * x + rnorm(n); m2 <- .4 * m1 + .2 * x + rnorm(n); y <- .4 * m2 + .1 * x + rnorm(n)
  data.frame(x, m1, m2, y)
}

test_that("E1 SEM: IC de Monte Carlo de los efectos indirectos, como semTools::monteCarloCI", {
  d <- v11_med()
  ref <- lavaan::sem("m1 ~ a*x\nm2 ~ b*m1\ny ~ c*m2 + x\nind := a*b*c\nab := a*b", d)
  ci <- sem_mc_ci(ref, .95, 50000, 1234)
  set.seed(1234); st <- semTools::monteCarloCI(ref, nRep = 50000)
  expect_equal(unname(ci[c("ind", "ab"), 1]), unname(st$ci.lower), tolerance = .01)
  expect_equal(unname(ci[c("ind", "ab"), 2]), unname(st$ci.upper), tolerance = .01)
  # Reproducible con la semilla; el estado aleatorio de R se restaura.
  set.seed(5); a <- runif(1); set.seed(5); invisible(sem_mc_ci(ref, .95, 1000, 1)); expect_equal(runif(1), a)
  expect_identical(sem_mc_ci(ref, .95, 2000, 7), sem_mc_ci(ref, .95, 2000, 7))
  # En el análisis: por defecto Monte Carlo (asimétrico); con «delta», est ± z · ET.
  o <- list(observed = c("x", "m1", "m2", "y"), exogenous = "x", endogenous = c("m1", "m2", "y"),
            paths = list(list(from = "x", to = "m1"), list(from = "m1", to = "m2"), list(from = "m2", to = "y"), list(from = "x", to = "y")))
  r <- v11_sem(d, o)
  expect_true(any(grepl("IC de Monte Carlo \\(20000 simulaciones", v11_notes(r))))
  ind <- v11_tab(r, "indirectos")
  k <- which(ind$label == "x \u2192 m1 \u2192 m2 \u2192 y")
  fit <- lavaan::sem("m1 ~ a*x\nm2 ~ b*m1\ny ~ c*m2 + x\nind := a*b*c", d, auto.cov.y = FALSE)
  mc <- sem_mc_ci(fit, .95, 20000, 1234)
  expect_equal(ind$ci[k], format_ci(mc["ind", 1], mc["ind", 2], 2, "es"))
  o$indirect_ci <- "delta"
  r <- v11_sem(d, o)
  ind <- v11_tab(r, "indirectos")
  pe <- lavaan::parameterEstimates(fit); pe <- pe[pe$lhs == "ind", ]
  expect_equal(ind$ci[k], format_ci(pe$ci.lower, pe$ci.upper, 2, "es"))
  expect_true(any(grepl("m\u00e9todo delta", v11_notes(r))))
})

test_that("E11 SEM: latente con un solo indicador, con nota y con la fiabilidad indicada (igual que lavaan)", {
  set.seed(3); n <- 400; f <- rnorm(n)
  d <- data.frame(x1 = f + rnorm(n, 0, .6), y = .5 * f + rnorm(n))
  o <- list(latent_scale = "first", items = "x1", factors = list(list(name = "F", items = "x1")), observed = "y", exogenous = "F", endogenous = "y",
            paths = list(list(from = "F", to = "y")))
  r <- v11_sem(d, o)
  expect_true(any(grepl("Latentes con un solo indicador: F\\. Como en lavaan", v11_notes(r))))
  o$single_rel <- .7
  r <- v11_sem(d, o)
  ref <- lavaan::sem(paste0("F =~ x1\nx1 ~~ ", signif(.3 * var(d$x1), 8), "*x1\ny ~ F"), d)
  pe <- lavaan::parameterEstimates(ref, standardized = TRUE); pe <- pe[pe$op == "~", ]
  dir <- v11_tab(r, "^Efectos directos")
  expect_equal(dir$b, pe$est, tolerance = 1e-6)
  expect_equal(dir$beta, pe$std.all, tolerance = 1e-6)
  expect_true(any(grepl("fijada en \\(1 \u2212 [.,]70\\)", v11_notes(r))))
})

test_that("E2 dimensionalidad: referencia autom\u00e1tica = media con polic\u00f3ricas y percentil 95 con Pearson", {
  ds <- example_dataset()
  items <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  base <- list(items = items, map = FALSE, ekc = FALSE, hull = FALSE, ega = FALSE, pa_reps = 20, plot_scree = FALSE)
  pa_ref <- function(o) v11_tab(run_analysis("dimensionality", ds, utils::modifyList(base, o)), "^N\u00famero de dimensiones")$crit
  expect_equal(pa_ref(list(cor_type = "polychoric")), pa_ref(list(cor_type = "polychoric", pa_crit = "mean")))
  expect_equal(pa_ref(list(cor_type = "pearson")), pa_ref(list(cor_type = "pearson", pa_crit = "p95")))
  expect_match(pa_ref(list(cor_type = "polychoric")), "media")
  expect_match(pa_ref(list(cor_type = "pearson")), "percentil 95")
})

test_that("E3 t relacionadas: d_av por defecto (diferencia / media de las DT; Lakens, 2013); d_z como opci\u00f3n", {
  set.seed(1); d <- data.frame(a = rnorm(25, 10, 2), b = rnorm(25, 11, 3))
  es <- function(o) { v <- v11_tab(run_analysis("ttest_paired", comet_dataset(d), utils::modifyList(list(vars1 = "a", vars2 = "b", es_d = TRUE, es_g = FALSE), o)),
                                   "muestras relacionadas"); v$value[1] }
  expect_equal(es(list()), (mean(d$a) - mean(d$b)) / ((sd(d$a) + sd(d$b)) / 2), tolerance = 1e-10)
  expect_equal(es(list(es_standardizer = "dz")), mean(d$a - d$b) / sd(d$a - d$b), tolerance = 1e-10)
})

test_that("E4 ANOVA con factores intra: \u03b7\u00b2G siempre, igual que afex, y en el informe APA", {
  set.seed(2); n <- 24
  d <- data.frame(id = 1:n, g = rep(1:2, each = 12), t1 = rnorm(n), t2 = rnorm(n, .4), t3 = rnorm(n, .8))
  ds <- set_measure(comet_dataset(d[-1]), "g", "nominal")
  r <- run_analysis("anova", ds, list(dv = c("t1", "t2", "t3"), between = "g", apa_report = TRUE))
  intra <- v11_tab(r, "^Efectos intra")
  shown <- v11_tab(r, "^Efectos intra", values = FALSE)
  expect_true("eta2g" %in% names(shown))
  long <- data.frame(id = factor(rep(d$id, 3)), g = factor(rep(d$g, 3)), t = factor(rep(1:3, each = n)), y = c(d$t1, d$t2, d$t3))
  ref <- suppressMessages(afex::aov_ez("id", "y", long, between = "g", within = "t", anova_table = list(es = "ges", correction = "none")))
  expect_equal(intra$eta2g[intra$effect == "Medida"], ref$anova_table["t", "ges"], tolerance = 1e-8)
  rep_txt <- paste(unlist(lapply(Filter(function(it) it$type == "report", r$items), `[[`, "text")), collapse = " ")
  expect_match(rep_txt, "\u03b7\u00b2~G~ = ")
  # Sin factores intra, el de siempre (ω²p) y sin η²G si no se pide.
  r <- run_analysis("anova", ds, list(dv = "t1", between = "g"))
  expect_false("eta2g" %in% names(v11_tab(r, "^ANOVA", values = FALSE)))
})

test_that("E5 correlaci\u00f3n: sin correcci\u00f3n por defecto (como cor.test); con BH, la columna lo dice", {
  set.seed(4); d <- data.frame(a = rnorm(30), b = rnorm(30), c = rnorm(30)); d$b <- d$b + .5 * d$a
  r <- run_analysis("correlation", comet_dataset(d), list(vars = c("a", "b", "c")))
  v <- v11_tab(r, "Correlaciones de Pearson")
  expect_equal(unname(v[[1]]["p"]), cor.test(d$a, d$b)$p.value, tolerance = 1e-12)
  r <- run_analysis("correlation", comet_dataset(d), list(vars = c("a", "b", "c"), p_adjust = "bh"))
  v <- v11_tab(r, "Correlaciones de Pearson")
  praw <- c(cor.test(d$a, d$b)$p.value, cor.test(d$a, d$c)$p.value, cor.test(d$b, d$c)$p.value)
  expect_equal(unname(v[[1]]["p"]), p.adjust(praw, "BH")[1], tolerance = 1e-12)
  html <- as.character(render_results(r))
  expect_match(html, "(BH)", fixed = TRUE)
})

test_that("E6 log\u00edstica de Firth: igual que brglm2 (AS_mean); IC por verosimilitud penalizada perfilada", {
  skip_if_not_installed("brglm2")
  set.seed(5); n <- 40
  d <- data.frame(x = rnorm(n), z = rnorm(n)); d$y <- as.numeric(d$x > 0); d$y[c(3, 7)] <- 1 - d$y[c(3, 7)]
  d$y[d$z > 1.2] <- 1
  ds <- set_measure(comet_dataset(d), "y", "nominal")
  r <- run_analysis("logreg", ds, list(dv = "y", block1 = c("x", "z"), firth = TRUE))
  co <- v11_tab(r, "^Coeficientes")
  ref <- suppressWarnings(glm(y ~ x + z, family = binomial, data = d, method = brglm2::brglmFit, type = "AS_mean", epsilon = 1e-12))
  expect_equal(co$B, unname(coef(ref)), tolerance = 1e-6)
  expect_equal(co$se, unname(sqrt(diag(vcov(ref)))), tolerance = 1e-5)
  # Límites del IC: la verosimilitud penalizada perfilada cae χ²(1; ,95) / 2
  # (perfil calculado aparte con optim).
  X <- cbind(1, d$x, d$z)
  pll <- function(b) firth_pll(X, d$y, b)$pll
  fmax <- pll(co$B)
  for (lim in c(co$low[2], co$high[2])) {
    o <- optim(co$B[c(1, 3)], function(bb) -pll(c(bb[1], lim, bb[2])), method = "BFGS", control = list(reltol = 1e-14))
    expect_equal(2 * (fmax + o$value), qchisq(.95, 1), tolerance = 1e-4)
  }
  expect_true(any(grepl("Correcci\u00f3n de Firth", v11_notes(r))))
  # Con separación completa: sin Firth, la nota la sugiere; con Firth, estimaciones finitas.
  d2 <- data.frame(x = c(-3:-1, 1:3), y = c(0, 0, 0, 1, 1, 1))
  ds2 <- set_measure(comet_dataset(d2), "y", "nominal")
  expect_true(any(grepl("posible separaci\u00f3n.*Firth", v11_notes(run_analysis("logreg", ds2, list(dv = "y", block1 = "x"))))))
  co2 <- v11_tab(run_analysis("logreg", ds2, list(dv = "y", block1 = "x", firth = TRUE)), "^Coeficientes")
  ref2 <- suppressWarnings(glm(y ~ x, family = binomial, data = d2, method = brglm2::brglmFit, type = "AS_mean", epsilon = 1e-12))
  expect_equal(co2$B, unname(coef(ref2)), tolerance = 1e-6)
})

test_that("E7 riesgo: categor\u00eda de inter\u00e9s y grupo elegibles (RR, OR y diferencia, a mano)", {
  d <- data.frame(r = c(rep(1, 30), rep(2, 30)), k = c(rep(1, 10), rep(2, 20), rep(1, 18), rep(2, 12)))
  ds <- set_measure(set_measure(comet_dataset(d), "r", "nominal"), "k", "nominal")
  risk <- function(o) v11_tab(run_analysis("chisq_ind", ds, utils::modifyList(list(rows = "r", cols = "k", or = TRUE, rr = TRUE, rd = TRUE), o)),
                              "riesgo")$est
  # a = recuentos: fila 1 (10, 20), fila 2 (18, 12).
  expect_equal(risk(list()), c((10 * 12) / (20 * 18), (10 / 30) / (18 / 30), 10 / 30 - 18 / 30))
  expect_equal(risk(list(risk_event = "2")), c((20 * 18) / (10 * 12), (20 / 30) / (12 / 30), 20 / 30 - 12 / 30))
  expect_equal(risk(list(risk_event = "2", risk_group = "2")), c((12 * 10) / (18 * 20), (12 / 30) / (20 / 30), 12 / 30 - 20 / 30))
  notes <- v11_notes(run_analysis("chisq_ind", ds, list(rows = "r", cols = "k", rr = TRUE, risk_event = "2", risk_group = "2")))
  expect_true(any(grepl("proporci\u00f3n de k = 2 en cada fila; r = 2 frente", notes)))
})

test_that("E8 V de Cram\u00e9r corregida (Bergsma, 2013), a mano", {
  set.seed(6)
  d <- data.frame(r = sample(1:3, 40, TRUE), k = sample(1:4, 40, TRUE))
  ds <- set_measure(set_measure(comet_dataset(d), "r", "nominal"), "k", "nominal")
  es <- v11_tab(run_analysis("chisq_ind", ds, list(rows = "r", cols = "k", v_corr = TRUE)), "Medidas de asociaci")
  tab <- table(d$r, d$k); n <- 40; chi <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  phi2 <- max(0, chi / n - 3 * 2 / (n - 1)); kt <- 4 - 9 / (n - 1); rt <- 3 - 4 / (n - 1)
  expect_equal(es$est[grepl("corregida", es$measure)], unname(sqrt(phi2 / min(kt - 1, rt - 1))), tolerance = 1e-12)
  expect_lt(es$est[grepl("corregida", es$measure)], es$est[es$measure == "*V* de Cram\u00e9r"])
})

test_that("E10 y E12: nota de los supuestos y cuantiles de jamovi en el manual", {
  set.seed(7); d <- data.frame(y = rnorm(20), g = rep(1:2, 10))
  r <- run_analysis("ttest_ind", set_measure(comet_dataset(d), "g", "nominal"), list(vars = "y", group = "g"))
  sup <- Filter(function(it) it$type == "table" && grepl("^Comprobaci", it$title), r$items)[[1]]
  expect_true(any(grepl("Son orientativos.*Zimmerman, 2004; Rochon et al., 2012", unlist(sup$notes))))
  expect_true(all(c("zimmerman2004", "rochon2012") %in% analysis_references("ttest_ind", r$options)$methods))
  man <- readLines(system.file("manual/es/analisis/descriptivos.md", package = "comet"), encoding = "UTF-8")
  expect_true(any(grepl("R, jamovi y Excel", man)))
})
