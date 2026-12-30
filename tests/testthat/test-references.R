# Validación con paquetes de referencia que no están en el entorno de desarrollo
# de Claude. Se ejecutan en la integración continua (GitHub Actions), que los
# instala; sin ellos, las pruebas se omiten.

tabv <- function(r, title, values = FALSE) {
  it <- Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]
  if (values) attr(it$data, "values") else it$data
}

test_that("car: ANOVA con SC de tipo III y Levene (media y mediana)", {
  skip_if_not_installed("car")
  ds <- example_dataset()
  d <- analysis_data(ds)
  d <- d[stats::complete.cases(d[c("ansiedad_post", "grupo", "sexo")]), ]
  r <- run_analysis("anova", ds, list(dv = "ansiedad_post", between = c("grupo", "sexo"), levene_center = "mean"))
  op <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(op))
  ref <- car::Anova(lm(ansiedad_post ~ grupo * sexo, d), type = 3)
  expect_equal(tabv(r, "ANOVA")$ss[1:3], ref[["Sum Sq"]][2:4], tolerance = 1e-8)
  expect_equal(tabv(r, "ANOVA")$F[1:3], ref[["F value"]][2:4], tolerance = 1e-8)
  sup <- tabv(r, "Comprobación de supuestos")
  lv <- car::leveneTest(ansiedad_post ~ grupo * sexo, d, center = mean)
  expect_equal(sup$stat[grepl("Levene", sup$check)], lv[["F value"]][1], tolerance = 1e-8)
  rt <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_post", group = "grupo", levene_center = "median"))
  lt <- car::leveneTest(ansiedad_post ~ grupo, analysis_data(ds), center = median)
  st <- tabv(rt, "Comprobación de supuestos")
  expect_equal(utils::tail(st$p, 1), lt[["Pr(>F)"]][1], tolerance = 1e-8)
})

test_that("afex: ANOVA mixto con Greenhouse-Geisser", {
  skip_if_not_installed("afex")
  set.seed(3)
  n <- 40
  d <- data.frame(id = 1:n, g = rep(c("A", "B"), each = n / 2))
  for (t in c("pre", "post")) for (k in c("x", "y", "z"))
    d[[paste0(t, "_", k)]] <- rnorm(n, 10 + (t == "post") * (d$g == "B") * 2 + (k == "z"), 2) + rnorm(n) * (k == "z")
  ds <- set_measure(comet_dataset(d, "sim"), "g", "nominal")
  cols <- c("pre_x", "pre_y", "pre_z", "post_x", "post_y", "post_z")
  r <- run_analysis("anova", ds, list(dv = cols, within = "tiempo(pre, post); tarea(x, y, z)", between = "g"))
  long <- data.frame(id = factor(rep(d$id, 6)), g = factor(rep(d$g, 6)),
                     tiempo = factor(rep(c("pre", "post"), each = 3 * n), levels = c("pre", "post")),
                     tarea = factor(rep(rep(c("x", "y", "z"), each = n), 2)), y = unlist(d[cols]))
  a <- suppressMessages(afex::aov_ez("id", "y", long, between = "g", within = c("tiempo", "tarea"),
                                     anova_table = list(correction = "GG", es = "none")))
  at <- as.data.frame(a$anova_table)
  wt <- tabv(r, "Efectos intra-sujetos")
  gg <- wt[grepl("Greenhouse", wt$corr) & !is.na(wt$F), ]
  ref <- at[c("tarea", "g:tarea", "tiempo:tarea", "g:tiempo:tarea"), ]
  expect_equal(sort(gg$F), sort(ref$F), tolerance = 1e-6)
  expect_equal(sort(gg$p), sort(ref[["Pr(>F)"]]), tolerance = 1e-6)
})

test_that("emmeans: efectos simples por parejas y contrastes de interacción (AB-CA)", {
  skip_if_not_installed("emmeans")
  set.seed(5)
  d <- data.frame(a = rep(c("a1", "a2"), each = 30), b = rep(rep(c("b1", "b2", "b3"), each = 10), 2))
  d$y <- rnorm(60, 10 + (d$a == "a2") * (d$b == "b3") * 3)
  d$y[c(3, 17, 44)] <- NA
  ds <- set_measure(set_measure(comet_dataset(d, "x"), "a", "nominal"), "b", "nominal")
  r <- run_analysis("anova", ds, list(dv = "y", between = c("a", "b"), se_factors = c("a", "b"), se_adjust = "none",
                                      se_compare_adjust = "none"))
  fit <- lm(y ~ a * b, d)
  emm <- emmeans::emmeans(fit, ~ a | b)
  pw <- as.data.frame(emmeans::contrast(emm, "pairwise", adjust = "none"))
  mine <- tabv(r, "Efectos simples (por parejas)")
  expect_true(all(vapply(abs(pw$t.ratio), function(t) any(abs(abs(mine$t) - t) < 1e-8), TRUE)))
  ic <- as.data.frame(emmeans::contrast(emmeans::emmeans(fit, ~ a * b), interaction = c("pairwise", "pairwise")))
  mic <- tabv(r, "Comparación entre efectos simples")
  expect_equal(sort(abs(mic$t)), sort(abs(ic$t.ratio)), tolerance = 1e-8)
  expect_equal(sort(mic$p), sort(ic$p.value), tolerance = 1e-8)
})

test_that("sandwich y lmtest: errores típicos HC3 y Breusch-Pagan", {
  skip_if_not_installed("sandwich")
  skip_if_not_installed("lmtest")
  ds <- example_dataset()
  d <- analysis_data(ds)
  dd <- d[stats::complete.cases(d[c("ansiedad_post", "ansiedad_pre", "grupo", "edad")]), ]
  r <- run_analysis("linreg", ds, list(dv = "ansiedad_post", block1 = c("edad", "ansiedad_pre", "grupo"), hc3 = TRUE))
  fit <- lm(ansiedad_post ~ edad + ansiedad_pre + grupo, dd)
  expect_equal(tabv(r, "Coeficientes", TRUE)$se, unname(sqrt(diag(sandwich::vcovHC(fit, type = "HC3")))), tolerance = 1e-8)
  bp <- lmtest::bptest(fit, studentize = TRUE)
  sup <- tabv(r, "Comprobación de supuestos")
  expect_equal(sup$stat[2], unname(bp$statistic), tolerance = 1e-8)
  expect_equal(sup$p[2], unname(bp$p.value), tolerance = 1e-8)
})

test_that("nnet: regresión logística multinomial", {
  skip_if_not_installed("nnet")
  set.seed(2)
  n <- 300
  d <- data.frame(x = rnorm(n), g = sample(c("a", "b"), n, TRUE))
  eta1 <- 0.5 + d$x; eta2 <- -0.3 - 0.8 * d$x + (d$g == "b")
  pr <- cbind(1, exp(eta1), exp(eta2)); pr <- pr / rowSums(pr)
  d$y <- factor(c("r", "s", "t")[apply(pr, 1, function(p) sample(3, 1, prob = p))])
  X <- cbind(1, d$x, d$g == "b")
  f <- multinom_fit(X, d$y, "r")
  m <- nnet::multinom(y ~ x + g, d, trace = FALSE, reltol = 1e-12, abstol = 1e-12)
  expect_equal(unname(t(f$B)), unname(coef(m)), tolerance = 1e-4)
  expect_equal(f$ll, as.numeric(logLik(m)), tolerance = 1e-6)
})

test_that("polycor: poliserial (dos pasos) y policórica", {
  skip_if_not_installed("polycor")
  set.seed(3)
  z <- MASS::mvrnorm(500, c(0, 0), matrix(c(1, .5, .5, 1), 2))
  x <- z[, 1]; y <- cut(z[, 2], c(-Inf, -.5, .3, 1, Inf), labels = FALSE)
  ref <- polycor::polyserial(x, y, ML = FALSE)
  # polycor usa el estimador de dos pasos por máxima verosimilitud; el de Olsson
  # et al. (ad hoc) da un valor muy próximo.
  expect_equal(polyserial_adhoc(x, y), ref, tolerance = .02)
  w <- cut(z[, 1], c(-Inf, 0, 1, Inf), labels = FALSE)
  pc <- suppressWarnings(psych::polychoric(cbind(w, y), correct = 0, progress = FALSE))$rho[1, 2]
  expect_equal(pc, polycor::polychor(w, y, ML = FALSE), tolerance = 1e-3)
})

test_that("irr: kappa de Cohen (ponderada), Fleiss, Krippendorff y CCI", {
  skip_if_not_installed("irr")
  set.seed(1)
  a <- sample(1:4, 80, TRUE); b <- ifelse(runif(80) < .6, a, sample(1:4, 80, TRUE)); c3 <- ifelse(runif(80) < .5, a, sample(1:4, 80, TRUE))
  k0 <- irr::kappa2(cbind(a, b))
  expect_equal(unname(kappa_cohen(a, b, as.character(1:4))[["kappa"]]), k0$value, tolerance = 1e-8)
  expect_equal(unname(kappa_cohen(a, b, as.character(1:4))[["z"]]), unname(k0$statistic), tolerance = 1e-6)
  k1 <- irr::kappa2(cbind(a, b), weight = "equal")
  expect_equal(unname(kappa_cohen(a, b, as.character(1:4), "linear")[["kappa"]]), k1$value, tolerance = 1e-8)
  k2 <- irr::kappa2(cbind(a, b), weight = "squared")
  expect_equal(unname(kappa_cohen(a, b, as.character(1:4), "quadratic")[["kappa"]]), k2$value, tolerance = 1e-8)
  M <- cbind(a, b, c3)
  fl <- irr::kappam.fleiss(M)
  counts <- t(apply(M, 1, function(r) table(factor(r, levels = 1:4))))
  expect_equal(unname(kappa_fleiss(counts)[["kappa"]]), fl$value, tolerance = 1e-8)
  expect_equal(unname(kappa_fleiss(counts)[["z"]]), unname(fl$statistic), tolerance = 1e-6)
  # Krippendorff: con el ejemplo publicado (Krippendorff, 2011), que irr
  # también reproduce. (Con datos completos, irr da valores algo distintos
  # de la fórmula de Krippendorff; véase test-psychometrics.R.)
  K <- cbind(c(1, 2, 3, 3, 2, 1, 4, 1, 2, NA, NA, NA), c(1, 2, 3, 3, 2, 2, 4, 1, 2, 5, NA, 3),
             c(NA, 3, 3, 3, 2, 3, 4, 2, 2, 5, 1, NA), c(1, 2, 3, 3, 2, 4, 4, 1, 2, 5, 1, NA))
  for (m in c("nominal", "ordinal", "interval", "ratio"))
    expect_equal(kripp_alpha(K, m), irr::kripp.alpha(t(K), m)$value, tolerance = 1e-6, info = m)
  Y <- matrix(c(9, 2, 5, 8, 6, 1, 3, 2, 8, 4, 6, 8, 7, 1, 2, 6, 10, 5, 6, 9, 6, 2, 4, 7), ncol = 4, byrow = TRUE)
  mine <- icc_forms(Y)
  ref <- list(ICC1 = irr::icc(Y, "oneway", "agreement", "single"), ICC2 = irr::icc(Y, "twoway", "agreement", "single"),
              ICC3 = irr::icc(Y, "twoway", "consistency", "single"), ICC1k = irr::icc(Y, "oneway", "agreement", "average"),
              ICC2k = irr::icc(Y, "twoway", "agreement", "average"), ICC3k = irr::icc(Y, "twoway", "consistency", "average"))
  for (f in names(ref)) {
    row <- mine[mine$form == f, ]
    expect_equal(row$icc, ref[[f]]$value, tolerance = 1e-8, info = f)
    # IC de CCI(A,k): COMET sigue a psych (Spearman-Brown del IC de CCI(A,1));
    # irr usa otros grados de libertad. Pendiente de contrastar con SPSS.
    if (f != "ICC2k") expect_equal(c(row$low, row$high), c(ref[[f]]$lbound, ref[[f]]$ubound), tolerance = 1e-6, info = f)
  }
  expect_equal(kendall_w(Y)[["W"]], irr::kendall(Y, correct = TRUE)$value, tolerance = 1e-8)
})

test_that("EFAtools: EKC, Hull y comparison data", {
  skip_if_not_installed("EFAtools")
  X <- as.matrix(utils::read.csv(test_path("fixtures", "dim_sim.csv")))
  R <- stats::cor(X); n <- nrow(X)
  ek <- EFAtools::EKC(R, N = n)
  expect_equal(ekc(R, n)$n, unname(ek$n_factors))
  h <- suppressMessages(EFAtools::HULL(R, N = n, method = "ULS", gof = "CAF", n_fac_max = 5))
  expect_equal(hull_method(R, n, 5, "caf")$n, unname(h$n_fac_CAF))
  h2 <- suppressMessages(EFAtools::HULL(R, N = n, method = "ML", gof = "CFI", n_fac_max = 5))
  expect_equal(hull_method(R, n, 5, "cfi")$n, unname(h2$n_fac_CFI))
  set.seed(1)
  expect_equal(comparison_data(X, 5)$n, unname(suppressMessages(EFAtools::CD(X, n_factors_max = 5))$n_factors))
})

test_that("EGAnet: red del lazo gráfico con EBIC y dimensiones de EGA", {
  skip_if_not_installed("EGAnet")
  X <- as.matrix(utils::read.csv(test_path("fixtures", "dim_sim.csv")))
  R <- stats::cor(X); n <- nrow(X)
  net_r <- EGAnet::EBICglasso.qgraph(R, n = n)
  expect_equal(unname(ebic_glasso(R, n)$network), unname(as.matrix(net_r)), tolerance = 1e-4, ignore_attr = TRUE)
  for (alg in c("walktrap", "louvain")) {
    e <- suppressMessages(EGAnet::EGA(X, corr = "pearson", model = "glasso", algorithm = alg, plot.EGA = FALSE, verbose = FALSE))
    expect_equal(unname(ega(R, n, alg)$membership), unname(as.integer(e$wc)), info = alg)
  }
})

test_that("formatos de publicación: números, P en AMA, notas y referencias", {
  db <- ref_db()
  # Todas las referencias de la base se descomponen (si no, quedarían en APA).
  expect_true(all(vapply(db, function(x) !is.null(ref_parse(x)), TRUE)))
  expect_equal(ref_format(db[["shrout1979"]], "ama", "en"),
               "Shrout PE, Fleiss JL. Intraclass correlations: Uses in assessing rater reliability. *Psychological Bulletin*. 1979;86(2):420-428.")
  expect_equal(ref_format(db[["shrout1979"]], "chicago", "en"),
               "Shrout, P. E., and J. L. Fleiss. 1979. \u201cIntraclass correlations: Uses in assessing rater reliability.\u201d *Psychological Bulletin* 86 (2): 420\u2013428.")
  expect_equal(ref_format(db[["cohen1988"]], "ama"), "Cohen J. *Statistical power analysis for the behavioral sciences*. 2nd ed. Erlbaum; 1988.")
  old <- options(comet.style = "ama"); on.exit(options(old))
  expect_equal(format_p(.0234, 3, "en"), ".023")
  expect_equal(format_number(.456, 2, "en", leading_zero = FALSE), "0.46")
  options(comet.style = "chicago")
  expect_equal(format_p(.0234, 3, "en"), ".023")
  expect_equal(format_number(.456, 2, "en", leading_zero = FALSE), ".46")
  options(comet.style = "apa")
  expect_equal(format_number(.456, 2, "en", leading_zero = FALSE), ".46")
  ds <- example_dataset()
  st <- utils::modifyList(default_settings(), list(pub_style = "ama"))
  r <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_post", group = "grupo", apa_report = TRUE), settings = st)
  h <- as.character(render_results(r, st))
  expect_match(h, "<em>P</em>")
  expect_false(grepl("<em>Nota.</em>", h, fixed = TRUE))
  refs <- Filter(function(x) x$type == "references", r$items)[[1]]
  expect_true(any(grepl("^Welch BL\\. ", refs$methods)))
})
