# MANOVA

mv_data <- function() {
  set.seed(11)
  n <- 72
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 24)), h = factor(rep(c("x", "y"), 36)),
                  cv = rnorm(n), y1 = rnorm(n), y2 = rnorm(n), y3 = rnorm(n))
  d$y1 <- d$y1 + as.numeric(d$g) * .6 + .4 * d$cv
  d$y2 <- d$y2 + (d$h == "y") * .7 + .5 * d$y1
  d$y3 <- d$y3 + .3 * d$y2
  d
}

mv_run <- function(d, ...) {
  ds <- comet_dataset(d)
  for (f in intersect(c("g", "h"), names(d))) ds <- set_measure(ds, f, "nominal")
  o <- default_options(get_analysis("manova"))
  o <- utils::modifyList(o, list(...))
  run_analysis("manova", ds, o)
}

find_table <- function(r, title) {
  for (it in r$items) if (identical(it$type, "table") && startsWith(it$title %||% "", title)) return(it)
  NULL
}

test_that("los contrastes multivariados coinciden con summary.manova (tipo I)", {
  d <- mv_data()
  r <- mv_run(d, dv = c("y1", "y2", "y3"), between = c("g", "h"), ss_type = "1",
              mv_pillai = TRUE, mv_wilks = TRUE, mv_hotelling = TRUE, mv_roy = TRUE)
  tab <- find_table(r, "Contrastes multivariados")
  expect_false(is.null(tab))
  fit <- stats::manova(cbind(y1, y2, y3) ~ g * h, data = d)
  tests <- c("Pillai", "Wilks", "Hotelling-Lawley", "Roy")
  eff <- c("g", "h", "g \u00d7 h")
  vals <- tab$data
  vals$effect <- rep(eff, each = 4)
  for (i in seq_along(tests)) {
    ref <- summary(fit, test = tests[i])$stats
    mine <- vals[seq(i, nrow(vals), by = 4), ]
    expect_equal(mine$value, unname(ref[1:3, 2]), tolerance = 1e-8, info = tests[i])
    expect_equal(mine$F, unname(ref[1:3, 3]), tolerance = 1e-8, info = tests[i])
    expect_equal(mine$p, unname(ref[1:3, 6]), tolerance = 1e-8, info = tests[i])
  }
  # Pillai: eta2p = V / s.
  m <- anova_model(as.matrix(d[c("y1", "y2", "y3")]), d[c("g", "h")], c("g", "h"), character(0), list())
  t <- manova_tests(term_sscp(m, m$Y, 1)$H[[2]], m$E, 2, m$df_e)
  expect_equal(manova_effect(t$F[1], t$df1[1], t$df2[1])$eta2p, t$value[1] / 2)
})

test_that("tipo III y MANCOVA coinciden con car::Anova", {
  skip_if_not_installed("car")
  d <- mv_data()
  d <- d[-(1:5), ]   # celdas desiguales
  r <- mv_run(d, dv = c("y1", "y2", "y3"), between = c("g", "h"), covariates = "cv", ss_type = "3")
  tab <- find_table(r, "Contrastes multivariados")
  d$cvc <- d$cv - mean(d$cv)
  fit <- stats::lm(cbind(y1, y2, y3) ~ cvc + g * h, data = d, contrasts = list(g = "contr.sum", h = "contr.sum"))
  a <- car::Anova(fit, type = 3, test.statistic = "Pillai")
  s <- summary(a)$multivariate.tests
  pil <- tab$data[tab$data$test == "Traza de Pillai", ]
  for (j in seq_along(c("cvc", "g", "h", "g:h"))) {
    nm <- c("cvc", "g", "h", "g:h")[j]
    ref <- s[[nm]]
    eig <- Re(eigen(solve(ref$SSPE, ref$SSPH), only.values = TRUE)$values)
    expect_equal(pil$value[j], sum(eig / (1 + eig)), tolerance = 1e-8, info = nm)
  }
})

test_that("ANOVA de seguimiento, discriminante y post hoc multivariado", {
  d <- mv_data()
  r <- mv_run(d, dv = c("y1", "y2"), between = "g", discriminant = TRUE, posthoc_terms = "g", ph_multivariate = TRUE,
              ph_mv_adjust = "none", univariate_adjust = "holm")
  u <- find_table(r, "ANOVA de seguimiento")
  ds <- set_measure(comet_dataset(d), "g", "nominal")
  for (v in c("y1", "y2")) {
    ref <- stats::anova(stats::lm(stats::as.formula(paste(v, "~ g")), data = d))
    row <- which(u$data$effect == "g")[match(v, c("y1", "y2"))]
    expect_equal(u$data$F[row], ref$`F value`[1], tolerance = 1e-8)
    expect_equal(u$data$p[row], ref$`Pr(>F)`[1], tolerance = 1e-8)
  }
  expect_equal(u$data$p_adj[u$data$effect == "g"], stats::p.adjust(u$data$p[u$data$effect == "g"], "holm"))
  # Discriminante: autovalores de summary.manova.
  fit <- stats::manova(cbind(y1, y2) ~ g, data = d)
  ev <- find_table(r, "Funciones discriminantes")
  expect_equal(ev$data$eig, unname(summary(fit)$Eigenvalues[1, ]), tolerance = 1e-8)
  expect_equal(ev$data$rc, sqrt(ev$data$eig / (1 + ev$data$eig)))
  # Puntuaciones con varianza intra-grupo 1.
  m <- anova_model(as.matrix(d[c("y1", "y2")]), d["g"], "g", character(0), list())
  dd <- manova_discriminant(term_sscp(m, m$Y, 3)$H[[2]], m$E, 2, m$df_e)
  Z <- m$Y %*% dd$raw
  wv <- sum(vapply(levels(d$g), function(l) sum((Z[d$g == l, 1] - mean(Z[d$g == l, 1]))^2), 0)) / m$df_e
  expect_equal(wv, 1)
  # Post hoc multivariado: con dos grupos, la T² equivale al MANOVA de esos dos.
  ph <- find_table(r, "Comparaciones post hoc multivariadas")
  expect_equal(nrow(ph$data), 3)
  d2 <- droplevels(d[d$g != "c", ])
  r2 <- mv_run(d2, dv = c("y1", "y2"), between = "g", posthoc_terms = "g", ph_mv_adjust = "none")
  ph2 <- find_table(r2, "Comparaciones post hoc multivariadas")
  mt2 <- find_table(r2, "Contrastes multivariados")
  expect_equal(ph2$data$F, mt2$data$F[1], tolerance = 1e-8)
  expect_equal(ph2$data$p, mt2$data$p[1], tolerance = 1e-8)
})

test_that("MANOVA doblemente multivariado: efecto intra = T\u00b2 de las diferencias", {
  set.seed(3)
  n <- 40
  d <- data.frame(a_pre = rnorm(n), b_pre = rnorm(n))
  d$a_post <- d$a_pre + rnorm(n, .4)
  d$b_post <- d$b_pre + rnorm(n, .1)
  r <- mv_run(d, dv = c("a_pre", "a_post", "b_pre", "b_post"), within = "tiempo(pre, post)", measures = "a; b",
              mv_pillai = TRUE, mv_wilks = FALSE)
  tab <- find_table(r, "Contrastes multivariados")
  D <- cbind(d$a_post - d$a_pre, d$b_post - d$b_pre)
  dbar <- colMeans(D); S <- stats::cov(D)
  T2 <- n * drop(t(dbar) %*% solve(S, dbar))
  Fref <- (n - 2) / (2 * (n - 1)) * T2
  row <- tab$data[tab$data$effect == "tiempo", ]
  expect_equal(row$F, Fref, tolerance = 1e-8)
  expect_true(!is.null(find_table(r, "Correspondencia de las columnas")))
  # Columnas que no cuadran.
  bad <- mv_run(d, dv = c("a_pre", "a_post", "b_pre"), within = "tiempo(pre, post)", measures = "a; b")
  expect_equal(bad$items[[1]]$type, "error")
})

test_that("M de Box coincide con heplots::boxM", {
  # heplots carga rgl, que avisa si no hay pantalla.
  old <- options(rgl.useNULL = TRUE); on.exit(options(old), add = TRUE)
  Sys.setenv(RGL_USE_NULL = "TRUE")
  skip_if_not(suppressWarnings(requireNamespace("heplots", quietly = TRUE)), "heplots no est\u00e1 instalado")
  d <- mv_data()
  b <- box_m(as.matrix(d[c("y1", "y2", "y3")]), d$g)
  ref <- heplots::boxM(d[c("y1", "y2", "y3")], d$g)
  expect_equal(b$chisq, unname(ref$statistic), tolerance = 1e-8)
  expect_equal(b$p_chisq, unname(ref$p.value), tolerance = 1e-8)
})

test_that("el MANOVA completo se ejecuta con todas las opciones", {
  ds <- example_dataset()
  o <- default_options(get_analysis("manova"))
  o <- utils::modifyList(o, list(dv = c("ansiedad_pre", "ansiedad_post", "edad"), between = "grupo", covariates = character(0),
                                 mv_hotelling = TRUE, mv_roy = TRUE, es_omegap = TRUE, normality = TRUE, discriminant = TRUE,
                                 contrast_factors = "grupo", posthoc_terms = "grupo", ph_games = TRUE, plot_means = TRUE,
                                 plot_qq = TRUE, apa_report = TRUE))
  r <- run_analysis("manova", ds, o)
  types <- vapply(r$items, `[[`, "", "type")
  expect_false("error" %in% types)
  expect_true(all(c("table", "plot") %in% types))
  # Con un factor intra y uno entre: efectos simples y gráficos.
  o2 <- utils::modifyList(default_options(get_analysis("manova")),
    list(dv = c("ans1", "ans2", "apo1", "apo2"), within = "item(1, 2)", measures = "ans; apo", between = "grupo",
         se_factors = c("grupo", "item"), posthoc_terms = "item", plot_means = TRUE, plot_individual = TRUE))
  r2 <- run_analysis("manova", ds, o2)
  expect_false("error" %in% vapply(r2$items, `[[`, "", "type"))
  expect_true(!is.null(find_table(r2, "Efectos simples (omnibus)")))
})
