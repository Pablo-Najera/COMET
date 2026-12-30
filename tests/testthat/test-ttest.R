ttitle <- function(r) c(ttest_one = "Prueba t para una muestra", ttest_ind = "Prueba t para muestras independientes",
                        ttest_paired = "Prueba t para muestras relacionadas")[[r$analysis]]
tab_of <- function(r, title) {
  Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data
}

test_that("t para una muestra coincide con t.test, wilcox.test y effectsize", {
  ds <- example_dataset()
  r <- run_analysis("ttest_one", ds, list(vars = "edad", mu = 20, wilcoxon = TRUE, es_d = TRUE, es_g = TRUE, shapiro = TRUE,
                                          apa_report = TRUE))
  x <- stats::na.omit(analysis_data(ds)$edad)
  tt <- t.test(x, mu = 20)
  tab <- tab_of(r, "Prueba t para una muestra")
  expect_equal(tab$p[1], tt$p.value)
  expect_equal(tab$md[1], mean(x) - 20)
  expect_equal(c(tab$md_low[1], tab$md_high[1]), tt$conf.int - 20, ignore_attr = TRUE)
  # p exacto (condicional a los empates) y, aparte, el asint\u00f3tico de wilcox.test.
  wt <- suppressWarnings(wilcox.test(x, mu = 20, exact = FALSE))
  expect_equal(tab$p_asym[2], wt$p.value)
  expect_equal(tab$p[2], signrank_test(x - 20)$p)
  es <- attr(tab_of(r, ttitle(r)), "values")
  ref <- effectsize::cohens_d(x, mu = 20)
  expect_equal(es$value[1], ref$Cohens_d)
  expect_equal(c(es$low[1], es$high[1]), c(ref$CI_low, ref$CI_high), tolerance = 1e-5)
  refg <- effectsize::hedges_g(x, mu = 20)
  expect_equal(c(es$value[2], es$low[2], es$high[2]), c(refg$Hedges_g, refg$CI_low, refg$CI_high), tolerance = 1e-5)
  rb <- effectsize::rank_biserial(x, mu = 20)
  expect_equal(c(es$value[3], es$low[3], es$high[3]), c(rb$r_rank_biserial, rb$CI_low, rb$CI_high), tolerance = 1e-6)
  last <- report_item(r)
  expect_equal(last$type, "report")
  expect_match(last$text[1], "\\*t\\*\\(119\\)")
})

test_that("t para muestras independientes: Student, Welch, Mann-Whitney, Levene y tamanos del efecto", {
  ds <- example_dataset()
  r <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_post", group = "grupo", welch = TRUE, mann_whitney = TRUE, es_d = TRUE, es_g = FALSE,
                                          levene = TRUE, alternative = "greater"))
  d <- analysis_data(ds)
  x <- stats::na.omit(d$ansiedad_post[d$grupo == "Control"])
  y <- stats::na.omit(d$ansiedad_post[d$grupo == "Tratamiento"])
  tab <- tab_of(r, "Prueba t para muestras independientes")
  st <- t.test(x, y, var.equal = TRUE, alternative = "greater")
  wl <- t.test(x, y, alternative = "greater")
  mw <- suppressWarnings(wilcox.test(x, y, alternative = "greater"))
  # Welch y Student por defecto (Welch primero); Mann-Whitney con p exacto.
  expect_equal(tab$p, c(wl$p.value, st$p.value, ranksum_test(x, y, "greater")$p))
  expect_equal(tab$p_asym[3], suppressWarnings(wilcox.test(x, y, alternative = "greater", exact = FALSE))$p.value)
  expect_equal(tab$md_low[1], wl$conf.int[1])
  es <- attr(tab_of(r, ttitle(r)), "values")
  d1 <- effectsize::cohens_d(x, y, alternative = "greater")
  d2 <- effectsize::cohens_d(x, y, pooled_sd = FALSE, alternative = "greater")
  rb <- effectsize::rank_biserial(x, y, alternative = "greater")
  expect_equal(c(es$value[1], es$low[1], es$high[1]), c(d2$Cohens_d, d2$CI_low, d2$CI_high), tolerance = 1e-5)
  expect_equal(c(es$value[2], es$low[2], es$high[2]), c(d1$Cohens_d, d1$CI_low, d1$CI_high), tolerance = 1e-5)
  expect_equal(c(es$value[3], es$low[3], es$high[3]), c(rb$r_rank_biserial, rb$CI_low, rb$CI_high), tolerance = 1e-6)
  # Levene centrado en la mediana (Brown-Forsythe, por defecto) = ANOVA de las desviaciones absolutas.
  # Supuestos por defecto, en una tabla: Shapiro-Wilk por grupo y Levene.
  sup <- tab_of(r, "Comprobaci\u00f3n de supuestos")
  expect_equal(sup$p[1:2], c(shapiro.test(x)$p.value, shapiro.test(y)$p.value))
  z <- c(abs(x - median(x)), abs(y - median(y))); g <- factor(rep(1:2, c(length(x), length(y))))
  expect_equal(sup$p[3], anova(lm(z ~ g))[1, "Pr(>F)"])
  # Con pruebas no param\u00e9tricas, los descriptivos incluyen la mediana.
  expect_equal(tab_of(r, "Descriptivos por grupo")$median, c(median(x), median(y)))
})

test_that("independientes: hay que elegir dos grupos si la variable tiene mas", {
  ds <- example_dataset()
  r <- run_analysis("ttest_ind", ds, list(vars = "edad", group = "satisfaccion"))
  expect_equal(r$items[[1]]$type, "error")
  r <- run_analysis("ttest_ind", ds, list(vars = "edad", group = "satisfaccion", levels = c("Baja", "Alta")))
  desc <- tab_of(r, "Descriptivos por grupo")
  expect_equal(desc$group, c("Baja", "Alta"))
})

test_that("t para muestras relacionadas: d_z, d_av, Wilcoxon y signos", {
  ds <- example_dataset()
  r <- run_analysis("ttest_paired", ds, list(vars1 = "ansiedad_pre", vars2 = "ansiedad_post", wilcoxon = TRUE, es_d = TRUE, es_g = FALSE,
                                             sign = TRUE, pair_cor = TRUE, es_standardizer = "dz"))
  d <- analysis_data(ds)
  ok <- !is.na(d$ansiedad_pre) & !is.na(d$ansiedad_post)
  x <- d$ansiedad_pre[ok]; y <- d$ansiedad_post[ok]
  tab <- tab_of(r, "Prueba t para muestras relacionadas")
  expect_equal(tab$p[1], t.test(x, y, paired = TRUE)$p.value)
  expect_equal(tab$p[2], signrank_test(x - y)$p)
  expect_equal(tab$p_asym[2], suppressWarnings(wilcox.test(x, y, paired = TRUE, exact = FALSE))$p.value)
  dif <- (x - y)[x != y]
  expect_equal(tab$p[3], binom.test(sum(dif > 0), length(dif))$p.value)
  es <- attr(tab_of(r, ttitle(r)), "values")
  dz <- effectsize::cohens_d(x, y, paired = TRUE)
  expect_equal(c(es$value[1], es$low[1], es$high[1]), c(dz$Cohens_d, dz$CI_low, dz$CI_high), tolerance = 1e-5)
  rb <- effectsize::rank_biserial(x, y, paired = TRUE)
  expect_equal(c(es$value[2], es$low[2], es$high[2]), c(rb$r_rank_biserial, rb$CI_low, rb$CI_high), tolerance = 1e-6)
  # d_av: diferencia media / media de las DT; IC reproducible.
  r2 <- run_analysis("ttest_paired", ds, list(vars1 = "ansiedad_pre", vars2 = "ansiedad_post", es_standardizer = "dav", es_d = TRUE, es_g = FALSE))
  r3 <- run_analysis("ttest_paired", ds, list(vars1 = "ansiedad_pre", vars2 = "ansiedad_post", es_standardizer = "dav", es_d = TRUE, es_g = FALSE))
  e2 <- attr(tab_of(r2, ttitle(r2)), "values"); e3 <- attr(tab_of(r3, ttitle(r3)), "values")
  expect_equal(e2$value, mean(x - y) / ((sd(x) + sd(y)) / 2))
  expect_identical(e2$low, e3$low)
  expect_true(e2$low < e2$value && e2$value < e2$high)
  expect_equal(tab_of(r, "Correlaci\u00f3n entre las medidas")$r, cor(x, y))
  # Listas de distinta longitud.
  bad <- run_analysis("ttest_paired", ds, list(vars1 = c("ansiedad_pre", "edad"), vars2 = "ansiedad_post"))
  expect_equal(bad$items[[1]]$type, "error")
})

test_that("las pruebas t generan gr\u00e1ficos y HTML", {
  ds <- example_dataset()
  r <- run_analysis("ttest_paired", ds, list(vars1 = "ansiedad_pre", vars2 = "ansiedad_post", plot_means = TRUE,
                                             plot_lines = TRUE, plot_qq = TRUE))
  expect_equal(sum(vapply(r$items, function(it) it$type == "plot", TRUE)), 2)
  r <- run_analysis("ttest_ind", ds, list(vars = "edad", group = "grupo", plot_means = TRUE, plot_qq = TRUE), lang = "en")
  html <- as.character(render_results(r, modifyList(default_settings(), list(lang = "en"))))
  expect_match(html, "Independent samples t-test")
  expect_match(html, "<sub>")
})
