tab_of <- function(r, title) {
  Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]
}

test_that("Pearson, Spearman y Kendall coinciden con cor.test", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("correlation", ds, list(vars = c("edad", "ansiedad_pre", "ansiedad_post"), spearman = TRUE,
                                            kendall = TRUE, apa_report = TRUE, p_adjust = "none"))
  ok <- !is.na(d$ansiedad_pre) & !is.na(d$ansiedad_post)
  vals <- attr(tab_of(r, "Correlaciones de Pearson")$data, "values")
  ct <- cor.test(d$ansiedad_pre, d$ansiedad_post)
  expect_equal(vals[[3]][["r"]], unname(ct$estimate))
  expect_equal(vals[[3]][["p"]], ct$p.value)
  expect_equal(unname(vals[[3]][c("low", "high")]), ct$conf.int[1:2])
  expect_equal(vals[[3]][["n"]], sum(ok))
  sp <- attr(tab_of(r, "Correlaciones de Spearman")$data, "values")
  cs <- suppressWarnings(cor.test(d$edad, d$ansiedad_pre, method = "spearman"))
  expect_equal(sp[[1]][["r"]], unname(cs$estimate))
  # Spearman y Kendall: p de permutaci\u00f3n (Monte Carlo) y, aparte, el asint\u00f3tico de cor.test.
  ok2 <- !is.na(d$edad) & !is.na(d$ansiedad_pre)
  expect_equal(sp[[1]][["p_asym"]], suppressWarnings(cor.test(d$edad, d$ansiedad_pre, method = "spearman", exact = FALSE))$p.value)
  expect_equal(sp[[1]][["p"]], rank_cor_perm(d$edad[ok2], d$ansiedad_pre[ok2], "spearman", "two.sided", perm_control(list()), sp[[1]][["r"]])$p)
  expect_lt(abs(sp[[1]][["p"]] - cs$p.value), .03)
  kd <- attr(tab_of(r, "Correlaciones de Kendall (\u03c4~b~)")$data, "values")
  ck <- suppressWarnings(cor.test(d$edad, d$ansiedad_pre, method = "kendall"))
  expect_equal(kd[[1]][["r"]], unname(ck$estimate))
  expect_equal(kd[[1]][["p_asym"]], suppressWarnings(cor.test(d$edad, d$ansiedad_pre, method = "kendall", exact = FALSE))$p.value)
  expect_lt(abs(kd[[1]][["p"]] - ck$p.value), .03)
  expect_equal(report_item(r)$type, "report")
})

test_that("correlaciones parciales coinciden con la f\u00f3rmula y con la t de la regresi\u00f3n", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  d <- d[stats::complete.cases(d[c("ansiedad_pre", "ansiedad_post", "edad")]), ]
  r <- run_analysis("correlation", ds, list(vars = c("ansiedad_pre", "ansiedad_post"), partial = "edad",
                                            layout = "pairs", missing = "listwise"))
  v <- attr(r$items[[which(vapply(r$items, function(it) it$type == "table" && grepl("parciales", it$title), TRUE))]]$data,
            "values")$pearson[[1]]
  rxy <- cor(d$ansiedad_pre, d$ansiedad_post); rxz <- cor(d$ansiedad_pre, d$edad); ryz <- cor(d$ansiedad_post, d$edad)
  expect_equal(v[["r"]], (rxy - rxz * ryz) / sqrt((1 - rxz^2) * (1 - ryz^2)))
  fit <- summary(lm(ansiedad_post ~ ansiedad_pre + edad, d))
  expect_equal(v[["p"]], fit$coefficients["ansiedad_pre", "Pr(>|t|)"])
  expect_equal(v[["df"]], nrow(d) - 3)
})

test_that("polic\u00f3ricas como psych y Mardia como psych::mardia", {
  ds <- example_dataset()
  for (v in paste0("ans", 1:3)) ds <- set_measure(ds, v, "ordinal")
  r <- run_analysis("correlation", ds, list(vars = paste0("ans", 1:3), polychoric = TRUE))
  X <- stats::na.omit(sapply(analysis_data(ds)[paste0("ans", 1:3)], as.numeric))
  ref <- suppressWarnings(psych::polychoric(X, correct = 0)$rho)
  expect_equal(unname(attr(tab_of(r, "Correlaciones polic\u00f3ricas (\u03c1)")$data, "values")), unname(ref))
  sup <- tab_of(r, "Comprobaci\u00f3n de supuestos")$data
  md <- psych::mardia(X, plot = FALSE)
  expect_equal(sup$stat[4:5], c(md$skew, md$kurtosis))
  expect_equal(sup$p[4:5], c(md$p.skew, md$p.kurt))
})

test_that("matriz, unilateral, gr\u00e1ficos y HTML", {
  ds <- example_dataset()
  r <- run_analysis("correlation", ds, list(vars = c("edad", "ansiedad_pre", "ans1"), alternative = "greater",
                                            show_n = TRUE, r2 = TRUE, flag = TRUE, plot_scatter = TRUE, plot_heatmap = TRUE, p_adjust = "none"),
                    lang = "en")
  tab <- tab_of(r, "Pearson correlations")
  expect_equal(nrow(tab$data), 1 + 2 * 5)   # la primera variable, solo con su fila de r
  v <- attr(tab$data, "values")[[1]]
  d <- analysis_data(ds)
  expect_equal(v[["p"]], cor.test(d$edad, d$ansiedad_pre, alternative = "greater")$p.value)
  expect_equal(v[["high"]], 1)
  expect_equal(sum(vapply(r$items, function(it) it$type == "plot", TRUE)), 2)
  expect_match(as.character(render_results(r, modifyList(default_settings(), list(lang = "en")))), "Pearson correlations")
})

test_that("la nota de significaci\u00f3n muestra los asteriscos", {
  html <- as.character(markup("\\* *p* < ,05. \\*\\* *p* < ,01. \\*\\*\\* *p* < ,001."))
  expect_equal(html, "* <em>p</em> &lt; ,05. ** <em>p</em> &lt; ,01. *** <em>p</em> &lt; ,001.")
})

test_that("poliserial y biserial (Olsson et al., 1982) y comparación de correlaciones", {
  set.seed(3); z <- MASS::mvrnorm(500, c(0, 0), matrix(c(1, .5, .5, 1), 2))
  x <- z[, 1]; y <- cut(z[, 2], c(-Inf, -.5, .3, 1, Inf), labels = FALSE); d <- as.numeric(z[, 2] > .2)
  expect_equal(polyserial_adhoc(x, y), psych::polyserial(matrix(x), matrix(y))[1, 1], tolerance = 1e-8)
  p <- mean(d)
  expect_equal(polyserial_adhoc(x, d), cor(x, d) * sqrt(p * (1 - p)) / dnorm(qnorm(p)), tolerance = 1e-8)
  # Dos grupos: la χ² de homogeneidad es z² de la diferencia de Fisher (= psych::r.test).
  h <- cor_homogeneity(c(.5, .3), c(100, 120))
  expect_equal(sqrt(h[["chisq"]]), psych::r.test(100, .5, .3, n2 = 120)$z, tolerance = 1e-8)
  ds <- example_dataset()
  r <- run_analysis("correlation", ds, list(vars = c("satisfaccion", "edad", "ansiedad_pre", "ansiedad_post"), compare_group = "grupo",
                                            compare_pairs = c("edad – ansiedad_pre", "satisfaccion – edad", "ansiedad_pre – ansiedad_post")))
  titles <- vapply(r$items, function(i) if (is.null(i$title)) "" else localize(i$title), "")
  g <- attr(r$items[[which(startsWith(titles, "Comparación de correlaciones entre"))]]$data, "values")
  d0 <- analysis_data(ds)
  a <- d0[d0$grupo == "Control", ]; b <- d0[d0$grupo != "Control", ]
  ok <- function(x, y) !is.na(x) & !is.na(y)
  ra <- cor(a$edad, a$ansiedad_pre, use = "complete.obs"); rb <- cor(b$edad, b$ansiedad_pre, use = "complete.obs")
  ref <- psych::r.test(sum(ok(a$edad, a$ansiedad_pre)), ra, rb, n2 = sum(ok(b$edad, b$ansiedad_pre)))
  expect_equal(g$p[g$pair == "edad – ansiedad_pre"], ref$p, tolerance = 1e-8)
  m <- attr(r$items[[which(titles == "Comparación de correlaciones (misma muestra)")]]$data, "values")
  expect_equal(m$method, c("Williams", "Williams", "Steiger"))
  X <- na.omit(d0[c("satisfaccion", "edad", "ansiedad_pre")]); X$satisfaccion <- as.numeric(X$satisfaccion)
  R <- cor(X)
  w <- psych::r.test(nrow(X), r12 = R["edad", "ansiedad_pre"], r13 = R["edad", "satisfaccion"], r23 = R["ansiedad_pre", "satisfaccion"])
  expect_equal(m$p[1], w$p, tolerance = 1e-8)
})
