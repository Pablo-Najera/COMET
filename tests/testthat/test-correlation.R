tab_of <- function(r, title) {
  Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]
}

test_that("Pearson, Spearman y Kendall coinciden con cor.test", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("correlation", ds, list(vars = c("edad", "ansiedad_pre", "ansiedad_post"), spearman = TRUE,
                                            kendall = TRUE, apa_report = TRUE))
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
  expect_equal(sp[[1]][["p"]], cs$p.value)
  kd <- attr(tab_of(r, "Correlaciones de Kendall (\u03c4~b~)")$data, "values")
  ck <- suppressWarnings(cor.test(d$edad, d$ansiedad_pre, method = "kendall"))
  expect_equal(kd[[1]][["r"]], unname(ck$estimate))
  expect_equal(kd[[1]][["p"]], ck$p.value)
  expect_equal(utils::tail(r$items, 1)[[1]]$type, "report")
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
  for (v in paste0("item", 1:3)) ds <- set_measure(ds, v, "ordinal")
  r <- run_analysis("correlation", ds, list(vars = paste0("item", 1:3), polychoric = TRUE))
  X <- stats::na.omit(sapply(analysis_data(ds)[paste0("item", 1:3)], as.numeric))
  ref <- suppressWarnings(psych::polychoric(X, correct = 0)$rho)
  expect_equal(unname(attr(tab_of(r, "Correlaciones polic\u00f3ricas (\u03c1)")$data, "values")), unname(ref))
  sup <- tab_of(r, "Comprobaci\u00f3n de supuestos")$data
  md <- psych::mardia(X, plot = FALSE)
  expect_equal(sup$stat[4:5], c(md$skew, md$kurtosis))
  expect_equal(sup$p[4:5], c(md$p.skew, md$p.kurt))
})

test_that("matriz, unilateral, gr\u00e1ficos y HTML", {
  ds <- example_dataset()
  r <- run_analysis("correlation", ds, list(vars = c("edad", "ansiedad_pre", "item1"), alternative = "greater",
                                            show_n = TRUE, r2 = TRUE, flag = TRUE, plot_scatter = TRUE, plot_heatmap = TRUE),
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
