val <- function(tab, col, row = 1) tab[[col]][[row]]

test_that("descriptivos coinciden con R base y con las f\u00f3rmulas de SPSS", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(
    vars = "ansiedad_post", split_by = "grupo", variance = TRUE, se = TRUE, skew = TRUE, kurt = TRUE,
    shape_se = TRUE, quartiles = TRUE, ci = TRUE, shapiro = TRUE, lilliefors = TRUE, apa_report = TRUE))
  tab <- r$items[[1]]$data
  x <- ds$data$ansiedad_post[ds$data$grupo == "Control"]
  x <- x[!is.na(x)]
  expect_equal(val(tab, "n"), length(x))
  expect_equal(val(tab, "missing_n"), 2)
  expect_equal(val(tab, "mean"), mean(x))
  expect_equal(val(tab, "sd"), sd(x))
  expect_equal(val(tab, "variance"), var(x))
  expect_equal(val(tab, "se"), sd(x) / sqrt(length(x)))
  expect_equal(val(tab, "q1"), unname(quantile(x, .25, type = 6)))
  expect_equal(val(tab, "ci_low"), unname(t.test(x)$conf.int[1]))
  expect_equal(val(tab, "sw_w"), unname(shapiro.test(x)$statistic))
  expect_equal(val(tab, "ks_p"), nortest::lillie.test(x)$p.value)
  # G1 y G2 (SPSS); equivalen a psych::describe(type = 2).
  n <- length(x); z <- (x - mean(x)) / sd(x)
  expect_equal(val(tab, "skew"), n / ((n - 1) * (n - 2)) * sum(z^3))
  expect_equal(val(tab, "kurt"), n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4) - 3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  expect_equal(val(tab, "skew_se"), sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3))))
  # El informe APA se genera.
  expect_match(report_item(r)$text[1], "\\*M\\* = ")
  # Sin marcar la opci\u00f3n, no hay informe.
  r0 <- run_analysis("descriptives", ds, list(vars = "ansiedad_post"))
  expect_false(any(vapply(r0$items, function(it) it$type == "report", TRUE)))
})

test_that("variables categ\u00f3ricas: solo estad\u00edsticos adecuados; ordinales con categor\u00edas", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = c("satisfaccion", "sexo"), mode = TRUE, quartiles = TRUE))
  tab <- r$items[[1]]$data
  expect_true(is.na(val(tab, "mean", 1)))
  expect_equal(val(tab, "median", 1), "Media")
  # Las nominales no entran en la tabla de estad\u00edsticos: su tabla de
  # frecuencias sale autom\u00e1ticamente; la de la ordinal, solo si se pide.
  expect_equal(nrow(tab), 1)
  freq <- Filter(function(it) it$type == "table" && !is.null(it$data$value), r$items)
  expect_length(freq, 1)
  expect_true("Mujer" %in% freq[[1]]$data$value)
  r2 <- run_analysis("descriptives", ds, list(vars = "satisfaccion", freq = TRUE))
  fi <- Filter(function(it) it$type == "table" && !is.null(it$data$value), r2$items)[[1]]
  ft <- fi$data
  expect_equal(vapply(fi$columns, `[[`, "", "name"), c("value", "n", "n_cum", "pct", "pct_cum", "pct_valid"))
  expect_equal(ft$n_cum[ft$value == "Alta"], sum(!is.na(analysis_data(ds)$satisfaccion)))
})

test_that("varias variables de separaci\u00f3n y total", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = "edad", split_by = c("grupo", "sexo"), total = TRUE))
  tab <- r$items[[1]]$data
  expect_equal(nrow(tab), 5)    # 2 x 2 combinaciones + total
  expect_equal(tab$g1[5], "Total")
  expect_equal(val(tab, "n", 5), 120)
})

test_that("exclusi\u00f3n por casos y disposici\u00f3n en columnas", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = c("edad", "ansiedad_post"), missing = "listwise", layout = "columns"))
  tab <- r$items[[1]]$data
  expect_equal(names(tab), c("stat", "c1", "c2"))
  expect_equal(tab$c1[1], "117")   # 3 casos con perdidos en ansiedad_post
})

test_that("tablas de frecuencias, separadas y combinadas", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = c("ans1", "ans2", "ans4"), freq = TRUE, n = FALSE,
                                             missing_n = FALSE, mean = FALSE, median = FALSE, sd = FALSE,
                                             min = FALSE, max = FALSE, shapiro = FALSE))
  expect_length(Filter(function(x) x$type != "credits", r$items), 3)
  t1 <- r$items[[1]]$data
  expect_equal(t1$n[t1$value == "Total"], 120)
  rc <- run_analysis("descriptives", ds, list(vars = c("ans1", "ans2", "ans4"), freq = TRUE, freq_combine = TRUE))
  freq <- Filter(function(it) it$type == "table" && identical(localize(it$title), "Frecuencias"), rc$items)
  expect_length(freq, 1)
  tab <- freq[[1]]$data
  expect_equal(tab$variable, c("ans1", "ans2", "ans4"))
  expect_equal(tab$missing[3], 2)          # los 9 de ans4 son perdidos
  expect_equal(sum(sapply(tab$cat1, `[`, 1), na.rm = TRUE) > 0, TRUE)
})

test_that("casos extremos con identificador y gr\u00e1ficos", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = "edad", extremes = TRUE, id_var = "id", extremes_n = 3,
                                             plot_hist = TRUE, plot_hist_normal = TRUE, plot_box = TRUE, plot_qq = TRUE))
  types <- vapply(r$items, `[[`, "", "type")
  expect_equal(sum(types == "plot"), 3)
  ext <- r$items[[which(types == "table")[2]]]$data
  expect_equal(nrow(ext), 6)
  expect_equal(ext$value[1], max(ds$data$edad))
  expect_true(all(startsWith(ext$id, "P")))
})

test_that("guardar puntuaciones z", {
  ds <- example_dataset()
  r <- run_analysis("descriptives", ds, list(vars = c("edad", "sexo"), save_z = TRUE))
  expect_equal(names(r$save), "z_edad")
  expect_equal(r$save$z_edad$values, as.numeric(scale(ds$data$edad)))
  saved <- comet:::apply_saves(ds, r$save)
  expect_equal(saved$changed, "z_edad")
  expect_length(comet:::apply_saves(saved$ds, r$save)$changed, 0)   # sin cambios: no se repite
})
