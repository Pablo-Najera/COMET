
test_that("Shapiro-Wilk propio: igual que shapiro.test hasta 5000 casos y sin l\u00edmite por encima", {
  set.seed(4)
  for (n in c(3, 4, 5, 6, 7, 11, 12, 13, 50, 200, 1000, 5000)) for (k in 1:3) {
    x <- switch(k, rnorm(n), rexp(n), round(runif(n) * 5))
    if (stats::var(x) == 0) next
    r <- stats::shapiro.test(x); o <- comet_shapiro(x)
    expect_equal(o$W, unname(r$statistic), tolerance = 1e-9, info = paste(n, k))
    expect_equal(o$p, r$p.value, tolerance = 1e-9, info = paste(n, k))
  }
  big <- comet_shapiro(rexp(20000))
  expect_true(big$W < .9 && big$p < 1e-10)
  expect_gt(comet_shapiro(rnorm(20000))$p, 1e-4)
})

test_that("con m\u00e1s de 5000 casos, Shapiro-Wilk se calcula y lleva nota", {
  set.seed(5); n <- 6000
  ds <- comet_dataset(data.frame(y = rnorm(n), g = sample(c("a", "b"), n, TRUE, c(.9, .1)), stringsAsFactors = FALSE))
  r <- run_analysis("ttest_ind", ds, list(vars = "y", group = "g"))
  sup <- Filter(function(i) i$type == "table" && grepl("upuestos", localize(i$title)), r$items)[[1]]$data
  expect_false(anyNA(sup$p[1:2]))
  notes <- vapply(Filter(function(i) i$type == "note", r$items), function(i) localize(i$text), "")
  expect_true(any(grepl("m\u00e1s de 5000 casos", notes)))
  r2 <- run_analysis("ttest_ind", example_dataset(), list(vars = "edad", group = "sexo"))
  expect_false(any(grepl("5000", vapply(Filter(function(i) i$type == "note", r2$items), function(i) localize(i$text), ""))))
})
