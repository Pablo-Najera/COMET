X <- as.matrix(utils::read.csv(test_path("fixtures", "dim_sim.csv")))
R <- stats::cor(X)
n <- nrow(X)

test_that("MAP coincide con psych::vss; EKC y autovalores reducidos con sus fórmulas", {
  mp <- velicer_map(R)
  v <- psych::vss(R, n = 6, n.obs = n, plot = FALSE)
  expect_equal(mp$table$map2[2:7], unname(v$map[1:6]), tolerance = 1e-8)
  expect_equal(c(mp$n2, mp$n4), c(3, 3))
  ek <- ekc(R, n)
  expect_equal(ek$ref[1], (1 + sqrt(12 / n))^2)
  expect_equal(ek$n, 3)
  Rr <- R; diag(Rr) <- 1 - 1 / diag(solve(R))
  expect_equal(reduced_eigen(R), eigen(Rr)$values)
})

test_that("los métodos recuperan las tres dimensiones simuladas", {
  set.seed(1)
  expect_equal(parallel_analysis(X, R, reps = 100)$n, 3)
  expect_equal(parallel_analysis(X, R, base = "factors", crit = "mean", data = "normal", reps = 100)$n, 3)
  expect_equal(hull_method(R, n, 5)$n, 3)
  expect_equal(hull_method(R, n, 5, "cfi")$n, 3)
  expect_equal(comparison_data(X, 5)$n, 3)
  expect_equal(nest_method(R, n, 5, reps = 200)$n, 3)
  e <- ega(R, n)
  expect_equal(unname(e$membership), rep(1:3, each = 4))
  expect_equal(unname(ega(R, n, "louvain")$membership), rep(1:3, each = 4))
  b <- boot_ega(X, R, "pearson", e$membership, reps = 50)
  expect_true(all(b$stability > .9))
})

test_that("lazo gráfico: la versión en C coincide con la de R y, sin penalización, da la inversa", {
  g1 <- glasso_fit(R, .1); g2 <- glasso_fit_r(R, .1)
  expect_equal(g1$Theta, g2$Theta, tolerance = 1e-4)
  expect_equal(glasso_fit(R, 1e-8, thr = 1e-10)$Theta, solve(R), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("walktrap y Louvain separan dos grupos unidos por una arista débil", {
  A <- matrix(0, 8, 8)
  A[1:4, 1:4] <- 1; A[5:8, 5:8] <- 1; diag(A) <- 0
  A[4, 5] <- A[5, 4] <- .1
  expect_equal(walktrap(A), rep(1:2, each = 4))
  expect_equal(louvain(A), rep(1:2, each = 4))
  expect_equal(modularity_w(A, rep(1:2, each = 4)), {
    k <- rowSums(A); m2 <- sum(A); s <- outer(rep(1:2, each = 4), rep(1:2, each = 4), "==")
    sum((A - outer(k, k) / m2)[s]) / m2
  })
})

test_that("el análisis da el resumen y deja intacto el estado aleatorio", {
  ds <- comet_dataset(as.data.frame(X))
  set.seed(99); before <- .Random.seed
  r <- run_analysis("dimensionality", ds, list(items = colnames(X)))
  expect_identical(.Random.seed, before)
  st <- attr(r$items[[1]]$data, "values")
  expect_true(all(st$n == 3))
  r2 <- run_analysis("dimensionality", ds, list(items = colnames(X)))
  expect_identical(attr(r2$items[[1]]$data, "values"), st)
})

test_that("opciones: sin columna de detalles, gráfico de Hull y avance", {
  ds <- comet_dataset(as.data.frame(X))
  r <- run_analysis("dimensionality", ds, list(items = colnames(X), show_spec = FALSE, plot_hull = TRUE, pa = FALSE, plot_scree = FALSE))
  expect_false("crit" %in% vapply(r$items[[1]]$columns, `[[`, "", "name"))
  expect_equal(sum(vapply(r$items, `[[`, "", "type") == "plot"), 1)
  msgs <- character(0)
  op <- options(comet.progress = function(t) msgs <<- c(msgs, t))
  on.exit(options(op))
  parallel_analysis(X, R, reps = 40, progress = make_progress("PA"))
  expect_equal(utils::tail(msgs, 1), "PA: 40 de 40")
  expect_lte(length(msgs), 21)
})

test_that("r\u00e9plicas del an\u00e1lisis paralelo: el n\u00famero autom\u00e1tico depende de las correlaciones", {
  set.seed(2)
  d <- data.frame(a = sample(1:5, 200, TRUE), b = sample(1:5, 200, TRUE), c = sample(1:5, 200, TRUE), x = rnorm(200))
  ds <- comet_dataset(d, "d")
  expect_equal(dim_auto_reps(list(items = c("a", "b", "c"), cor_type = "auto"), ds), 100)
  expect_equal(dim_auto_reps(list(items = c("a", "b", "x"), cor_type = "auto"), ds), 500)
  expect_equal(dim_auto_reps(list(items = c("a", "b", "c"), cor_type = "pearson"), ds), 500)
  expect_equal(dim_auto_reps(list(items = c("a", "b", "x"), cor_type = "polychoric"), ds), 100)
  o <- Filter(function(x) identical(x$id, "pa_reps"), flatten_options(get_analysis("dimensionality")$options))[[1]]
  expect_equal(option_auto_text(o, list(items = c("a", "b", "c"), cor_type = "auto"), ds, "es"), "100")
})
