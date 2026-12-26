# Escala de las latentes (0.2.5): por defecto, varianza en 1. El ajuste y los
# resultados estandarizados deben ser los mismos que con la primera carga en 1.
datos_esc <- function() {
  set.seed(11); n <- 500; g <- rep(1:2, each = n / 2)
  A <- rnorm(n) * c(1, 1.6)[g]; B <- .4 * A + rnorm(n); Y <- .4 * A + .3 * B + .2 * A * B + rnorm(n) * c(1, 1.3)[g]
  it <- function(f, p) { x <- sapply(c(.9, .8, .7), function(k) k * f + rnorm(n, 0, .7)); colnames(x) <- paste0(p, 1:3); x }
  d <- data.frame(it(A, "a"), it(B, "b"), it(Y, "y"), g = g)
  ds <- comet_dataset(d, "esc")
  for (v in names(d)) ds <- set_measure(ds, v, if (v == "g") "nominal" else "continuous")
  ds
}
ef <- function(f, t) list(from = f, to = t, type = "reg", eq = "")
fa <- function(n, p) list(name = n, items = paste0(p, 1:3))
base_esc <- function(...) c(list(items = c(outer(1:3, c("a", "b", "y"), function(i, p) paste0(p, i))),
  factors = list(fa("A", "a"), fa("B", "b"), fa("Y", "y")), exogenous = "A", mediators = "B", endogenous = "Y",
  paths = list(ef("A", "B"), ef("B", "Y"), ef("A", "Y")), estimator = "ML"), list(...))
estima_esc <- function(o, ds) {
  a <- get_analysis("sem"); o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, ds)))
  run_analysis("sem", ds, o)
}
tablas_esc <- function(o, ds, escala) {
  o$latent_scale <- escala; r <- estima_esc(o, ds)
  t <- Filter(function(i) identical(i$type, "table"), r$items)
  stats::setNames(lapply(t, `[[`, "data"), make.unique(vapply(t, function(i) localize(i$title), "")))
}
misma <- function(o, ds) {
  a <- tablas_esc(o, ds, "first"); b <- tablas_esc(o, ds, "var")
  expect_identical(names(a), names(b)); expect_gt(length(a), 3)
  for (k in names(a)) for (cl in intersect(names(a[[k]]), c("chisq", "df", "cfi", "rmsea", "srmr", "aic", "bic", "beta", "r2", "omega")))
    if (is.numeric(a[[k]][[cl]])) expect_equal(a[[k]][[cl]], b[[k]][[cl]], tolerance = 2e-3, info = paste(k, cl))
  fit <- lapply(list(a, b), function(x) attr(x[[1]], "values")[c("chisq", "df")])
  expect_length(unlist(fit), 4); expect_equal(fit[[1]], fit[[2]], tolerance = 1e-4)
}

test_that("por defecto se fija la varianza", {
  o <- resolve_options(get_analysis("sem"), base_esc(), datos_esc())
  expect_equal(o$latent_scale, "var")
})

test_that("un grupo: mediaci\u00f3n, cargas igualadas y moderaci\u00f3n latente", {
  ds <- datos_esc()
  misma(base_esc(), ds)
  misma(base_esc(equalities = lapply(1:3, function(i) list(key = paste0("load:A>a", i), eq = "q"))), ds)
  mo <- base_esc(); mo$exogenous <- c("A", "B"); mo$mediators <- NULL
  mo$paths <- list(ef("A", "Y"), ef("B", "Y"), ef(c("A", "B"), "Y"))
  misma(mo, ds)
  misma(c(mo, list(group = "g", inv_level = "metric", invariance = FALSE)), ds)
  misma(c(mo, list(group = "g", inv_level = "configural", invariance = FALSE)), ds)
})

test_that("multigrupo: en cada nivel de invarianza, y con cargas liberadas", {
  ds <- datos_esc(); lib <- function(i) paste0(inv_prefixes()[["load"]], paste0("a", i))
  for (l in c("configural", "metric", "scalar", "strict")) misma(base_esc(group = "g", inv_level = l, invariance = FALSE), ds)
  misma(base_esc(group = "g", inv_level = "scalar", invariance = FALSE, inv_free = lib(1)), ds)
  misma(base_esc(group = "g", inv_level = "scalar", invariance = FALSE, inv_free = lib(1:3)), ds)
})

test_that("con sintaxis propia, la escala es la de lavaan aunque la opci\u00f3n sea la varianza", {
  id <- sem_identification("A =~ a1 + a2 + a3", "first")
  expect_equal(nrow(id$bad), 0)
  r <- estima_esc(base_esc(syntax = "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nB ~ A"), datos_esc())
  expect_no_match(paste(unlist(lapply(r$items, function(i) c(i$text, i$note))), collapse = " "), "no identificad|no est\u00e1 identificad")
  expect_gt(length(Filter(function(i) identical(i$type, "table"), r$items)), 2)
})

test_that("con la varianza en 1 coincide con lavaan (std.lv), tambi\u00e9n en multigrupo", {
  ds <- datos_esc(); d <- ds$data
  m <- "A =~ a1+a2+a3\nB =~ b1+b2+b3\nY =~ y1+y2+y3\nB ~ A\nY ~ B + A"
  efectos <- function(o) { t <- tablas_esc(o, ds, "var"); t[[grep("^Efectos directos", names(t))[1]]] }
  pe <- lavaan::parameterEstimates(lavaan::sem(m, d, std.lv = TRUE))
  e <- efectos(base_esc())
  expect_equal(e$b, pe$est[pe$op == "~"], tolerance = 1e-4); expect_equal(e$se, pe$se[pe$op == "~"], tolerance = 1e-4)
  # Con std.lv y cargas iguales, lavaan tambi\u00e9n libera la varianza desde el segundo grupo.
  f <- lavaan::sem(m, d, std.lv = TRUE, group = "g", group.label = c("1", "2"), group.equal = c("loadings", "intercepts"))
  pe <- lavaan::parameterEstimates(f); t <- tablas_esc(base_esc(group = "g", inv_level = "scalar", invariance = FALSE), ds, "var")
  expect_equal(unname(attr(t[[1]], "values")$chisq), as.numeric(lavaan::fitMeasures(f, "chisq")), tolerance = 1e-5)
  expect_equal(t[[grep("^Efectos directos", names(t))[1]]]$b, pe$est[pe$op == "~"], tolerance = 1e-4)
})

test_that("de la sintaxis se puede volver al constructor, que conserva el modelo", {
  a <- get_analysis("sem"); ds <- datos_esc()
  oculta <- function(o, id) {
    v <- option_visibility(a, resolve_options(a, o, ds)); f <- flatten_options(a$options)
    Filter(function(x) x$id == id, f)[[1]]$key %in% v
  }
  o <- base_esc(); s <- base_esc(syntax = sem_builder_syntax(resolve_options(a, base_esc(), ds)))
  expect_true(oculta(o, "to_builder")); expect_false(oculta(o, "to_syntax"))
  expect_false(oculta(s, "to_builder")); expect_true(oculta(s, "to_syntax"))
  # Al borrar la sintaxis (lo que hace el bot\u00f3n), el modelo es el de antes.
  s$syntax <- ""
  expect_equal(sem_spec(resolve_options(a, s, ds)), sem_spec(resolve_options(a, o, ds)))
})
