# Modelos de ecuaciones estructurales: contra lavaan.

sem_opts <- function(...) {
  o <- list(items = c(paste0("x", 1:3), paste0("y", 1:8)),
            factors = list(list(name = "ind60", items = c("x1", "x2", "x3")), list(name = "dem60", items = paste0("y", 1:4)),
                           list(name = "dem65", items = paste0("y", 5:8))),
            exogenous = "ind60", mediators = "dem60", endogenous = "dem65",
            paths = list(list(from = "ind60", to = "dem60"), list(from = "ind60", to = "dem65"), list(from = "dem60", to = "dem65")),
            error_cors = c("y1 \u2013 y5", "y2 \u2013 y4", "y2 \u2013 y6", "y3 \u2013 y7", "y4 \u2013 y8", "y6 \u2013 y8"), boot = FALSE)
  utils::modifyList(o, list(...))
}
# Con la clave de lo que se estima (como al pulsar «Estimar»).
sem_run <- function(data, o) {
  a <- get_analysis("sem")
  o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, comet_dataset(data))))
  run_analysis("sem", data, o)
}
tab_of <- function(r, pattern) {
  for (it in r$items) if (it$type == "table" && grepl(pattern, localize(it$title))) return(it$data)
  NULL
}

test_that("sin pulsar Estimar solo hay diagrama e identificaci\u00f3n", {
  skip_if_not_installed("lavaan")
  r <- run_analysis("sem", lavaan::PoliticalDemocracy, sem_opts())
  types <- vapply(r$items, `[[`, "", "type")
  expect_true("plot" %in% types)
  expect_false("table" %in% types)
  expect_true(any(grepl("Estimar", vapply(r$items[types == "note"], function(i) localize(i$text), ""))))
})

test_that("el modelo de PoliticalDemocracy coincide con lavaan", {
  skip_if_not_installed("lavaan")
  d <- lavaan::PoliticalDemocracy
  r <- sem_run(d, sem_opts())
  ref <- lavaan::sem(paste("ind60 =~ x1 + x2 + x3", "dem60 =~ y1 + y2 + y3 + y4", "dem65 =~ y5 + y6 + y7 + y8",
                           "dem60 ~ a*ind60", "dem65 ~ ind60 + b*dem60", "y1 ~~ y5", "y2 ~~ y4 + y6", "y3 ~~ y7", "y4 ~~ y8", "y6 ~~ y8",
                           "ind := a*b", sep = "\n"), d)
  fit <- attr(tab_of(r, "^Ajuste"), "values")
  expect_equal(fit$chisq, unname(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
  expect_equal(fit$df, 35)
  pe <- lavaan::parameterEstimates(ref, standardized = TRUE)
  dir <- tab_of(r, "^Efectos directos")
  expect_equal(dir$b, pe$est[pe$op == "~"], tolerance = 1e-6)
  expect_equal(dir$beta, pe$std.all[pe$op == "~"], tolerance = 1e-6)
  ind <- tab_of(r, "indirectos")
  expect_equal(ind$b[1], pe$est[pe$lhs == "ind"], tolerance = 1e-6)
  expect_equal(ind$se[1], pe$se[pe$lhs == "ind"], tolerance = 1e-6)
  r2 <- tab_of(r, "Varianza explicada")
  expect_equal(r2$r2, unname(lavaan::lavInspect(ref, "rsquare")[c("dem60", "dem65")]), tolerance = 1e-6)
  meas <- tab_of(r, "Modelo de medida")
  expect_equal(meas$beta, pe$std.all[pe$op == "=~"], tolerance = 1e-6)
})

test_that("path analysis con variables observadas, efectos iguales y bootstrap", {
  skip_if_not_installed("lavaan")
  set.seed(1)
  n <- 200
  x <- rnorm(n); m <- .5 * x + rnorm(n); w <- .3 * x + rnorm(n); y <- .4 * m + .4 * w + .2 * x + rnorm(n)
  d <- data.frame(x, m, w, y)
  o <- list(observed = c("x", "m", "w", "y"), exogenous = "x", mediators = c("m", "w"), endogenous = "y",
            paths = list(list(from = "x", to = "m"), list(from = "x", to = "w"), list(from = "m", to = "y", eq = "a"),
                         list(from = "w", to = "y", eq = "a"), list(from = "x", to = "y")),
            boot = TRUE, n_boot = 200, seed = 7)
  r <- sem_run(d, o)
  ref <- lavaan::sem("m ~ p1*x\nw ~ p2*x\ny ~ e*m + e*w + p5*x\ni1 := p1*e\ni2 := p2*e", d, auto.cov.y = FALSE,
                     se = "bootstrap", bootstrap = 200, iseed = 7)
  pe <- lavaan::parameterEstimates(ref, boot.ci.type = "perc")
  dir <- tab_of(r, "^Efectos directos")
  expect_equal(dir$b, pe$est[pe$op == "~"], tolerance = 1e-6)
  expect_equal(dir$b[3], dir$b[4])
  ind <- tab_of(r, "indirectos")
  expect_equal(ind$b[1:2], pe$est[pe$op == ":="], tolerance = 1e-6)
  expect_match(ind$ci[1], format_ci(pe$ci.lower[pe$lhs == "i1"], pe$ci.upper[pe$lhs == "i1"], 2, "es"), fixed = TRUE)
  # Indirecto total y total de x sobre y.
  expect_true(any(grepl("^Indirecto total: x", ind$label)))
  expect_true(any(grepl("^Total: x", ind$label)))
})

test_that("la identificaci\u00f3n se detecta sin datos", {
  skip_if_not_installed("lavaan")
  o <- list(factors = list(list(name = "A", items = c("x1", "x2"))), observed = "z", exogenous = "A", endogenous = "z")
  spec <- sem_spec(o)
  id <- sem_identification(sem_syntax(spec, sem_aliases(spec))$syntax)
  expect_false(id$identified)
  o$paths <- list(list(from = "A", to = "z"))
  spec <- sem_spec(o)
  expect_true(sem_identification(sem_syntax(spec, sem_aliases(spec))$syntax)$identified)
  # Efecto directo y covarianza entre las mismas variables: no identificado, y se señalan.
  o2 <- list(items = c("x1", "x2", "x3", "y1", "y2", "y3"),
             factors = list(list(name = "A", items = c("x1", "x2", "x3")), list(name = "B", items = c("y1", "y2", "y3"))),
             observed = "z", exogenous = c("A", "B"), endogenous = "z",
             paths = list(list(from = "A", to = "z"), list(from = "B", to = "z"), list(from = "A", to = "z", type = "cov")))
  spec <- sem_spec(o2)
  al <- sem_aliases(spec)
  id <- sem_identification(sem_syntax(spec, al)$syntax)
  expect_false(id$identified)
  expect_true(any(id$bad$op == "~~" & id$bad$lhs == al$lv[["A"]] & id$bad$rhs == al$ov[["z"]]))
  r <- run_analysis("sem", data.frame(x1 = rnorm(50), x2 = rnorm(50), x3 = rnorm(50), y1 = rnorm(50), y2 = rnorm(50), y3 = rnorm(50),
                                      z = rnorm(50)), o2)
  expect_true(any(vapply(r$items, `[[`, "", "type") == "error"))
})

test_that("los efectos se normalizan seg\u00fan los papeles y se detectan los ciclos", {
  roles <- list(exo = "x", med = c("m1", "m2"), endo = "y")
  p <- normalize_paths(list(list(from = "y", to = "x"), list(from = "x", to = "m1"), list(from = "x", to = "m1"),
                            list(from = "m1", to = "m1"), list(from = "y", to = "m1", type = "cov")), roles)
  expect_length(p, 2)
  expect_equal(p[[1]]$to, "m1")
  expect_equal(p[[2]]$type, "cov")
  spec <- sem_spec(list(observed = c("x", "m1", "m2", "y"), exogenous = "x", mediators = c("m1", "m2"), endogenous = "y",
                        paths = list(list(from = "m1", to = "m2"), list(from = "m2", to = "m1"))))
  expect_setequal(sem_cycle(spec), c("m1", "m2"))
  # Caminos indirectos en serie.
  spec <- sem_spec(list(observed = c("x", "m1", "m2", "y"), exogenous = "x", mediators = c("m1", "m2"), endogenous = "y",
                        paths = list(list(from = "x", to = "m1"), list(from = "m1", to = "m2"), list(from = "m2", to = "y"))))
  ind <- sem_indirect_paths(spec)
  expect_true(any(vapply(ind, function(z) identical(z, c("x", "m1", "m2", "y")), TRUE)))
})

test_that("el diagrama se dibuja con las posiciones de las variables", {
  skip_if_not_installed("lavaan")
  spec <- sem_spec(sem_opts())
  d <- sem_diagram(spec, show_items = TRUE, coef = list("reg:ind60>dem60" = ".45***"), r2 = list(dem65 = "R\u00b2 = .9"))
  expect_s3_class(d$plot, "ggplot")
  expect_equal(vapply(d$nodes, `[[`, "", "name"), c("ind60", "dem60", "dem65"))
  x <- vapply(d$nodes, `[[`, 1, "x")
  expect_true(all(diff(x) > 0))
  expect_true(all(vapply(d$nodes, function(n) n$x >= 0 && n$x + n$w <= 1 && n$y >= 0 && n$y + n$h <= 1, TRUE)))
})
