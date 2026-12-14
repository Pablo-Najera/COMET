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

test_that("moderaci\u00f3n y mediaci\u00f3n moderada entre observadas coinciden con lavaan", {
  skip_if_not_installed("lavaan")
  set.seed(3); n <- 400
  x <- rnorm(n, 5, 2); w <- rnorm(n, 10, 3); m <- .5 * x + .3 * w + .2 * x * w / 3 + rnorm(n); y <- .4 * m + .2 * x + rnorm(n)
  d <- data.frame(x, w, m, y)
  o <- list(observed = c("x", "w", "m", "y"), exogenous = c("x", "w"), mediators = "m", endogenous = "y",
            paths = list(list(from = "x", to = "m"), list(from = "w", to = "m"), list(from = c("x", "w"), to = "m"),
                         list(from = "m", to = "y"), list(from = "x", to = "y")), boot = FALSE, plot_slopes = TRUE)
  r <- sem_run(d, o)
  dc <- d; dc$x <- dc$x - mean(dc$x); dc$w <- dc$w - mean(dc$w); dc$xw <- dc$x * dc$w
  sw <- sd(dc$w)
  ref <- lavaan::sem(sprintf("m ~ a1*x + w + a3*xw\ny ~ b*m + x\nlo := (a1 + a3*(-%.12f))*b\nimm := a3*b\ncs := a1 + a3*%.12f", sw, sw), dc, auto.cov.y = FALSE)
  pe <- lavaan::parameterEstimates(ref)
  dir <- tab_of(r, "^Efectos directos")
  expect_equal(dir$b[dir$label == "x \u00d7 w \u2192 m"], pe$est[pe$rhs == "xw" & pe$op == "~"], tolerance = 1e-6)
  cs <- tab_of(r, "condicionados")
  expect_equal(cs$b[3], pe$est[pe$lhs == "cs"], tolerance = 1e-6)
  ind <- tab_of(r, "indirectos")
  expect_equal(ind$b[ind$label == "x \u2192 m \u2192 y (w: \u22121 DT)"], pe$est[pe$lhs == "lo"], tolerance = 1e-6)
  expect_equal(ind$b[grepl("^\u00cdndice de mediaci\u00f3n moderada por w", ind$label)], pe$est[pe$lhs == "imm"], tolerance = 1e-6)
  expect_true(any(vapply(r$items, function(i) i$type == "plot" && grepl("Pendientes", localize(i$title)), TRUE)))
})

test_that("la interacci\u00f3n entre latentes coincide con semTools::indProd y lavaan", {
  skip_if_not_installed("lavaan"); skip_if_not_installed("semTools")
  set.seed(5); n <- 500
  X <- rnorm(n); W <- .3 * X + rnorm(n); Y <- .4 * X + .3 * W + .25 * X * W + rnorm(n)
  it <- function(f) sapply(1:3, function(i) .8 * f + rnorm(n, sd = .6))
  d <- data.frame(it(X), it(W), it(Y)); names(d) <- c(paste0("x", 1:3), paste0("w", 1:3), paste0("y", 1:3))
  o <- list(items = names(d), factors = list(list(name = "X", items = paste0("x", 1:3)), list(name = "W", items = paste0("w", 1:3)),
                                             list(name = "Y", items = paste0("y", 1:3))),
            exogenous = c("X", "W"), endogenous = "Y",
            paths = list(list(from = "X", to = "Y"), list(from = "W", to = "Y"), list(from = c("X", "W"), to = "Y")), boot = FALSE)
  r <- sem_run(d, o)
  dp <- semTools::indProd(d, var1 = paste0("x", 1:3), var2 = paste0("w", 1:3), match = TRUE, meanC = TRUE, residualC = FALSE, doubleMC = TRUE)
  pn <- setdiff(names(dp), names(d))
  ref <- lavaan::sem(paste("X =~ x1+x2+x3", "W =~ w1+w2+w3", "Y =~ y1+y2+y3", paste("XW =~", paste(pn, collapse = "+")), "Y ~ X + W + XW", sep = "\n"),
                     dp, auto.cov.y = FALSE)
  expect_equal(attr(tab_of(r, "^Ajuste"), "values")$chisq, unname(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
  pe <- lavaan::parameterEstimates(ref)
  expect_equal(tab_of(r, "^Efectos directos")$b, pe$est[pe$op == "~"], tolerance = 1e-6)
  # Las latentes producto no salen en el modelo de medida.
  expect_false(any(grepl("\u00d7", tab_of(r, "Modelo de medida")$factor)))
})

test_that("el multigrupo coincide con lavaan y compara los efectos", {
  skip_if_not_installed("lavaan"); skip_if_not_installed("semTools")
  hs <- lavaan::HolzingerSwineford1939
  o <- list(items = paste0("x", 1:9), group = "school",
            factors = list(list(name = "visual", items = paste0("x", 1:3)), list(name = "textual", items = paste0("x", 4:6)),
                           list(name = "speed", items = paste0("x", 7:9))),
            exogenous = "visual", mediators = "textual", endogenous = "speed",
            paths = list(list(from = "visual", to = "textual"), list(from = "textual", to = "speed"), list(from = "visual", to = "speed")),
            boot = FALSE)
  r <- sem_run(hs, o)
  ref <- lavaan::sem("visual =~ x1+x2+x3\ntextual =~ x4+x5+x6\nspeed =~ x7+x8+x9\ntextual ~ visual\nspeed ~ textual + visual", hs,
                     group = "school", group.equal = c("loadings", "intercepts"), auto.cov.y = FALSE)
  expect_equal(attr(tab_of(r, "^Ajuste"), "values")$chisq, unname(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
  pe <- lavaan::parameterEstimates(ref)
  dir <- tab_of(r, "^Efectos directos")
  expect_equal(dir$b, pe$est[pe$op == "~"], tolerance = 1e-6)
  expect_equal(unique(dir$group), c("Grant-White", "Pasteur"))
  cmp <- tab_of(r, "Comparaci\u00f3n de los efectos")
  w <- lavaan::lavTestWald(lavaan::sem("visual =~ x1+x2+x3\ntextual =~ x4+x5+x6\nspeed =~ x7+x8+x9\ntextual ~ c(a1, a2)*visual\nspeed ~ textual + visual",
                                       hs, group = "school", group.equal = c("loadings", "intercepts"), auto.cov.y = FALSE), "a1 == a2")
  expect_equal(cmp$stat[1], w$stat, tolerance = 1e-6)
  expect_true(any(vapply(r$items, function(i) i$type == "table" && grepl("Invarianza de medida", localize(i$title)), TRUE)))
  # Efecto igual en los grupos.
  o$paths[[1]]$geq <- TRUE
  r2 <- sem_run(hs, o)
  dir2 <- tab_of(r2, "^Efectos directos")
  expect_equal(dir2$b[1], dir2$b[4])
})

test_that("con sintaxis de lavaan se obtiene lo mismo que con el constructor", {
  skip_if_not_installed("lavaan")
  d <- lavaan::PoliticalDemocracy
  a <- get_analysis("sem")
  txt <- sem_builder_syntax(resolve_options(a, sem_opts(), comet_dataset(d)))
  expect_match(txt, "dem65 ~ p2\\*ind60 \\+ p3\\*dem60")
  r1 <- sem_run(d, sem_opts())
  r2 <- sem_run(d, list(syntax = txt, boot = FALSE))
  expect_equal(tab_of(r2, "^Efectos directos")$b, tab_of(r1, "^Efectos directos")$b, tolerance = 1e-8)
  expect_equal(attr(tab_of(r2, "^Ajuste"), "values")$chisq, attr(tab_of(r1, "^Ajuste"), "values")$chisq, tolerance = 1e-8)
  bad <- run_analysis("sem", d, list(syntax = "F =~ x1 + nada"))
  expect_true(any(vapply(bad$items, `[[`, "", "type") == "error"))
})

test_that("se importa el modelo de medida de un An\u00e1lisis factorial", {
  o <- list(model = "cfa", estimator = "MLR", factors = list(list(name = "A", items = c("a1", "a2", "a3")), list(name = "", items = "z")),
            error_cors = "a1 \u2013 a2")
  imp <- sem_import_measurement(o)
  expect_equal(length(imp$factors), 1)
  expect_equal(imp$items, c("a1", "a2", "a3"))
  expect_equal(imp$estimator, "MLR")
  expect_null(sem_import_measurement(list(model = "efa", estimator = "ML")))
})

test_that("las variables movidas a mano conservan su desplazamiento", {
  spec <- sem_spec(sem_opts())
  a <- sem_layout(spec, FALSE)
  b <- sem_layout(spec, FALSE, pos = list(dem60 = c(1, -2)))
  i <- match("dem60", a$nodes$name)
  expect_equal(b$nodes$x[i] - a$nodes$x[i], 1)
  expect_equal(b$nodes$y[i] - a$nodes$y[i], -2)
})

test_that("los gr\u00e1ficos de los an\u00e1lisis toman el tama\u00f1o guardado", {
  d <- example_dataset()
  o <- list(vars = "ansiedad_post", group = "grupo", plot_means = TRUE)
  p1 <- Filter(function(i) i$type == "plot", run_analysis("ttest_ind", d, o)$items)[[1]]
  expect_true(p1$resizable)
  o$.plot_sizes <- list("1" = list(w = 3.5, h = 2.5, title = plain_text(localize(p1$title))))
  p2 <- Filter(function(i) i$type == "plot", run_analysis("ttest_ind", d, o)$items)[[1]]
  expect_equal(c(p2$width, p2$height), c(3.5, 2.5))
  # Con otro título (otro gráfico en ese lugar), no se aplica.
  o$.plot_sizes[["1"]]$title <- "Otro"
  p3 <- Filter(function(i) i$type == "plot", run_analysis("ttest_ind", d, o)$items)[[1]]
  expect_equal(p3$width, p1$width)
})

test_that("la interacci\u00f3n latente \u00d7 observada est\u00e1 identificada (sin correlacionar errores por la observada)", {
  d <- example_dataset(); a <- get_analysis("sem")
  o <- resolve_options(a, list(items = paste0("apo", 1:4), observed = c("edad", "ansiedad_post"),
    factors = list(list(name = "Apoyo", items = paste0("apo", 1:4))), exogenous = c("Apoyo", "edad"), endogenous = "ansiedad_post",
    paths = list(list(from = c("Apoyo", "edad"), to = "ansiedad_post", type = "reg"))), d)
  spec <- sem_spec(o); al <- sem_aliases(spec)
  sx <- sem_syntax(spec, al, o$latent_scale, isTRUE(o$exo_cov))
  expect_false(grepl("q1_1 ~~ q1_2", sx$syntax, fixed = TRUE))
  id <- sem_identification(sx$syntax)
  expect_equal(nrow(id$bad), 0)
})

test_that("la tabla del modelo de medida tiene sus columnas (sin grupos)", {
  skip_if_not_installed("lavaan")
  r <- sem_run(lavaan::PoliticalDemocracy, sem_opts())
  for (it in r$items) if (it$type == "table" && grepl("^Modelo de medida", localize(it$title))) tb <- it
  expect_equal(vapply(tb$columns, `[[`, "", "name"), c("factor", "label", "b", "se", "z", "p", "ci", "beta"))
  expect_equal(nrow(tb$data), 11)
  expect_true(all(is.finite(tb$data$beta)))
})

test_that("se importan varios an\u00e1lisis factoriales y se renombran los factores repetidos", {
  i1 <- list(items = c("a1", "a2", "a3"), factors = list(list(name = "A", items = c("a1", "a2", "a3"))), error_cors = "a1 \u2013 a2", estimator = "ML")
  i2 <- list(items = c("b1", "b2", "a3"), factors = list(list(name = "A", items = c("b1", "b2", "a3"))), error_cors = character(0), estimator = "MLR")
  m <- sem_import_merge(list(i1, NULL, i2))
  expect_equal(vapply(m$factors, `[[`, "", "name"), c("A", "A (2)"))
  expect_equal(m$items, c("a1", "a2", "a3", "b1", "b2"))
  expect_equal(m$error_cors, "a1 \u2013 a2")
  expect_equal(m$estimator, "auto")
  expect_equal(m$shared, "a3")
  expect_null(sem_import_merge(list(NULL)))
})
