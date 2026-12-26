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
  # Las referencias de lavaan de este archivo usan la primera carga fijada en 1.
  if (is.null(o$latent_scale)) o$latent_scale <- "first"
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
  expect_equal(fit$chisq, as.numeric(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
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
  # Mediación con efecto directo y residuos de la mediadora y la endógena
  # correlacionados: no identificado, y se señalan.
  o2 <- list(items = c("x1", "x2", "x3"),
             factors = list(list(name = "A", items = c("x1", "x2", "x3"))),
             observed = c("m", "z"), exogenous = "A", mediators = "m", endogenous = "z",
             paths = list(list(from = "A", to = "m"), list(from = "m", to = "z"), list(from = "A", to = "z"),
                          list(from = "m", to = "z", type = "cov")))
  spec <- sem_spec(o2)
  al <- sem_aliases(spec)
  id <- sem_identification(sem_syntax(spec, al)$syntax)
  expect_false(id$identified)
  expect_true(any(id$bad$op == "~~" & id$bad$lhs == al$ov[["m"]] & id$bad$rhs == al$ov[["z"]]))
  # Una exógena y el residuo de una endógena no se pueden correlacionar (Pablo, 17-12).
  o3 <- o2; o3$paths <- list(list(from = "A", to = "z", type = "cov"))
  expect_length(sem_spec(o3)$paths, 0)
  r <- run_analysis("sem", data.frame(x1 = rnorm(50), x2 = rnorm(50), x3 = rnorm(50), m = rnorm(50), z = rnorm(50)), o2)
  expect_true(any(vapply(r$items, `[[`, "", "type") == "error"))
})

test_that("los efectos se normalizan seg\u00fan los papeles y se detectan los ciclos", {
  roles <- list(exo = "x", med = c("m1", "m2"), endo = "y")
  p <- normalize_paths(list(list(from = "y", to = "x"), list(from = "x", to = "m1"), list(from = "x", to = "m1"),
                            list(from = "m1", to = "m1"), list(from = "y", to = "m1", type = "cov")), roles)
  # Los efectos pueden ir entre dos variables cualesquiera (Pablo, 19-12); no a s\u00ed mismas ni repetidos.
  expect_length(p, 3)
  expect_equal(vapply(p, `[[`, "", "to"), c("x", "m1", "m1"))
  expect_equal(p[[3]]$type, "cov")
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
  expect_equal(ind$b[ind$label == "x \u2192 m \u2192 y (w: \u22121 *DT*)"], pe$est[pe$lhs == "lo"], tolerance = 1e-6)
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
  expect_equal(attr(tab_of(r, "^Ajuste"), "values")$chisq, as.numeric(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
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
  # Grupos en el orden de las categorías (Grant-White, Pasteur): sin
  # group.label, lavaan los ordena por aparición en los datos (Pasteur primero).
  ref <- lavaan::sem("visual =~ x1+x2+x3\ntextual =~ x4+x5+x6\nspeed =~ x7+x8+x9\ntextual ~ visual\nspeed ~ textual + visual", hs,
                     group = "school", group.equal = c("loadings", "intercepts"), auto.cov.y = FALSE, group.label = levels(hs$school))
  expect_equal(attr(tab_of(r, "^Ajuste"), "values")$chisq, as.numeric(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
  pe <- lavaan::parameterEstimates(ref)
  dir <- tab_of(r, "^Efectos directos")
  expect_equal(dir$b, pe$est[pe$op == "~"], tolerance = 1e-6)
  expect_equal(unique(dir$group), c("Grant-White", "Pasteur"))
  cmp <- tab_of(r, "Comparaci\u00f3n de los efectos")
  w <- lavaan::lavTestWald(lavaan::sem("visual =~ x1+x2+x3\ntextual =~ x4+x5+x6\nspeed =~ x7+x8+x9\ntextual ~ c(a1, a2)*visual\nspeed ~ textual + visual",
                                       hs, group = "school", group.equal = c("loadings", "intercepts"), auto.cov.y = FALSE,
                                       group.label = levels(hs$school)), "a1 == a2")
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
  txt <- sem_builder_syntax(resolve_options(a, sem_opts(latent_scale = "first"), comet_dataset(d)))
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

test_that("los indicadores movidos a mano conservan su desplazamiento y siguen a su latente", {
  spec <- sem_spec(sem_opts())
  a <- sem_layout(spec, TRUE)
  it <- a$items$name[a$items$latent == "ind60"][1]
  key <- paste0("ind60::", it)
  b <- sem_layout(spec, TRUE, pos = stats::setNames(list(c(-1, .5)), key))
  r <- which(a$items$latent == "ind60" & a$items$name == it)
  expect_equal(b$items$x[r] - a$items$x[r], -1)
  expect_equal(b$items$y[r] - a$items$y[r], .5)
  # Mover la latente mueve tambi\u00e9n sus indicadores.
  c2 <- sem_layout(spec, TRUE, pos = list(ind60 = c(2, 0)))
  rr <- which(a$items$latent == "ind60")
  expect_equal(c2$items$x[rr] - a$items$x[rr], rep(2, length(rr)))
})

test_that("el diagrama pasa al navegador los indicadores y los efectos (para moderar arrastrando)", {
  skip_if_not_installed("lavaan")
  spec <- sem_spec(sem_opts())
  d <- sem_diagram(spec, show_items = TRUE)
  nm <- vapply(d$items, `[[`, "", "name")
  expect_true(all(grepl("::", nm, fixed = TRUE)))
  expect_true(length(d$edges) >= 1)
  e <- d$edges[[1]]
  expect_true(all(c("from", "to", "x1", "y1", "x2", "y2") %in% names(e)))
  expect_true(all(vapply(d$edges, function(e) all(c(e$x1, e$x2, e$y1, e$y2) >= -1e-6 & c(e$x1, e$x2, e$y1, e$y2) <= 1 + 1e-6), TRUE)))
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
  expect_equal(vapply(tb$columns, `[[`, "", "name"), c("factor", "label", "b", "se", "ci", "z", "p", "beta"))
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

# Variables categóricas ------------------------------------------------------
sem_cat_data <- function() {
  set.seed(11); n <- 600
  g <- sample(c("A", "B", "C"), n, TRUE); x <- rnorm(n); gb <- g == "B"; gc <- g == "C"
  m <- .3 * x + .4 * gb - .2 * gc + .3 * x * gb - .25 * x * gc + rnorm(n)
  y <- .5 * m + .2 * x + .3 * gb + rnorm(n)
  data.frame(x = x, g = g, m = m, y = y, stringsAsFactors = FALSE)
}
sem_run_ds <- function(ds, o) {
  # Las referencias de lavaan de este archivo usan la primera carga fijada en 1.
  if (is.null(o$latent_scale)) o$latent_scale <- "first"
  a <- get_analysis("sem")
  o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, ds)))
  run_analysis("sem", ds, o)
}

test_that("una nominal modera un efecto y la mediaci\u00f3n (ficticias, como lavaan)", {
  skip_if_not_installed("lavaan")
  df <- sem_cat_data(); ds <- comet_dataset(df)
  o <- list(observed = c("x", "g", "m", "y"), exogenous = c("x", "g"), mediators = "m", endogenous = "y", center = FALSE,
            paths = list(list(from = "x", to = "m"), list(from = "g", to = "m"), list(from = c("x", "g"), to = "m"),
                         list(from = "m", to = "y"), list(from = "x", to = "y"), list(from = "g", to = "y")))
  r <- sem_run_ds(ds, o)
  D <- data.frame(x = df$x, m = df$m, y = df$y, B = as.numeric(df$g == "B"), C = as.numeric(df$g == "C"))
  D$xB <- D$x * D$B; D$xC <- D$x * D$C
  f <- lavaan::sem("m ~ a1*x + B + C + a3*xB + a4*xC
                    y ~ b*m + x + B + C
                    sA := a1*b; sB := (a1+a3)*b; sC := (a1+a4)*b; dB := a3*b; dC := a4*b
                    cA := a1; cB := a1 + a3; cC := a1 + a4", D)
  pe <- lavaan::parameterEstimates(f)
  ref <- function(l) pe[pe$lhs == l & pe$op == ":=", ]
  dir <- tab_of(r, "^Efectos directos")
  expect_equal(dir$b[dir$label == "x \u00d7 g = B \u2192 m"], pe$est[pe$label == "a3"], tolerance = 1e-5)
  cs <- tab_of(r, "^Efectos condicionados")
  expect_equal(cs$b, c(ref("cA")$est, ref("cB")$est, ref("cC")$est), tolerance = 1e-5)
  expect_equal(cs$se, c(ref("cA")$se, ref("cB")$se, ref("cC")$se), tolerance = 1e-4)
  ind <- tab_of(r, "^Efectos indirectos")
  ci <- ind[grepl("^x \u2192 m \u2192 y \\(g = ", ind$label), ]
  expect_equal(ci$b, c(ref("sA")$est, ref("sB")$est, ref("sC")$est), tolerance = 1e-5)
  dd <- ind[grepl("^Diferencia del efecto indirecto", ind$label), ]
  expect_equal(dd$b, c(ref("dB")$est, ref("dC")$est), tolerance = 1e-5)
  expect_equal(dd$se, c(ref("dB")$se, ref("dC")$se), tolerance = 1e-4)
  # La categórica modera el efecto de x, no al revés.
  expect_false(any(grepl("\\(x: ", ind$label)))
  jt <- tab_of(r, "^Pruebas conjuntas")
  w <- lavaan::lavTestWald(f, "a3 == 0\na4 == 0")
  expect_equal(jt$stat[jt$label == "x \u00d7 g \u2192 m"], w$stat, tolerance = 1e-5)
  expect_equal(jt$df[jt$label == "x \u00d7 g \u2192 m"], 2)
})

test_that("interacci\u00f3n latente \u00d7 nominal: indicadores producto con los errores compartidos correlacionados", {
  skip_if_not_installed("lavaan")
  set.seed(5); n <- 800
  g <- sample(c("A", "B", "C"), n, TRUE); F <- rnorm(n)
  Y <- .4 * F + .3 * F * (g == "B") - .3 * F * (g == "C") + .2 * (g == "B") + rnorm(n)
  it <- function() .7 * F + rnorm(n, 0, .6)
  df <- data.frame(x1 = it(), x2 = it(), x3 = it(), g = g, y = Y, stringsAsFactors = FALSE)
  r <- sem_run_ds(comet_dataset(df), list(items = c("x1", "x2", "x3"), factors = list(list(name = "Fx", items = c("x1", "x2", "x3"))),
                                          observed = c("g", "y"), exogenous = c("Fx", "g"), endogenous = "y",
                                          paths = list(list(from = "Fx", to = "y"), list(from = "g", to = "y"), list(from = c("Fx", "g"), to = "y"))))
  D <- df; D$B <- as.numeric(g == "B"); D$C <- as.numeric(g == "C")
  dc <- function(a, b) { q <- (a - mean(a)) * (b - mean(b)); q - mean(q) }
  for (j in 1:3) { D[[paste0("qb", j)]] <- dc(D[[paste0("x", j)]], D$B); D[[paste0("qc", j)]] <- dc(D[[paste0("x", j)]], D$C) }
  mB <- mean(D$B); mC <- mean(D$C)
  f <- lavaan::sem(paste0("F =~ x1 + x2 + x3\nIB =~ qb1 + qb2 + qb3\nIC =~ qc1 + qc2 + qc3\nqb1 ~~ qc1\nqb2 ~~ qc2\nqb3 ~~ qc3\n",
                          "y ~ b1*F + B + C + b3*IB + b4*IC\n",
                          # Se estima lo dibujado (0.1.10): la latente covar\u00eda con la nominal y
                          # los productos con todas las ex\u00f3genas (no 0, como har\u00eda fixed.x).
                          "F ~~ B + C\nB ~~ C\nIB ~~ F + B + C + IC\nIC ~~ F + B + C\n",
                          "sA := b1 - b3*", mB, " - b4*", mC, "\nsB := b1 + b3*(1 - ", mB, ") - b4*", mC, "\nsC := b1 - b3*", mB, " + b4*(1 - ", mC, ")"),
                   D, fixed.x = FALSE, auto.cov.y = FALSE)
  fit <- attr(tab_of(r, "^Ajuste"), "values")
  expect_equal(fit$chisq, as.numeric(lavaan::fitMeasures(f, "chisq")), tolerance = 1e-5)
  pe <- lavaan::parameterEstimates(f)
  expect_equal(tab_of(r, "^Efectos condicionados")$b, pe$est[pe$op == ":="], tolerance = 1e-5)
})

test_that("ordinales ex\u00f3genas: cuantitativas por defecto o categ\u00f3ricas; las categ\u00f3ricas solo son ex\u00f3genas", {
  skip_if_not_installed("lavaan")
  ds <- example_dataset()
  base <- list(observed = c("satisfaccion", "ansiedad_pre", "ansiedad_post"), exogenous = c("satisfaccion", "ansiedad_pre"),
               endogenous = "ansiedad_post",
               paths = list(list(from = "satisfaccion", to = "ansiedad_post"), list(from = "ansiedad_pre", to = "ansiedad_post")))
  r <- sem_run_ds(ds, base)
  expect_true(any(grepl("entran como cuantitativas", vapply(r$items, function(i) if (i$type == "note") localize(i$text) else "", ""))))
  expect_match(tab_of(r, "^Ajuste")$model %||% "", "")
  expect_false(any(grepl("ULSMV", unlist(lapply(r$items, function(i) if (i$type == "table") unlist(lapply(i$notes, localize)))))))
  r2 <- sem_run_ds(ds, c(base, list(ord_categorical = TRUE, reference = "last")))
  expect_equal(tab_of(r2, "^Efectos directos")$label[1:2], c("satisfaccion = Baja \u2192 ansiedad_post", "satisfaccion = Media \u2192 ansiedad_post"))
  expect_equal(tab_of(r2, "^Pruebas conjuntas")$df, 2)
  o <- base; o$exogenous <- "ansiedad_pre"; o$endogenous <- c("ansiedad_post", "satisfaccion")
  o$paths <- list(list(from = "ansiedad_pre", to = "satisfaccion"))
  r3 <- sem_run_ds(ds, c(o, list(ord_categorical = TRUE)))
  expect_true(any(vapply(r3$items, `[[`, "", "type") == "error"))
})

test_that("covarianzas entre exógenas quitadas, residuos correlacionados e igualdades de varios tipos", {
  skip_if_not_installed("lavaan")
  set.seed(3)
  n <- 300
  f1 <- rnorm(n); f2 <- .4 * f1 + rnorm(n)
  d <- data.frame(a1 = f1 + rnorm(n, sd = .6), a2 = f1 + rnorm(n, sd = .6), a3 = f1 + rnorm(n, sd = .6),
                  b1 = f2 + rnorm(n, sd = .6), b2 = f2 + rnorm(n, sd = .6), b3 = f2 + rnorm(n, sd = .6),
                  x = rnorm(n), w = rnorm(n))
  d$m1 <- .4 * f1 + .3 * d$x + rnorm(n); d$m2 <- .3 * f1 + rnorm(n); d$y <- .3 * d$m1 + .3 * d$m2 + rnorm(n)
  base <- list(items = c(paste0("a", 1:3), paste0("b", 1:3)),
               factors = list(list(name = "A", items = paste0("a", 1:3)), list(name = "B", items = paste0("b", 1:3))),
               observed = c("x", "w", "m1", "m2", "y"), exogenous = c("A", "x", "w"), mediators = c("m1", "m2"), endogenous = c("y", "B"),
               paths = list(list(from = "A", to = "m1"), list(from = "x", to = "m1"), list(from = "A", to = "m2"),
                            list(from = "m1", to = "y"), list(from = "m2", to = "y"), list(from = "w", to = "B"),
                            list(from = "x", to = "w", type = "nocov"), list(from = "m1", to = "m2", type = "cov")),
               equalities = list(list(key = "load:A>a2", eq = "a"), list(key = "load:A>a3", eq = "a"),
                                 list(key = "reg:m1>y", eq = "b"), list(key = "reg:m2>y", eq = "b"),
                                 list(key = "var:a1", eq = "c"), list(key = "var:b1", eq = "c"),
                                 # Una letra en dos tipos: vale para el primero.
                                 list(key = "var:a2", eq = "a")))
  spec <- sem_spec(base)
  expect_equal(spec$nocov, list(c("w", "x")))
  expect_equal(spec$eqs[["var:a2"]], NULL)
  al <- sem_aliases(spec)
  sx <- sem_syntax(spec, al)
  expect_true(sx$free_x)
  expect_match(sx$syntax, paste0(al$ov[["x"]], " ~~ 0\\*", al$ov[["w"]]), fixed = FALSE)
  expect_match(sx$syntax, "q_a\\*v2 \\+ q_a\\*v3")
  # Contra lavaan con la sintaxis escrita a mano.
  r <- sem_run(d, base)
  fit <- lavaan::sem(paste("A =~ a1 + L*a2 + L*a3", "B =~ b1 + b2 + b3", "m1 ~ A + x", "m2 ~ A", "y ~ e*m1 + e*m2", "B ~ w",
                           "m1 ~~ m2", "x ~~ 0*w", "A ~~ x", "A ~~ w", "a1 ~~ v*a1", "b1 ~~ v*b1", sep = "\n"),
                     data = d, fixed.x = FALSE, auto.cov.y = FALSE)
  fm <- lavaan::fitMeasures(fit, c("chisq", "df"))
  tabs <- Filter(function(x) x$type == "table", r$items)
  fit_tab <- attr(Filter(function(x) grepl("Ajuste|fit", localize(x$title, "es")), tabs)[[1]]$data, "values")
  expect_equal(unname(fit_tab$chisq[1]), unname(fm[["chisq"]]), tolerance = 1e-4)
  expect_equal(unname(fit_tab$df[1]), unname(fm[["df"]]))
  # Lista de parámetros para Igualar: de todos los tipos que hay.
  pl <- sem_param_list(base, d)
  expect_true(all(c("reg", "load", "cov", "var") %in% vapply(pl, `[[`, "", "type")))
  expect_false("cov:w|x" %in% vapply(pl, `[[`, "", "key"))
  expect_true("cov:m1|m2" %in% vapply(pl, `[[`, "", "key"))
})

test_that("los papeles salen de los efectos: ex\u00f3genas que reciben efectos y mediadoras (Pablo, 19-12)", {
  o <- list(observed = c("x", "w", "m", "y"), exogenous = c("x", "w"), endogenous = c("m", "y"),
            paths = list(list(from = "x", to = "m"), list(from = "m", to = "y")))
  r <- sem_roles(o)
  expect_equal(r$exo, c("x", "w")); expect_equal(r$med, "m"); expect_equal(r$endo, "y")
  # Un efecto hacia una ex\u00f3gena la convierte en end\u00f3gena (y su covarianza quitada deja de tener sentido).
  o2 <- o; o2$paths <- c(o$paths, list(list(from = "x", to = "w"), list(from = "x", to = "w", type = "nocov")))
  r2 <- sem_roles(o2)
  expect_equal(r2$exo, "x"); expect_equal(r2$endo, c("w", "y"))
  expect_false(any(vapply(sem_spec(o2)$paths, function(p) p$type == "nocov", TRUE)))
  ch <- sem_role_changes(o, o2)
  expect_equal(ch$to_endo, "w"); expect_length(ch$to_exo, 0)
  expect_equal(sem_role_changes(o2, o)$to_exo, "w")
  # Las end\u00f3genas de la caja lo siguen siendo aunque a\u00fan no reciban efectos.
  expect_true("y" %in% sem_roles(list(exogenous = "x", endogenous = "y"))$endo)
  # Proyectos anteriores: las mediadoras pasan a la caja de end\u00f3genas.
  ro <- resolve_options(get_analysis("sem"), list(observed = c("x", "m", "y"), exogenous = "x", mediators = "m", endogenous = "y",
                                                  paths = list(list(from = "x", to = "m"), list(from = "m", to = "y"))))
  expect_setequal(ro$endogenous, c("m", "y"))
  expect_length(ro$paths, 2)
  expect_equal(sem_roles(ro)$med, "m")
  # El modelo estimado con una ex\u00f3gena convertida coincide con lavaan.
  set.seed(4); n <- 200
  d <- data.frame(x = rnorm(n)); d$w <- .5 * d$x + rnorm(n); d$m <- .4 * d$w + rnorm(n); d$y <- .3 * d$m + .2 * d$x + rnorm(n)
  o3 <- list(observed = c("x", "w", "m", "y"), exogenous = c("x", "w"), endogenous = c("m", "y"),
             paths = list(list(from = "x", to = "w"), list(from = "w", to = "m"), list(from = "m", to = "y"), list(from = "x", to = "y")))
  r3 <- sem_run(d, o3)
  expect_false(any(vapply(r3$items, `[[`, "", "type") == "error"))
  fit <- lavaan::sem("w ~ x\n m ~ w\n y ~ m + x", data = d)
  pe <- lavaan::parameterEstimates(fit)
  expect_equal(sort(tab_of(r3, "^Efectos directos")$b), sort(pe$est[pe$op == "~"]), tolerance = 1e-6)
  expect_equal(attr(tab_of(r3, "^Ajuste"), "values")$chisq, as.numeric(lavaan::fitMeasures(fit, "chisq")), tolerance = 1e-6)
})

test_that("una variable movida a mano se queda donde estaba al cambiar de columna (Pablo, 19-12)", {
  o <- list(observed = c("x", "w", "m", "y"), exogenous = c("x", "w"), endogenous = c("m", "y"),
            paths = list(list(from = "x", to = "m"), list(from = "m", to = "y")), .sem_pos = list(w = c(.5, -.3)))
  o2 <- o; o2$paths <- c(o$paths, list(list(from = "x", to = "w")))
  before <- sem_layout(sem_spec(o), pos = o$.sem_pos)$nodes
  o2 <- sem_keep_moved(o, o2)
  after <- sem_layout(sem_spec(o2), pos = o2$.sem_pos)$nodes
  i <- match("w", before$name); j <- match("w", after$name)
  expect_equal(c(after$x[j], after$y[j]), c(before$x[i], before$y[i]), tolerance = .02)
  # Sin moverla a mano, se coloca sola: ahora en una columna intermedia.
  o4 <- o; o4$.sem_pos <- NULL; o4$paths <- o2$paths
  n4 <- sem_layout(sem_spec(o4))$nodes
  expect_gt(n4$col[match("w", n4$name)], n4$col[match("x", n4$name)])
})

test_that("se estima lo que se dibuja: solo covarianzas, sin endógenas (Pablo, 21-12)", {
  d <- lavaan::HolzingerSwineford1939
  fs <- list(list(name = "vis", items = c("x1", "x2", "x3")), list(name = "tex", items = c("x4", "x5", "x6")),
             list(name = "spe", items = c("x7", "x8", "x9")))
  o <- list(items = paste0("x", 1:9), factors = fs, exogenous = c("vis", "tex", "spe"))
  r <- sem_run(d, o)
  expect_false(any(vapply(r$items, `[[`, "", "type") == "error"))
  ref <- lavaan::cfa("vis =~ x1+x2+x3\ntex =~ x4+x5+x6\nspe =~ x7+x8+x9", d)
  v <- attr(tab_of(r, "^Ajuste"), "values")
  expect_equal(c(v$chisq, v$df), as.numeric(lavaan::fitMeasures(ref, c("chisq", "df"))), tolerance = 1e-6)
  # Una observada ex\u00f3gena sin efectos entra por sus covarianzas con las latentes.
  o2 <- o; o2$observed <- "ageyr"; o2$exogenous <- c(o$exogenous, "ageyr")
  r2 <- sem_run(d, o2)
  ref2 <- lavaan::sem("vis =~ x1+x2+x3\ntex =~ x4+x5+x6\nspe =~ x7+x8+x9\nageyr ~~ vis + tex + spe", d)
  v2 <- attr(tab_of(r2, "^Ajuste"), "values")
  expect_equal(c(v2$chisq, v2$df), as.numeric(lavaan::fitMeasures(ref2, c("chisq", "df"))), tolerance = 1e-6)
  expect_false(any(grepl("no entran en el modelo", vapply(r2$items, function(i) i$text %||% "", ""))))
  # Latente y observada ex\u00f3genas que predicen: su covarianza se estima (lavaan la dejar\u00eda en 0 con fixed.x).
  o3 <- list(items = c("x1", "x2", "x3"), factors = fs[1], observed = c("ageyr", "x9"), exogenous = c("vis", "ageyr"), endogenous = "x9",
             paths = list(list(from = "vis", to = "x9"), list(from = "ageyr", to = "x9")))
  r3 <- sem_run(d, o3)
  ref3 <- lavaan::sem("vis =~ x1+x2+x3\nx9 ~ vis + ageyr\nvis ~~ ageyr", d, fixed.x = FALSE)
  pe <- lavaan::parameterEstimates(ref3)
  expect_equal(tab_of(r3, "^Efectos directos")$b, pe$est[pe$op == "~"], tolerance = 1e-6)
  expect_equal(attr(tab_of(r3, "^Ajuste"), "values")$chisq, as.numeric(lavaan::fitMeasures(ref3, "chisq")), tolerance = 1e-6)
  # Dos observadas ex\u00f3genas solo correlacionadas.
  r4 <- sem_run(d, list(observed = c("x1", "x2"), exogenous = c("x1", "x2")))
  expect_false(any(vapply(r4$items, `[[`, "", "type") == "error"))
})

test_that("el arco de una covarianza se acerca o se aleja con el factor guardado (Pablo, 21-12)", {
  d <- lavaan::HolzingerSwineford1939
  o <- list(items = paste0("x", 1:6), factors = list(list(name = "vis", items = c("x1", "x2", "x3")), list(name = "tex", items = c("x4", "x5", "x6"))),
            exogenous = c("vis", "tex"), error_cors = "x1 \u2013 x2")
  sp <- sem_spec(apply_visibility(get_analysis("sem"), resolve_options(get_analysis("sem"), o, comet_dataset(d))))
  depth <- function(pos, key) {
    g <- sem_diagram(sp, pos = pos)
    pk <- Filter(function(p) p$key == key, g$picks)[[1]]
    sqrt(((pk$x2 - pk$x1) * g$wcm)^2 + ((pk$y2 - pk$y1) * g$hcm)^2)
  }
  k <- "cov:tex|vis"
  base <- depth(list(), k)
  expect_equal(depth(setNames(list(2), paste0("~", k)), k), 2 * base, tolerance = .02)
  expect_equal(depth(setNames(list(.5), paste0("~", k)), k), .5 * base, tolerance = .02)
  ek <- grep("^err:", vapply(sem_diagram(sp)$picks, `[[`, "", "key"), value = TRUE)
  if (length(ek)) expect_gt(depth(setNames(list(2), paste0("~", ek[1])), ek[1]), depth(list(), ek[1]))
  # Un factor guardado no cambia la colocación de las variables.
  expect_equal(sem_layout(sp, pos = setNames(list(2), paste0("~", k)))$nodes, sem_layout(sp)$nodes)
})
