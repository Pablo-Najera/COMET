# Revisión de la versión 0.1.10: una prueba por cada error corregido.

rev_tab <- function(r, title) {
  it <- Filter(function(it) it$type == "table" && identical(it$title, title), r$items)
  if (!length(it)) return(NULL)
  v <- attr(it[[1]]$data, "values")
  if (is.null(v)) it[[1]]$data else v
}
rev_errors <- function(r) vapply(Filter(function(it) identical(it$type, "error"), r$items), function(it) as.character(it$text)[1], "")

# Seguridad: sintaxis de lavaan ------------------------------------------------------------

test_that("la sintaxis de lavaan no puede ejecutar c\u00f3digo de R (modificadores, := y restricciones)", {
  flag <- tempfile()
  bad <- c(
    sprintf("f =~ x1 + c(file.create('%s'))*x2 + x3", flag),
    sprintf("f =~ x1 + start(file.create('%s'))*x2 + x3", flag),
    sprintf("f =~ x1 + x2 + x3\nd := file.create('%s')", flag),
    sprintf("f =~ x1 + a*x2 + x3\na == file.create('%s')", flag),
    sprintf("f =~ x1 + x2 + x3; f ~~ system('touch %s')*f", flag),
    sprintf("f =~ x1 + x2 +\n c(file.create('%s'))*x3", flag),
    sprintf("f =~ x1 + x2 + x3\n# comentario\nx1 ~ base::file.create('%s')*1", flag)
  )
  for (b in bad) expect_error(check_lavaan_syntax(b), class = "comet_bad_syntax", info = b)
  # Lo habitual de lavaan se acepta.
  ok <- c(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6 # comentario\nvisual ~~ textual",
    "f =~ NA*x1 + c(a, b)*x2 + start(0.5)*x3 + label(\"z\")*x4 + 0.7?x5\nf ~~ 1*f",
    "y ~ c(a1, a2)*x + -0.3*w + 1\nind := a1*b + exp(a2)\na1 == a2\nb > 0",
    "efa(\"blk\")*F1 + efa(\"blk\")*F2 =~ x1 + x2 + x3 + x4\nx1 | t1 + t2",
    "f =~ x1 + x2 +\n  x3; f ~ 1\ngroup: 1\nf =~ x1"
  )
  for (o in ok) expect_silent(check_lavaan_syntax(o))
  # Ni el análisis factorial ni SEM ejecutan la sintaxis manipulada.
  ds <- comet_dataset(lavaan::HolzingerSwineford1939[, paste0("x", 1:6)])
  r <- run_analysis("factor", ds, list(items = paste0("x", 1:6), model = "cfa",
                                       syntax = sprintf("V =~ x1 + c(file.create('%s'))*x2 + x3\nT =~ x4 + x5 + x6", flag)))
  expect_true(length(rev_errors(r)) > 0)
  r <- run_analysis("sem", ds, list(syntax = sprintf("V =~ x1 + x2 + x3\nT =~ x4 + x5 + x6\nT ~ c(file.create('%s'))*V", flag)))
  expect_true(length(rev_errors(r)) > 0)
  expect_false(file.exists(flag))
})

test_that("una etiqueta de igualdad manipulada en un proyecto no llega a lavaan como c\u00f3digo", {
  flag <- tempfile()
  expect_error(lav_call("sem", list(model = sprintf("y ~ q_a)*x + c(file.create('%s')", flag),
                                    data = data.frame(x = rnorm(20), y = rnorm(20)))), class = "comet_bad_syntax")
  expect_false(file.exists(flag))
})

test_that("lavaan se llama por su nombre: funciona tambi\u00e9n con lavaan < 0.6-18", {
  # do.call(lavaan::cfa, ...) fallaba en lavaan 0.6-17 («cannot coerce type
  # 'closure'»); por su nombre da lo mismo que llamar a cfa() directamente.
  d <- lavaan::HolzingerSwineford1939
  m <- "V =~ x1 + x2 + x3\nT =~ x4 + x5 + x6"
  f1 <- lav_call("cfa", list(model = m, data = d, estimator = "ML"))
  f2 <- lavaan::cfa(m, data = d, estimator = "ML")
  expect_equal(as.numeric(lavaan::fitMeasures(f1, "chisq")), as.numeric(lavaan::fitMeasures(f2, "chisq")))
  r <- run_analysis("factor", comet_dataset(d[, paste0("x", 1:6)]),
                    list(items = paste0("x", 1:6), model = "cfa",
                         factors = list(list(name = "V", items = paste0("x", 1:3)), list(name = "T", items = paste0("x", 4:6)))))
  expect_length(rev_errors(r), 0)
  expect_equal(rev_tab(r, "Ajuste del modelo")$chisq, as.numeric(lavaan::fitMeasures(f2, "chisq")), tolerance = 1e-6)
})

# Seguridad: proyectos ajenos --------------------------------------------------------------

test_that("un proyecto con funciones, entornos o expresiones no se abre", {
  ds <- comet_dataset(data.frame(a = 1:5, b = c(2, 4, 3, 5, 1)))
  good <- tempfile(fileext = ".comet")
  save_project(good, ds, list(list(analysis = "descriptives", options = list(vars = "a"))))
  expect_s3_class(read_project(good)$dataset, "comet_dataset")
  flag <- tempfile()
  evil <- function() file.create(flag)
  craft <- function(modify) {
    p <- readRDS(good); p <- modify(p)
    f <- tempfile(fileext = ".comet"); saveRDS(p, f); f
  }
  # Una «variable» que es una función con el nombre de una función permitida
  # en las fórmulas: mean(a) la ejecutaría.
  f1 <- craft(function(p) { p$dataset$data <- structure(list(a = 1:5, mean = evil), class = "data.frame", row.names = 1:5); p })
  # Un entorno con un enlace activo: leer cualquiera de sus elementos ejecuta código.
  f2 <- craft(function(p) { e <- new.env(); makeActiveBinding("type", evil, e); p$analyses[[1]]$result <- list(items = list(e)); p })
  f3 <- craft(function(p) { p$analyses[[1]]$options$vars <- quote(file.create("x")); p })
  f4 <- craft(function(p) { attr(p$dataset$data$a, "x") <- evil; p })
  for (f in c(f1, f2, f3, f4)) expect_error(read_project(f), class = "comet_bad_project")
  expect_false(file.exists(flag))
  # Datos con columnas que no son números ni textos.
  f5 <- craft(function(p) { p$dataset$data$a <- as.list(1:5); p })
  expect_error(read_project(f5), class = "comet_bad_project")
})

test_that("los gr\u00e1ficos guardados en un proyecto solo pueden ser im\u00e1genes incrustadas", {
  ds <- comet_dataset(data.frame(a = c(1, 2, 2, 3, 5, 8)))
  r <- run_analysis("descriptives", ds, list(vars = "a", plot_hist = TRUE))
  f <- tempfile(fileext = ".comet")
  save_project(f, ds, list(list(analysis = "descriptives", options = r$options, result = r)))
  expect_false(is.null(read_project(f)$analyses[[1]]$result))
  p <- readRDS(f)
  k <- which(vapply(p$analyses[[1]]$result$items, `[[`, "", "type") == "plot")[1]
  p$analyses[[1]]$result$items[[k]]$src <- "https://example.org/rastreo.png"
  saveRDS(p, f)
  # Se descartan los resultados (se recalculan) en lugar de cargar la dirección.
  expect_null(read_project(f)$analyses[[1]]$result)
})

test_that("rotaci\u00f3n target parcial: m\u00e1scara expl\u00edcita, igual que GPArotation::pstQ (todas las versiones de lavaan)", {
  d <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  f <- list(list(name = "V", items = paste0("x", 1:3)), list(name = "T", items = paste0("x", 4:6)), list(name = "S", items = paste0("x", 7:9)))
  r <- run_analysis("factor", comet_dataset(d), list(items = paste0("x", 1:9), rotation = "target", factors = f))
  expect_length(rev_errors(r), 0)
  L <- as.matrix(rev_tab(r, "Cargas factoriales")[, 2:4])
  # Referencia: AFE ML sin rotar (lavaan) rotado con GPArotation.
  me <- 'efa("e")*f1 + efa("e")*f2 + efa("e")*f3 =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9'
  L0 <- unclass(lavaan::lavInspect(lavaan::cfa(me, d, rotation = "none"), "std")$lambda)
  W <- matrix(1, 9, 3); W[1:3, 1] <- 0; W[4:6, 2] <- 0; W[7:9, 3] <- 0
  best <- NULL
  for (s in 1:10) {
    set.seed(s)
    g <- suppressWarnings(GPArotation::pstQ(L0, W = W, Target = matrix(0, 9, 3), Tmat = qr.Q(qr(matrix(rnorm(9), 3))), normalize = FALSE, eps = 1e-10, maxit = 10000))
    if (is.null(best) || g$Table[nrow(g$Table), 2] < best$Table[nrow(best$Table), 2]) best <- g
  }
  Lg <- unclass(best$loadings)
  # Mismo orden y signo de los factores que COMET.
  perm <- apply(abs(stats::cor(L, Lg)), 1, which.max)
  Lg <- Lg[, perm]; Lg <- sweep(Lg, 2, sign(colSums(Lg)), "*")
  expect_equal(unname(L), unname(Lg), tolerance = 1e-4)
})

# Casos límite --------------------------------------------------------------------------------

edge_ds <- function(d, nominal = character(0)) {
  ds <- comet_dataset(d)
  for (v in nominal) ds <- set_measure(ds, v, "nominal")
  ds
}

test_that("regresi\u00f3n lineal: pocos casos, predictor de una categor\u00eda y VD constante dan un mensaje, no un error de R", {
  d <- data.frame(y = c(3, 5), x = c(1, 2), g = c(1, 2), check.names = FALSE)
  r <- run_analysis("linreg", edge_ds(d, "g"), list(dv = "y", block1 = c("x", "g")))
  expect_match(rev_errors(r), "redundantes|casos suficientes")
  expect_false(any(grepl("subscript|\\[", rev_errors(r))))
  set.seed(2)
  d <- stats::setNames(data.frame(rnorm(20), rnorm(20), 1), c("puntuaci\u00f3n", "edad (a\u00f1os)", "g"))
  r <- run_analysis("linreg", edge_ds(d, "g"), list(dv = "puntuaci\u00f3n", block1 = c("edad (a\u00f1os)", "g")))
  expect_match(rev_errors(r), "menos de dos categor")
  d[["puntuaci\u00f3n"]] <- 4
  r <- run_analysis("linreg", edge_ds(d, "g"), list(dv = "puntuaci\u00f3n", block1 = "edad (a\u00f1os)"))
  expect_match(rev_errors(r), "no var\u00eda")
  # Con la VD entera perdida: sin casos.
  d[["puntuaci\u00f3n"]] <- NA_real_
  r <- run_analysis("linreg", edge_ds(d, "g"), list(dv = "puntuaci\u00f3n", block1 = "edad (a\u00f1os)"))
  expect_match(rev_errors(r), "casos suficientes")
  # El caso normal, con nombres con tildes y espacios, sigue igual que lm().
  set.seed(3)
  d <- stats::setNames(data.frame(rnorm(30), rnorm(30), rep(1:2, 15)), c("puntuaci\u00f3n", "edad (a\u00f1os)", "g"))
  d[["puntuaci\u00f3n"]] <- d[["puntuaci\u00f3n"]] + .5 * d[["edad (a\u00f1os)"]] + .3 * d$g
  r <- run_analysis("linreg", edge_ds(d, "g"), list(dv = "puntuaci\u00f3n", block1 = c("edad (a\u00f1os)", "g")))
  ref <- lm(d[[1]] ~ d[[2]] + factor(d$g))
  co <- rev_tab(r, "Coeficientes")
  expect_equal(co$B, unname(coef(ref)), tolerance = 1e-10)
})

test_that("ANOVA: con un grupo de un caso, Welch y Brown-Forsythe se omiten con nota y el ANOVA sigue como lm()", {
  d <- data.frame(y = c(4.1, 5.2, 7.3, 6.1, 9.0), g = c(1, 1, 2, 2, 3))
  # (Levene con un grupo de un caso avisa de un ajuste perfecto: es esperable.)
  r <- suppressWarnings(run_analysis("anova", edge_ds(d, "g"), list(dv = "y", between = "g", welch = TRUE, brown_forsythe = TRUE)))
  expect_length(rev_errors(r), 0)
  notes <- unlist(lapply(Filter(function(it) it$type == "note", r$items), `[[`, "text"))
  expect_true(any(grepl("Welch", notes)))
  ref <- anova(lm(y ~ factor(g), d))
  tab <- Filter(function(it) it$type == "table" && grepl("^ANOVA", it$title), r$items)[[1]]$data
  expect_equal(tab$F[1], ref$`F value`[1], tolerance = 1e-10)
  # Con dos casos por grupo, la F de Welch es la de oneway.test().
  d <- data.frame(y = c(4.1, 5.2, 7.3, 6.1, 9.0, 8.2), g = c(1, 1, 2, 2, 3, 3))
  r <- suppressWarnings(run_analysis("anova", edge_ds(d, "g"), list(dv = "y", between = "g", welch = TRUE)))
  alt <- rev_tab(r, "Pruebas alternativas")
  expect_equal(alt$stat[1], unname(oneway.test(y ~ factor(g), d)$statistic), tolerance = 1e-10)
})

test_that("MANOVA con una VD constante: mensaje en lugar de \u00abLapack routine dgesv\u00bb", {
  set.seed(4)
  d <- data.frame(a = rnorm(20), b = 7, g = rep(1:2, 10))
  r <- run_analysis("manova", edge_ds(d, "g"), list(dv = c("a", "b"), between = "g"))
  expect_match(rev_errors(r), "singular")
  # VD combinación lineal de otra: tampoco.
  d$b <- 2 * d$a + 1
  r <- run_analysis("manova", edge_ds(d, "g"), list(dv = c("a", "b"), between = "g"))
  expect_match(rev_errors(r), "singular")
  # El caso normal coincide con summary.manova (Pillai).
  d$b <- rnorm(20)
  r <- run_analysis("manova", edge_ds(d, "g"), list(dv = c("a", "b"), between = "g"))
  expect_length(rev_errors(r), 0)
  ref <- summary(manova(cbind(a, b) ~ factor(g), d), test = "Pillai")$stats[1, 2]
  vals <- unlist(lapply(Filter(function(it) it$type == "table", r$items), function(it) {
    v <- attr(it$data, "values"); if (is.null(v)) v <- it$data
    if ("value" %in% names(v)) v$value else NULL
  }))
  expect_true(any(abs(vals - ref) < 1e-10))
})

test_that("prueba t independiente con una sola categor\u00eda: mensaje claro (antes, \u00abtiene 1 categor\u00edas\u00bb)", {
  d <- data.frame(y = rnorm(10), g = 1)
  r <- run_analysis("ttest_ind", edge_ds(d, "g"), list(vars = "y", group = "g"))
  expect_match(rev_errors(r), "menos de dos categor")
})

test_that("correlaci\u00f3n entre las medidas (t relacionada) y mapa de calor con dos casos: sin error de R", {
  d <- data.frame(a = c(1, 3), b = c(2, 5))
  r <- run_analysis("ttest_paired", edge_ds(d), list(vars1 = "a", vars2 = "b", pair_cor = TRUE))
  expect_false(any(grepl("finite|\\[", rev_errors(r))))
  # Con tres casos, r y p como cor.test().
  d <- data.frame(a = c(1, 3, 4), b = c(2, 5, 4))
  r <- run_analysis("ttest_paired", edge_ds(d), list(vars1 = "a", vars2 = "b", pair_cor = TRUE))
  ct <- rev_tab(r, "Correlaci\u00f3n entre las medidas")
  expect_equal(ct$r, unname(cor.test(d$a, d$b)$estimate), tolerance = 1e-12)
  expect_equal(ct$p, cor.test(d$a, d$b)$p.value, tolerance = 1e-12)
  r <- run_analysis("viz_corrheat", edge_ds(data.frame(a = c(1, 3), b = c(2, 5), c = c(1, 0))), list(vars = c("a", "b", "c"), stars = TRUE))
  expect_false(any(grepl("finite|\\[", rev_errors(r))))
})

test_that("baremos sin casos suficientes: mensaje en lugar de resultados vac\u00edos; grupos omitidos, con nota", {
  r <- run_analysis("norms", edge_ds(data.frame(x = c(3, NA))), list(scores = "x"))
  expect_match(rev_errors(r), "casos suficientes")
  d <- data.frame(x = c(3, 5, 4, 6, 2, 9), g = c(1, 1, 1, 1, 1, 2))
  r <- run_analysis("norms", edge_ds(d, "g"), list(scores = "x", group = "g"))
  notes <- unlist(lapply(Filter(function(it) it$type == "note", r$items), `[[`, "text"))
  expect_true(any(grepl("menos de dos casos", notes)))
  # El baremo del grupo con casos: percentil del punto medio como su definición.
  tb <- rev_tab(r, "Baremo: x (g = 1)")
  x <- c(3, 5, 4, 6, 2)
  pmid <- vapply(tb$value, function(v) 100 * (sum(x < v) + sum(x == v) / 2) / length(x), 0)
  expect_equal(tb$pct, pmin(99, pmax(1, round(pmid))))
})

test_that("diagrama de viol\u00edn sin dos casos en ning\u00fan grupo: aviso en lugar de un gr\u00e1fico vac\u00edo", {
  r <- run_analysis("viz_violin", edge_ds(data.frame(y = c(1, 2, 3), g = c(1, 2, 3)), "g"), list(vars = "y", group = "g"))
  expect_match(rev_errors(r), "datos suficientes")
})

test_that("an\u00e1lisis factorial con un \u00edtem constante: mensaje claro (antes, el error de lavaan en ingl\u00e9s)", {
  d <- lavaan::HolzingerSwineford1939[paste0("x", 1:6)]
  d$x3 <- 2
  r <- run_analysis("factor", comet_dataset(d), list(items = paste0("x", 1:6), model = "efa", n_factors = 1))
  expect_match(rev_errors(r), "no var\u00eda.*x3")
})

# Multigrupo: cada grupo con sus resultados -----------------------------------------------

test_that("SEM multigrupo: los resultados de cada grupo llevan su etiqueta, sea cual sea el orden de las filas", {
  hs <- lavaan::HolzingerSwineford1939
  o <- list(latent_scale = "first", items = paste0("x", 1:9), group = "school",
            factors = list(list(name = "visual", items = paste0("x", 1:3)), list(name = "textual", items = paste0("x", 4:6)),
                           list(name = "speed", items = paste0("x", 7:9))),
            exogenous = "visual", endogenous = c("textual", "speed"),
            paths = list(list(from = "visual", to = "textual"), list(from = "textual", to = "speed"), list(from = "visual", to = "speed")),
            boot = FALSE)
  run <- function(d) {
    a <- get_analysis("sem")
    o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, comet_dataset(d))))
    r <- run_analysis("sem", d, o)
    it <- Filter(function(i) i$type == "table" && grepl("^Efectos directos", localize(i$title)), r$items)[[1]]
    v <- attr(it$data, "values"); if (is.null(v)) it$data else v
  }
  d1 <- run(hs); d2 <- run(hs[nrow(hs):1, ])
  expect_equal(d1$b, d2$b, tolerance = 1e-5)
  expect_equal(d1$group, d2$group)
  # Referencia: lavaan con los grupos nombrados; en los datos originales,
  # Pasteur aparece primero.
  ref <- lavaan::sem("visual =~ x1+x2+x3\ntextual =~ x4+x5+x6\nspeed =~ x7+x8+x9\ntextual ~ visual\nspeed ~ textual + visual", hs,
                     group = "school", group.equal = c("loadings", "intercepts"), auto.cov.y = FALSE)
  pe <- lavaan::parameterEstimates(ref); lab <- lavaan::lavInspect(ref, "group.label")
  for (g in c("Pasteur", "Grant-White")) {
    k <- pe$op == "~" & pe$lhs == "textual" & lab[pe$group] == g
    expect_equal(d1$b[d1$group == g][1], pe$est[k], tolerance = 1e-5, info = g)
  }
})

test_that("invarianza entre grupos (an\u00e1lisis factorial): las cargas de cada grupo no dependen del orden de las filas", {
  hs <- lavaan::HolzingerSwineford1939
  f <- list(list(name = "V", items = paste0("x", 1:3)), list(name = "T", items = paste0("x", 4:6)), list(name = "S", items = paste0("x", 7:9)))
  o <- list(items = paste0("x", 1:9), model = "cfa", factors = f, inv_type = "groups", inv_group = "school", inv_by_group = TRUE)
  tb <- function(d) rev_tab(run_analysis("factor", comet_dataset(d), o), "Cargas estandarizadas en cada grupo u ocasi\u00f3n")
  t1 <- tb(hs); t2 <- tb(hs[nrow(hs):1, ])
  expect_equal(t1$unit, t2$unit)
  expect_equal(t1$l, t2$l, tolerance = 1e-5)
})

# Muestras grandes ------------------------------------------------------------------------

test_that("Mardia sin la matriz n x n: mismo valor que la f\u00f3rmula directa y que psych::mardia; funciona con 60 000 casos", {
  set.seed(5)
  X <- matrix(rexp(300 * 4), 300, 4)
  m <- mardia_test(X)
  Xc <- scale(X, scale = FALSE); D <- Xc %*% solve(cov(Xc)) %*% t(Xc); n <- nrow(X)
  expect_equal(m$skew, n * (sum(D^3) / n^2) / 6, tolerance = 1e-10)
  expect_equal(m$kurt, (sum(diag(D)^2) / n - 4 * 6) * sqrt(n / (8 * 4 * 6)), tolerance = 1e-10)
  ps <- psych::mardia(X, plot = FALSE)
  expect_equal(m$skew, ps$skew, tolerance = 1e-8)
  # Con 60 000 casos (antes: «cannot allocate vector of size 26.8 Gb»).
  big <- data.frame(a = rnorm(60000), b = rnorm(60000), c = rnorm(60000))
  r <- run_analysis("correlation", comet_dataset(big), list(vars = c("a", "b", "c")))
  expect_length(rev_errors(r), 0)
  expect_equal(unname(rev_tab(r, "Correlaciones de Pearson")[[1]]["r"]), cor(big$a, big$b), tolerance = 1e-12)
})

test_that("Mann-Whitney con 50 000 casos: sin desbordamiento de enteros", {
  set.seed(6)
  x <- rnorm(25000); y <- rnorm(25000, .02)
  w <- ranksum_test(x, y, pc = perm_control(list(perm_n = 2000)))
  expect_false(is.na(w$p))
  expect_equal(w$method, "montecarlo")
  expect_equal(w$stat, unname(wilcox.test(x, y, exact = FALSE)$statistic))
  expect_equal(w$p_asym, wilcox.test(x, y, exact = FALSE, correct = TRUE)$p.value)
  # Monte Carlo y asintótico coinciden con esta n (IC del 99 % del p de Monte Carlo).
  expect_true(abs(w$p - w$p_asym) < .05)
})

test_that("datos para los an\u00e1lisis: la conversi\u00f3n r\u00e1pida a factores da exactamente lo mismo", {
  slow <- function(x, v) {
    if (length(v$missing)) x[as.character(x) %in% v$missing] <- NA
    if (is.character(x)) x[!is.na(x) & !nzchar(trimws(x))] <- NA
    switch(v$measure, continuous = as.numeric(x), id = as.character(x), {
      codes <- as.character(x); present <- unique(codes[!is.na(codes)])
      extra <- setdiff(present, v$values$value)
      extra <- if (v$type == "numeric") extra[order(as.numeric(extra))] else sort(extra)
      labelled <- v$values[!v$values$value %in% v$missing, , drop = FALSE]
      lc <- c(labelled$value, extra); ll <- c(labelled$label, extra)
      f <- factor(ll[match(codes, lc)], levels = unique(ll))
      if (v$measure == "ordinal") factor(f, levels = levels(f), ordered = TRUE) else f })
  }
  t <- comet_dataset(data.frame(s = c("a", " ", NA, "b", "a", "9", "c"), n = c(1, 2.5, NA, 9, 1, -1, 2.5), m = c(3, 1, 2, 2, NA, 1, 3)))
  t <- set_measure(t, "s", "nominal"); t <- set_measure(t, "n", "ordinal"); t <- set_measure(t, "m", "nominal")
  t$vars$s$missing <- "9"; t$vars$n$missing <- "-1"
  t$vars$n$values <- data.frame(value = c("9", "1"), label = c("nueve", "uno"))
  t$vars$m$values <- data.frame(value = c("1", "2", "3"), label = c("A", "A", "C"))
  ex <- example_dataset()
  for (d in list(t, ex)) for (v in names(d$vars))
    expect_identical(variable_for_analysis(d$data[[v]], d$vars[[v]]), slow(d$data[[v]], d$vars[[v]]), info = v)
})

test_that("regresi\u00f3n multinomial: igual que nnet::multinom (sin apply por filas)", {
  skip_if_not_installed("nnet")
  set.seed(7); n <- 400
  d <- data.frame(y = sample(1:3, n, TRUE), a = rnorm(n), b = rnorm(n))
  d$y[d$a > 1] <- 3
  ds <- set_measure(comet_dataset(d), "y", "nominal")
  r <- run_analysis("logreg", ds, list(dv = "y", block1 = c("a", "b")))
  ref <- nnet::multinom(factor(y) ~ a + b, d, trace = FALSE, reltol = 1e-14)
  co <- Filter(function(it) it$type == "table" && grepl("^Coeficientes", it$title), r$items)[[1]]
  v <- attr(co$data, "values"); if (is.null(v)) v <- co$data
  expect_equal(sort(v$B), sort(as.vector(t(coef(ref)))), tolerance = 1e-4)
})

test_that("proyecto guardado con xz r\u00e1pido: se abre igual (tambi\u00e9n los de versiones anteriores)", {
  ds <- example_dataset()
  f <- tempfile(fileext = ".comet")
  save_project(f, ds)
  expect_equal(read_project(f)$dataset$data, ds$data)
  old <- tempfile(fileext = ".comet")
  saveRDS(list(format = "comet-project", format_version = 1L, comet_version = "0.1.9", saved = "", dataset = ds, analyses = list()), old, compress = "xz")
  expect_equal(read_project(old)$dataset$data, ds$data)
})

# Interfaz con zoom ------------------------------------------------------------------------

test_that("con zoom alto o ventana peque\u00f1a, Preferencias sigue a la vista y la cinta no deja botones fuera", {
  # Comprobado en Chrome con 1280 x 620 y zoom del 200 %: antes, los botones del
  # manual y de Preferencias (donde se deshace el zoom, que se recuerda entre
  # sesiones) quedaban fuera de la pantalla, igual que «¿Qué análisis hago?» y
  # el buscador. Aquí se comprueban las reglas que lo evitan.
  css <- paste(readLines(system.file("app/www/comet.css", package = "comet"), warn = FALSE), collapse = "\n")
  expect_match(css, "\\.cm-actions \\{[^}]*flex: 0 0 auto", perl = TRUE)
  expect_match(css, "\\.cm-tabs \\{[^}]*min-width: 0;[^}]*overflow-x: auto", perl = TRUE)
  expect_match(css, "\\.cm-ribbon \\{[^}]*flex-wrap: wrap", perl = TRUE)
  expect_match(css, "\\.cm-ribbon:not\\(\\.cm-ribbon-analysis\\):not\\(\\.cm-ribbon-visual\\) \\{[^}]*overflow-x: auto", perl = TRUE)
  expect_match(css, "\\.cm-search \\{[^}]*flex: 1 1 60px", perl = TRUE)
  expect_match(css, "\\.cm-options \\{[^}]*max-width: 60%", perl = TRUE)
  js <- paste(readLines(system.file("app/www/comet.js", package = "comet"), warn = FALSE), collapse = "\n")
  expect_match(js, "if (b.disabled) { var d = b.closest('.offcanvas'); if (d) d.focus(); }", fixed = TRUE)
})

test_that("tau-b de Kendall en O(n log n): igual que cor() y cor.test(); el p de permutaci\u00f3n con muchos casos termina", {
  set.seed(8)
  for (n in c(4, 25, 300)) {
    x <- round(rnorm(n), 1); y <- round(x + rnorm(n), 1); y[1:3] <- y[1]; x[2:4] <- x[2]
    expect_equal(.Call(comet_kendall_tau, as.double(x), as.double(y)), cor(x, y, method = "kendall"), tolerance = 1e-12)
    for (alt in c("two.sided", "less", "greater")) {
      ct <- suppressWarnings(cor.test(x, y, method = "kendall", exact = FALSE, alternative = alt))
      kt <- kendall_test(x, y, alt)
      expect_equal(unname(kt$estimate), unname(ct$estimate), tolerance = 1e-12)
      expect_equal(kt$p.value, ct$p.value, tolerance = 1e-12)
    }
  }
  # Sin variación en una variable: NA, como cor().
  expect_true(is.na(.Call(comet_kendall_tau, c(1, 1, 1), c(1, 2, 3))))
  # 20 000 casos y 500 permutaciones: antes, horas; ahora, segundos.
  x <- rnorm(20000); y <- x + rnorm(20000)
  d <- comet_dataset(data.frame(x, y))
  t0 <- proc.time()[["elapsed"]]
  r <- run_analysis("correlation", d, list(vars = c("x", "y"), pearson = FALSE, kendall = TRUE, perm_n = 500, mardia = FALSE, normality = FALSE))
  expect_lt(proc.time()[["elapsed"]] - t0, 60)
  expect_length(rev_errors(r), 0)
})

test_that("M de Box: un grupo con no m\u00e1s casos que VD se excluye (antes, M infinita y p = 0)", {
  set.seed(9)
  d <- data.frame(y1 = rnorm(63), y2 = rnorm(63), y3 = rnorm(63), g = c(rep(1:3, each = 20), 4, 4, 4))
  b <- box_m(as.matrix(d[1:3]), d$g)
  ref <- box_m(as.matrix(d[d$g != 4, 1:3]), d$g[d$g != 4])
  expect_true(is.finite(b$F))
  expect_equal(b$F, ref$F); expect_equal(b$p, ref$p); expect_equal(b$dropped, 1)
  # Fórmula de Box (1949) a mano para los tres grupos válidos (χ²).
  Y <- as.matrix(d[d$g != 4, 1:3]); g <- d$g[d$g != 4]
  S <- lapply(1:3, function(l) cov(Y[g == l, ])); n <- rep(20, 3); N <- 60; k <- 3; p <- 3
  Sp <- Reduce(`+`, Map(function(Si, ni) (ni - 1) * Si, S, n)) / (N - k)
  M <- (N - k) * log(det(Sp)) - sum((n - 1) * vapply(S, function(x) log(det(x)), 0))
  c1 <- (sum(1 / (n - 1)) - 1 / (N - k)) * (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (k - 1))
  expect_equal(b$chisq, M * (1 - c1), tolerance = 1e-10)
  # En el MANOVA, con un solo grupo válido: nota en lugar de la fila.
  d2 <- data.frame(y1 = rnorm(24), y2 = rnorm(24), y3 = rnorm(24), g = c(rep(1, 20), 2, 2, 3, 3))
  r <- run_analysis("manova", edge_ds(d2, "g"), list(dv = c("y1", "y2", "y3"), between = "g"))
  sup <- Filter(function(it) it$type == "table" && grepl("^Comprobaci", it$title), r$items)[[1]]
  expect_false(any(grepl("Box", sup$data$check)))
  expect_true(any(grepl("Box no se calcula", unlist(sup$notes))))
})

test_that("SEM con bootstrap: se informa de las r\u00e9plicas no admisibles o fallidas (como las cuenta lavaan)", {
  d <- lavaan::PoliticalDemocracy
  o <- list(items = c(paste0("x", 1:3), paste0("y", 1:8)),
            factors = list(list(name = "ind60", items = c("x1", "x2", "x3")), list(name = "dem60", items = paste0("y", 1:4)),
                           list(name = "dem65", items = paste0("y", 5:8))),
            exogenous = "ind60", endogenous = c("dem60", "dem65"),
            paths = list(list(from = "ind60", to = "dem60"), list(from = "ind60", to = "dem65"), list(from = "dem60", to = "dem65")),
            boot = TRUE, n_boot = 200, seed = 1, latent_scale = "first")
  a <- get_analysis("sem")
  o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, comet_dataset(d))))
  r <- run_analysis("sem", d, o)
  notes <- unlist(lapply(r$items, function(it) c(it$text, it$notes)))
  ref <- suppressWarnings(lavaan::sem("ind60 =~ x1+x2+x3\ndem60 =~ y1+y2+y3+y4\ndem65 =~ y5+y6+y7+y8\ndem60 ~ a*ind60\ndem65 ~ ind60 + b*dem60\nind := a*b",
                                      d, se = "bootstrap", bootstrap = 200, iseed = 1, auto.cov.y = FALSE))
  nna <- length(attr(lavaan::lavInspect(ref, "boot"), "nonadmissible"))
  expect_gt(nna, 0)
  expect_true(any(grepl(paste0("^", nna, " r\u00e9plicas \\*bootstrap\\* dieron soluciones no admisibles"), notes)))
})

test_that("se pueden abrir datos y proyectos de m\u00e1s de 5 MB (l\u00edmite de subida de Shiny)", {
  # Comprobado en Chrome: un CSV de 66 MB y un proyecto de 21 MB no se abrían
  # (sin aviso); con el límite ampliado se abren en 26 s y 18 s.
  old <- options(shiny.maxRequestSize = NULL); on.exit(options(old), add = TRUE)
  comet_app()
  expect_gte(getOption("shiny.maxRequestSize"), 1024^3)
  options(shiny.maxRequestSize = 123)
  comet_app()
  expect_equal(getOption("shiny.maxRequestSize"), 123)
})
