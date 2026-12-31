ds <- example_dataset()
it <- paste0("ans", 1:6)
X <- stats::na.omit(as.matrix(analysis_data(ds)[it]))

test_that("la fiabilidad coincide con psych::alpha (alfa, IC de Feldt, ítem-resto, alfa si se elimina)", {
  r <- run_analysis("items", ds, list(items = it))
  ref <- suppressWarnings(psych::alpha(X))
  rt <- attr(r$items[[2]]$data, "values")
  expect_equal(rt$alpha, ref$total$raw_alpha, tolerance = 1e-8)
  expect_equal(c(rt$low, rt$high), unlist(c(ref$feldt$lower.ci, ref$feldt$upper.ci)), tolerance = 1e-6, ignore_attr = TRUE)
  st <- attr(r$items[[1]]$data, "values")
  expect_equal(st$adrop, ref$alpha.drop$raw_alpha, tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(st$rest, ref$item.stats$r.drop, tolerance = 1e-8, ignore_attr = TRUE)
})

test_that("lambda 2 y 6 coinciden con psych::guttman con datos tipificados; omega como psych::omega", {
  R <- stats::cor(X)
  g <- suppressWarnings(psych::guttman(R))
  expect_equal(rel_lambda2(R), g$lambda.2, tolerance = 1e-8)
  expect_equal(rel_lambda6(R), g$lambda.6, tolerance = 1e-8)
  f <- psych::fa(R, 1, fm = "minres", n.obs = nrow(X))
  expect_equal(rel_omega(X, "minres"), (sum(R) - sum(f$uniquenesses)) / sum(R), tolerance = 1e-8)
  # Dos mitades (impares y pares) y alfa estandarizado = KR-20 con 0/1.
  sp <- rel_split(X)
  odd <- rowSums(X[, c(1, 3, 5)]); even <- rowSums(X[, c(2, 4, 6)])
  expect_equal(sp[["sb"]], 2 * cor(odd, even) / (1 + cor(odd, even)))
  D <- (X >= 3) * 1
  p <- colMeans(D); n <- nrow(D)
  kr20 <- ncol(D) / (ncol(D) - 1) * (1 - sum(p * (1 - p) * n / (n - 1)) / var(rowSums(D)))
  expect_equal(rel_alpha(cov(D)), kr20)
})

test_that("con subescalas, los estadísticos se calculan dentro de cada una y el total da alfa estratificado", {
  subs <- list(list(name = "A", items = c("ans1", "ans3", "ans5")), list(name = "B", items = c("ans2", "ans4", "ans6")))
  r <- run_analysis("items", ds, list(items = it, subscales = subs))
  rt <- attr(r$items[[2]]$data, "values")
  a1 <- rel_alpha(cov(X[, c(1, 3, 5)])); a2 <- rel_alpha(cov(X[, c(2, 4, 6)]))
  expect_equal(rt$alpha[1:2], c(a1, a2))
  v1 <- var(rowSums(X[, c(1, 3, 5)])); v2 <- var(rowSums(X[, c(2, 4, 6)]))
  expect_equal(rt$strat[3], 1 - (v1 * (1 - a1) + v2 * (1 - a2)) / var(rowSums(X)))
  st <- attr(r$items[[1]]$data, "values")
  expect_equal(st$item[1:2], c("ans1^a^", "ans2^b^"))
  expect_equal(st["ans1", "rest"], cor(X[, 1], X[, 3] + X[, 5]))
  # Errores: ítems sin asignar o repetidos.
  bad <- run_analysis("items", ds, list(items = it, subscales = subs[1]))
  expect_equal(bad$items[[1]]$type, "error")
  # El JSON del navegador se normaliza igual.
  json <- '[{"name":"A","items":["ans1","ans3","ans5"]},{"name":"B","items":["ans2","ans4","ans6"]},{"name":"","items":[]}]'
  expect_equal(normalize_subscales(json, it), subs)
})

test_that("ítems inversos: mínimo + máximo − respuesta", {
  r <- run_analysis("items", ds, list(items = it, reversed = "ans2", scale_min = 1, scale_max = 5))
  st <- attr(r$items[[1]]$data, "values")
  expect_equal(st["ans2", "mean"], 6 - mean(X[, "ans2"]))
})

test_that("análisis de ítems: dificultad, D, distractores y guardar", {
  r <- run_analysis("items", ds, list(items = it, save_total = TRUE))
  st <- attr(r$items[[1]]$data, "values")
  tot <- rowSums(X)
  # Grupos del 27 %: los empatados en el l\u00edmite, con peso fraccional.
  G <- .27 * nrow(X)
  w_of <- function(x) { t <- sort(x, decreasing = TRUE)[ceiling(G)]; w <- as.numeric(x > t)
    w[x == t] <- (G - sum(x > t)) / sum(x == t); w }
  wh <- w_of(tot); wl <- w_of(-tot)
  d1 <- (sum(X[, 1] * wh) / G - sum(X[, 1] * wl) / G) / 4
  expect_equal(st$d[1], d1)
  expect_equal(st$adrop, unname(alpha_drop(cov(X))))
  expect_equal(sum(r$save$punt_total$values, na.rm = TRUE), sum(tot))
  # Opción múltiple con clave
  mc <- data.frame(p1 = c("A", "B", "A", "C", "A", "A", NA, "B"), p2 = c("B", "B", "C", "B", "A", "B", "B", "C"),
                   p3 = c("C", "C", "C", "A", "C", "B", "C", "A"))
  mds <- comet_dataset(mc, measures = c(p1 = "nominal", p2 = "nominal", p3 = "nominal"))
  m <- run_analysis("items", mds, list(items = c("p1", "p2", "p3"), type = "multiple", key = "A; B; C"))
  st <- attr(m$items[[1]]$data, "values")
  expect_equal(st$mean, c(4, 5, 5) / 8)
  dt <- attr(m$items[[2]]$data, "values")
  expect_equal(dt$prop[dt$item == "p1" & dt$option == "A"], 4 / 8)
  expect_true(any(dt$option == "Omisión"))
  expect_equal(run_analysis("items", mds, list(items = c("p1", "p2", "p3"), type = "multiple", key = "A; B"))$items[[1]]$type, "error")
})

test_that("baremos: percentiles del punto medio, z lineal y normalizada, eneatipos y decatipos", {
  x <- c(1, 2, 2, 3, 3, 3, 4, 4, 5, 6)
  nt <- norm_scores(x)
  expect_equal(nt$pr, 100 * (c(0, 1, 3, 6, 8, 9) + c(1, 2, 3, 2, 1, 1) / 2) / 10)
  expect_equal(nt$z, (nt$value - mean(x)) / sd(x))
  expect_equal(nt$stanine, pmin(9, pmax(1, round(2 * nt$z + 5))))
  nn <- norm_scores(x, "normalized")
  expect_equal(nn$z, qnorm(nn$pr / 100))
  r <- run_analysis("norms", ds, list(scores = "ansiedad_pre", group = "grupo", save = TRUE))
  expect_equal(length(Filter(function(x) x$type != "credits", r$items)), 3)  # descriptivos y dos baremos
  expect_true(all(c("pc_ansiedad_pre", "z_ansiedad_pre", "T_ansiedad_pre", "en_ansiedad_pre") %in% names(r$save)))
  d <- analysis_data(ds)
  ctrl <- d$grupo == "Control"
  expect_equal(r$save$z_ansiedad_pre$values[ctrl], (d$ansiedad_pre[ctrl] - mean(d$ansiedad_pre[ctrl])) / sd(d$ansiedad_pre[ctrl]))
})

test_that("acuerdo: Krippendorff (2011), Fleiss (1971), Cohen (psych), CCI (psych) y W (Friedman)", {
  K <- cbind(c(1, 2, 3, 3, 2, 1, 4, 1, 2, NA, NA, NA), c(1, 2, 3, 3, 2, 2, 4, 1, 2, 5, NA, 3),
             c(NA, 3, 3, 3, 2, 3, 4, 2, 2, 5, 1, NA), c(1, 2, 3, 3, 2, 4, 4, 1, 2, 5, 1, NA))
  expect_equal(round(vapply(c("nominal", "ordinal", "interval", "ratio"), function(l) kripp_alpha(K, l), 0), 3),
               c(nominal = .743, ordinal = .815, interval = .849, ratio = .797))
  cnt <- matrix(c(0,0,0,0,14, 0,2,6,4,2, 0,0,3,5,6, 0,3,9,2,0, 2,2,8,1,1, 7,7,0,0,0, 3,2,6,3,0, 2,5,3,2,2, 6,5,2,1,0, 0,2,2,3,7),
                ncol = 5, byrow = TRUE)
  expect_equal(round(kappa_fleiss(cnt)[["kappa"]], 3), .210)
  # Con dos jueces y datos completos: 1 − (n − 1)(1 − po) / (n (1 − pe)) (Krippendorff, 2004).
  set.seed(1); a2 <- sample(1:4, 80, TRUE); b2 <- ifelse(runif(80) < .6, a2, sample(1:4, 80, TRUE))
  po <- mean(a2 == b2); pe <- sum((table(c(a2, b2)) / 160)^2)
  expect_equal(kripp_alpha(cbind(a2, b2), "nominal"), 1 - 159 * (1 - po) / (160 * (1 - pe)))
  set.seed(1); a <- sample(1:4, 80, TRUE); b <- ifelse(runif(80) < .6, a, sample(1:4, 80, TRUE))
  ck <- psych::cohen.kappa(cbind(a, b))$confid
  expect_equal(unname(kappa_cohen(a, b, as.character(1:4))[c("low", "kappa", "high")]), unname(ck[1, ]), tolerance = 1e-8)
  expect_equal(unname(kappa_cohen(a, b, as.character(1:4), "quadratic")[c("low", "kappa", "high")]), unname(ck[2, ]), tolerance = 1e-8)
  Y <- matrix(c(9, 2, 5, 8, 6, 1, 3, 2, 8, 4, 6, 8, 7, 1, 2, 6, 10, 5, 6, 9, 6, 2, 4, 7), ncol = 4, byrow = TRUE)
  ic <- psych::ICC(Y, lmer = FALSE)$results
  mine <- icc_forms(Y)
  expect_equal(mine$icc, ic$ICC, tolerance = 1e-8)
  expect_equal(mine$low, ic$`lower bound`, tolerance = 1e-6)
  expect_equal(mine$high, ic$`upper bound`, tolerance = 1e-6)
  Z <- matrix(c(1, 2, 3, 4, 5, 2, 1, 3, 5, 4, 1, 3, 2, 4, 5, 3, 3, 1, 5, 4), ncol = 4)
  expect_equal(kendall_w(Z)[["chisq"]], unname(stats::friedman.test(t(Z))$statistic))
  r <- run_analysis("agreement", ds, list(raters = c("ans1", "ans2", "ans3"), fleiss = TRUE, kripp = TRUE, icc = TRUE, kendall = TRUE))
  expect_equal(vapply(r$items, `[[`, "", "type"), c("table", "table", "table", "credits"))
})

test_that("correlación: covarianzas, umbrales policóricos y nominales dicotómicas", {
  r <- run_analysis("correlation", ds, list(vars = c("satisfaccion", "sexo", "edad"), polychoric = TRUE, covariance = TRUE))
  titles <- vapply(r$items, function(i) if (is.null(i$title)) "" else localize(i$title), "")
  tau <- attr(r$items[[which(titles == "Umbrales (τ)")]]$data, "values")
  d <- analysis_data(ds)
  expect_equal(unname(tau["satisfaccion", 1:2]), qnorm(cumsum(table(d$satisfaccion))[1:2] / 120), tolerance = 1e-6, ignore_attr = TRUE)
  C <- attr(r$items[[which(titles == "Matriz de covarianzas")]]$data, "values")
  expect_equal(C["edad", "edad"], var(d$edad))
  bad <- run_analysis("correlation", ds, list(vars = c("grupo", "edad")))
  expect_false(any(vapply(bad$items, `[[`, "", "type") == "error"))
})

test_that("nota de examen: aciertos − errores / (k − 1), omisiones sin restar, nota sobre el máximo", {
  mc <- data.frame(p1 = c("A", "B", "A", "C", "A", "A", NA, "B"), p2 = c("B", "B", "C", "B", "A", "B", "B", "C"),
                   p3 = c("C", "C", "C", "A", "C", "B", "C", NA), p4 = c("D", "A", "D", "D", "D", "C", "D", "D"))
  mds <- comet_dataset(mc, measures = c(p1 = "nominal", p2 = "nominal", p3 = "nominal", p4 = "nominal"))
  r <- run_analysis("items", mds, list(items = names(mc), type = "multiple", key = "A; B; C; D", exam = TRUE,
                                       n_options = 4, save_exam = TRUE, cat_props = TRUE))
  # Caso 2: B, B, C, A -> 2 aciertos, 2 errores; caso 7: omisión, B, C, D -> 3 aciertos.
  expect_equal(r$save$examen_aciertos$values[c(2, 7)], c(2, 3))
  expect_equal(r$save$examen_errores$values[c(2, 7)], c(2, 0))
  expect_equal(r$save$examen_omisiones$values[7], 1)
  expect_equal(r$save$examen_corregida$values[2], 2 - 2 / 3)
  expect_equal(r$save$examen_nota$values[2], 10 * (2 - 2 / 3) / 4)
  # Notas negativas: se mantienen.
  ex <- exam_scores(list(c("B"), c("A")), c("A", "B"), 3, 10)
  expect_equal(ex$grade, 10 * (0 - 2 / 2) / 2)
  # Sin opciones indicadas: el mayor número de opciones distintas elegidas en una pregunta (3).
  r2 <- run_analysis("items", mds, list(items = names(mc), type = "multiple", key = "A; B; C; D", exam = TRUE, save_exam = TRUE))
  expect_equal(r2$save$examen_corregida$values[2], 2 - 2 / 2)
  # Proporción de cada categoría, con las omisiones.
  st <- attr(r$items[[1]]$data, "values")
  expect_equal(st["p1", "cat1"], 4 / 8)
  expect_equal(st["p1", "cat_na"], 1 / 8)
  # Con ítems Likert, la opción no se ve y la nota de examen no se calcula.
  expect_true("exam" %in% option_visibility("items", resolve_options(get_analysis("items"), list(items = it, exam = TRUE))))
  r3 <- run_analysis("items", ds, list(items = it, exam = TRUE, save_exam = TRUE))
  expect_false(any(grepl("^examen", names(r3$save))))
})

test_that("aviso del rango de la escala de respuesta", {
  X <- matrix(c(1, 2, 3, 4, 2, 3, 4, 4), ncol = 2, dimnames = list(NULL, c("a", "b")))
  expect_match(range_notes(X, 1, 5, character(0), "es"), "no cubren")
  expect_match(range_notes(X, 1, 3, character(0), "es"), "fuera del rango")
  expect_match(range_notes(X, NA, NA, "a", "es"), "observados")
  expect_length(range_notes(X, NA, NA, character(0), "es"), 0)
})

test_that("CCI: se da la forma elegida (modelo, tipo y unidad)", {
  d <- analysis_data(ds)
  Y <- as.matrix(stats::na.omit(d[c("ansiedad_pre", "ansiedad_post")]))
  ref <- psych::ICC(Y, lmer = FALSE)$results
  get <- function(...) attr(run_analysis("agreement", ds, list(raters = c("ansiedad_pre", "ansiedad_post"), pct = FALSE,
                                                              cohen = FALSE, icc = TRUE, ...))$items[[1]]$data, "values")$icc
  expect_equal(get(), ref$ICC[2], tolerance = 1e-8)
  expect_equal(get(icc_model = "mixed", icc_type = "consistency", icc_unit = "average"), ref$ICC[6], tolerance = 1e-8)
  expect_equal(get(icc_model = "oneway"), ref$ICC[1], tolerance = 1e-8)
  expect_equal(get(icc_model = "random", icc_type = "consistency"), ref$ICC[3], tolerance = 1e-8)
})

test_that("un ítem puede estar en varias subescalas", {
  set.seed(5)
  X <- as.data.frame(matrix(sample(1:5, 600, TRUE), 100, 6)); names(X) <- paste0("i", 1:6)
  ds <- comet_dataset(X)
  subs <- list(list(name = "A", items = c("i1", "i2", "i3", "i4")), list(name = "B", items = c("i4", "i5", "i6")))
  sc <- check_subscales(subs, names(X), "es")
  expect_null(sc$error)
  expect_equal(sc$shared, "i4")
  expect_equal(item_label("i4", sc), "i4^a,b^")
  r <- run_analysis("items", ds, list(items = names(X), subscales = subs, save_total = TRUE))
  tab <- Filter(function(it) identical(it$title, "Estadísticos de los ítems"), r$items)[[1]]
  v <- attr(tab$data, "values")
  expect_equal(nrow(v), 7)
  expect_equal(sum(grepl("^i4", v$item)), 2)
  # Ítem-resto de i4 en cada subescala.
  xa <- as.matrix(X[, c("i1", "i2", "i3", "i4")]); xb <- as.matrix(X[, c("i4", "i5", "i6")])
  expect_equal(v$rest[v$item == "i4^a^"], cor(xa[, 4], rowSums(xa[, 1:3])))
  expect_equal(v$rest[v$item == "i4^b^"], cor(xb[, 1], rowSums(xb[, 2:3])))
  # Las subescalas suman sus ítems (también los compartidos); el total, cada ítem una vez.
  expect_equal(r$save$punt_a$values, rowSums(xa))
  expect_equal(r$save$punt_b$values, rowSums(xb))
  expect_equal(r$save$punt_total$values, rowSums(as.matrix(X)))
})
