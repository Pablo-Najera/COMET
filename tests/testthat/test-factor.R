fa_tab <- function(r, title, values = TRUE) {
  it <- Filter(function(it) it$type == "table" && identical(it$title, title), r$items)
  if (!length(it)) return(NULL)
  if (values) attr(it[[1]]$data, "values") else it[[1]]$data
}

test_that("índices: FDI² (por simulación), H, ω, SR, EPTD y Bentler", {
  L <- matrix(c(.8, .7, .6, .5, 0, 0, 0, 0, 0, 0, 0, 0, .7, .6, .65, .55), 8, 2)
  Phi <- matrix(c(1, .4, .4, 1), 2)
  Theta <- diag(1 - rowSums((L %*% Phi) * L))
  Sigma <- L %*% Phi %*% t(L) + Theta
  # FDI²: correlación al cuadrado entre las puntuaciones por regresión y los
  # factores verdaderos (simulación con 200 000 casos).
  set.seed(1)
  N <- 2e5
  Fs <- MASS::mvrnorm(N, c(0, 0), Phi)
  Xs <- Fs %*% t(L) + matrix(rnorm(N * 8), N) %*% diag(sqrt(diag(Theta)))
  sc <- Xs %*% solve(Sigma) %*% L %*% Phi
  expect_equal(fdi2(L, Phi, Theta), c(cor(sc[, 1], Fs[, 1])^2, cor(sc[, 2], Fs[, 2])^2), tolerance = .01)
  # Un factor: FDI² = H.
  l <- c(.8, .7, .6, .5)
  expect_equal(fdi2(matrix(l), matrix(1), diag(1 - l^2)), hancock_h(l))
  expect_equal(omega_factor(l, diag(1 - l^2)), sum(l)^2 / (sum(l)^2 + sum(1 - l^2)))
  expect_equal(score_sr(.8), 2)
  expect_equal(score_eptd(1), 100)
  expect_equal(score_eptd(0), 50)
  expect_equal(bentler_simplicity(L), 1)
  expect_lt(bentler_simplicity(L + .3), 1)
  # ω total = (1'Σ1 − 1'Θ1) / 1'Σ1.
  one <- rep(1, 8)
  expect_equal(omega_total(L, Phi, Theta), 1 - sum(Theta) / sum(Sigma))
})

test_that("Haberman: una subescala fiable y poco relacionada aporta valor; con subescalas casi idénticas, no", {
  set.seed(2)
  n <- 800
  f <- MASS::mvrnorm(n, c(0, 0), matrix(c(1, .2, .2, 1), 2))
  X <- cbind(f[, 1] %o% rep(.8, 5), f[, 2] %o% rep(.8, 5)) + matrix(rnorm(n * 10, sd = .6), n)
  hb <- haberman(X, list(1:5, 6:10))
  expect_true(all(hb$prmse_s > hb$prmse_x))
  f2 <- MASS::mvrnorm(n, c(0, 0), matrix(c(1, .97, .97, 1), 2))
  X2 <- cbind(f2[, 1] %o% rep(.5, 3), f2[, 2] %o% rep(.5, 3)) + matrix(rnorm(n * 6), n)
  hb2 <- haberman(X2, list(1:3, 4:6))
  expect_true(all(hb2$prmse_s < hb2$prmse_x))
})

# Con lavaan (en la integración continua) ---------------------------------------------------------

hs_dataset <- function() {
  d <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  comet_dataset(d, "hs")
}
hs_factors <- list(list(name = "Visual", items = c("x1", "x2", "x3")), list(name = "Textual", items = c("x4", "x5", "x6")),
                   list(name = "Speed", items = c("x7", "x8", "x9")))

test_that("AFC: cargas, ajuste, uSRMR, ω (semTools), puntuaciones y sintaxis como lavaan", {
  skip_if_not_installed("lavaan")
  ds <- hs_dataset()
  d <- lavaan::HolzingerSwineford1939
  r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "cfa", factors = hs_factors, usrmr = TRUE,
                                      fit_trad = TRUE, fit_info = TRUE, save_scores = TRUE, haberman = TRUE, mod_indices = TRUE,
                                      load_extra = TRUE, residuals = TRUE, mi_min = 3.84))
  ref <- lavaan::cfa("Visual =~ x1 + x2 + x3\nTextual =~ x4 + x5 + x6\nSpeed =~ x7 + x8 + x9", d)
  pe <- lavaan::parameterEstimates(ref, standardized = TRUE)
  ct <- fa_tab(r, "Cargas factoriales: estimaciones")
  expect_equal(ct$std, pe$std.all[pe$op == "=~"], tolerance = 1e-6)
  expect_equal(ct$se, pe$se[pe$op == "=~"], tolerance = 1e-6)
  # Matriz de pesos: las cargas fijadas, "0"; las estimadas con asteriscos.
  lm <- fa_tab(r, "Cargas factoriales", values = FALSE)
  expect_equal(lm$f2[[1]], "0")
  expect_match(lm$f1[[2]], "\\\\\\*")
  Lr <- unclass(lavaan::lavInspect(ref, "std")$lambda)
  expect_equal(unname(as.matrix(fa_tab(r, "Cargas factoriales")[, c("f1", "f2", "f3")])), unname(Lr), tolerance = 1e-6)
  # Índices de modificación: todos los que superan el mínimo.
  mi <- lavaan::modindices(ref)
  mi <- mi[mi$op %in% c("=~", "~~") & mi$lhs != mi$rhs & mi$mi >= 3.84, ]
  expect_equal(nrow(fa_tab(r, "\u00cdndices de modificaci\u00f3n")), nrow(mi))
  # Residuos mayores que ,10, en negrita.
  rr <- fa_tab(r, "Correlaciones residuales", values = FALSE)
  res <- attr(fa_tab(r, "Correlaciones residuales", values = FALSE), "values")
  nb <- sum(vapply(rr[-1], function(col) sum(grepl("^\\*\\*", unlist(col))), 0))
  expect_equal(nb, sum(abs(res[lower.tri(res)]) > .10))
  fm <- lavaan::fitMeasures(ref)
  ft <- fa_tab(r, "Ajuste del modelo")
  expect_equal(ft$cfi, unname(fm["cfi"]), tolerance = 1e-8)
  expect_equal(ft$rmsea, unname(fm["rmsea"]), tolerance = 1e-8)
  expect_equal(ft$gfi, unname(fm["gfi_lisrel"]), tolerance = 1e-8)
  us <- lavaan::lavResiduals(ref)$summary
  expect_equal(ft$usrmr, max(0, us["usrmr", 1]), tolerance = 1e-8)
  # Tabla ancha: el IC del RMSEA, en la misma celda.
  expect_match(fa_tab(r, "Ajuste del modelo", values = FALSE)$rmsea, "\\[")
  rel <- fa_tab(r, "Fiabilidad y calidad de las puntuaciones")
  if (requireNamespace("semTools", quietly = TRUE)) {
    om <- semTools::compRelSEM(ref, obs.var = FALSE)
    expect_equal(rel$omega[1:3], unname(unlist(om)[c("Visual", "Textual", "Speed")]), tolerance = 1e-6)
  }
  sc <- lavaan::lavPredict(ref)
  expect_equal(r$save$fac_visual$values, unname(sc[, "Visual"]), tolerance = 1e-6)
  expect_true(!is.null(fa_tab(r, "Valor añadido de las subpuntuaciones (Haberman)")))
  expect_true(!is.null(fa_tab(r, "Índices de modificación")))
  # La misma AFC con sintaxis y una correlación entre errores.
  r2 <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "cfa",
                                       syntax = "vis =~ x1 + x2 + x3\ntex =~ x4 + x5 + x6\nspe =~ x7 + x8 + x9",
                                       error_cors = "x7 – x8"))
  ref2 <- lavaan::cfa("vis =~ x1 + x2 + x3\ntex =~ x4 + x5 + x6\nspe =~ x7 + x8 + x9\nx7 ~~ x8", d)
  ft2 <- fa_tab(r2, "Ajuste del modelo")
  expect_equal(ft2$cfi, as.numeric(lavaan::fitMeasures(ref2, "cfi")), tolerance = 1e-8)
  expect_true(!is.null(fa_tab(r2, "Correlaciones entre errores")))
})

test_that("AFE: rotaciones, KMO, Bartlett, target y MLR como lavaan y psych", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("GPArotation")
  ds <- hs_dataset()
  d <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  me <- 'efa("e")*f1 + efa("e")*f2 + efa("e")*f3 =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9'
  for (rot in c("oblimin", "geomin", "varimax")) {
    r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), n_factors = 3, rotation = rot, color = TRUE))
    ref <- lavaan::cfa(me, d, rotation = rot, rotation.args = list(orthogonal = rot == "varimax"))
    Lr <- unclass(lavaan::lavInspect(ref, "std")$lambda)
    Lr <- sweep(Lr, 2, ifelse(colSums(Lr) < 0, -1, 1), "*")
    lt <- fa_tab(r, "Cargas factoriales")
    expect_equal(unname(as.matrix(lt[, c("f1", "f2", "f3")])), unname(Lr), tolerance = 1e-4, info = rot)
  }
  ad <- fa_tab(r, "Adecuación de los datos")
  R <- cor(d)
  expect_equal(ad$value[1], psych::KMO(R)$MSA, tolerance = 1e-8)
  expect_equal(ad$value[2], psych::cortest.bartlett(R, n = nrow(d))$chisq, tolerance = 1e-8)
  # Target parcialmente especificada con los factores.
  rt <- run_analysis("factor", ds, list(items = paste0("x", 1:9), rotation = "target", factors = hs_factors))
  tg <- matrix(0, 9, 3); tg[1:3, 1] <- NA; tg[4:6, 2] <- NA; tg[7:9, 3] <- NA
  ref <- lavaan::cfa(me, d, rotation = "pst", rotation.args = list(orthogonal = FALSE, target = ifelse(is.na(tg), 0, tg), target.mask = 1 * !is.na(tg)))
  Lr <- unclass(lavaan::lavInspect(ref, "std")$lambda); Lr <- sweep(Lr, 2, ifelse(colSums(Lr) < 0, -1, 1), "*")
  expect_equal(unname(as.matrix(fa_tab(rt, "Cargas factoriales")[, c("f1", "f2", "f3")])), unname(Lr), tolerance = 1e-5)
  # MLR: índices robustos.
  rm <- run_analysis("factor", ds, list(items = paste0("x", 1:9), n_factors = 2, estimator = "MLR"))
  ref <- lavaan::cfa('efa("e")*f1 + efa("e")*f2 =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9', d, estimator = "MLR", rotation = "oblimin")
  ft <- fa_tab(rm, "Ajuste del modelo")
  expect_equal(ft$cfi, as.numeric(lavaan::fitMeasures(ref, "cfi.robust")), tolerance = 1e-6)
})

test_that("AFE y AFC con ítems ordinales (ULSMV automático)", {
  skip_if_not_installed("lavaan")
  ds <- example_dataset()
  d <- analysis_data(ds)
  r <- run_analysis("factor", ds, list(items = paste0("ans", 1:6), n_factors = 1))
  expect_true(!is.null(fa_tab(r, "Cargas factoriales")))
  dd <- d[paste0("ans", 1:6)]
  if (all(vapply(dd, is.numeric, TRUE))) succeed() else {
    ref <- lavaan::cfa('efa("e")*f1 =~ ans1 + ans2 + ans3 + ans4 + ans5 + ans6', dd, ordered = names(dd), estimator = "ULSMV")
    expect_equal(abs(fa_tab(r, "Cargas factoriales")$f1), abs(unname(lavaan::lavInspect(ref, "std")$lambda[, 1])), tolerance = 1e-6)
  }
})

test_that("regularizado: con la penalizaci\u00f3n m\u00e1xima, el AFC de lavaan (ML sobre las correlaciones)", {
  skip_if_not_installed("lavaan")
  d <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  R <- cor(d); n <- nrow(d)
  pa <- reg_path(R, n, list(1:3, 4:6, 7:9), n_lambda = 10)
  ref <- lavaan::cfa("f1 =~ x1 + x2 + x3\nf2 =~ x4 + x5 + x6\nf3 =~ x7 + x8 + x9", sample.cov = R, sample.nobs = n,
                     sample.cov.rescale = FALSE, std.lv = TRUE)
  Lr <- unclass(lavaan::lavInspect(ref, "std")$lambda)
  expect_equal(unname(reg_standardize(pa$solutions[[1]])$L), unname(Lr), tolerance = 1e-4)
  expect_equal(pa$solutions[[1]]$chisq, as.numeric(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-4)
  fi <- reg_fit_indices(pa$solutions[[1]], R, n)
  fm <- lavaan::fitMeasures(ref)
  expect_equal(fi$cfi, unname(fm["cfi"]), tolerance = 1e-4)
  expect_equal(fi$tli, unname(fm["tli"]), tolerance = 1e-4)
  expect_equal(fi$rmsea, unname(fm["rmsea"]), tolerance = 1e-4)
  expect_equal(c(fi$rmsea_lo, fi$rmsea_hi), unname(fm[c("rmsea.ci.lower", "rmsea.ci.upper")]), tolerance = 1e-3)
  expect_equal(fi$srmr, unname(fm["srmr"]), tolerance = 1e-4)
})

test_that("ECFA con el SRMR insesgado (por defecto) no falla al unir las filas de ajuste", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("GPArotation")
  ds <- hs_dataset()
  r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "ecfa", n_factors = 3, usrmr = TRUE))
  expect_false(any(vapply(r$items, function(x) identical(x$type, "error"), TRUE)))
  a <- get_analysis("factor")
  defs <- default_options(a)
  expect_true(isTRUE(defs$usrmr))
  expect_true(isTRUE(defs$color))
})

test_that("ECFA: el AFC final es el de lavaan con las cargas retenidas", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("GPArotation")
  ds <- hs_dataset()
  d <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
  for (rule in c("sig", "bonf", "r2")) {
    r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "ecfa", n_factors = 3, rotation = "geomin",
                                        ecfa_rule = rule, ecfa_bic = FALSE, ecfa_phi = .9))
    et <- fa_tab(r, "AFEC: primer paso (AFE)", values = FALSE)
    expect_false(is.null(et), info = rule)
    # Cargas retenidas: las que van en negrita.
    syn <- vapply(1:3, function(j) {
      it <- et$item[vapply(et[[paste0("f", j)]], function(v) is.character(v) && grepl("^\\*\\*", v), TRUE)]
      paste0("Factor", j, " =~ ", paste(it, collapse = " + "))
    }, "")
    ref <- lavaan::cfa(paste(syn, collapse = "\n"), d)
    ft <- fa_tab(r, "Ajuste del modelo")
    expect_equal(ft$chisq[2], as.numeric(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6, info = rule)
    expect_equal(nrow(ft), 2)
  }
  # \u03c6 por BIC: se elige el modelo con menor BIC.
  r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "ecfa", n_factors = 3, rotation = "geomin"))
  mt <- fa_tab(r, "AFEC: modelos evaluados")
  expect_equal(which(mt$chosen == "\u2713"), which.min(mt$bic))
})

test_that("regularizado: ULS, DWLS y correcciones robustas iguales a lavaan en el AFC (extremo de m\u00e1xima penalizaci\u00f3n)", {
  skip_if_not_installed("lavaan")
  ds <- example_dataset()
  af <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  fa3 <- list(list(name = "A", items = paste0("apo", 1:4)), list(name = "P", items = paste0("pro", 1:4)),
              list(name = "E", items = paste0("evi", 1:4)))
  d <- na.omit(analysis_data(ds)[af])
  z <- as.data.frame(lapply(d, function(x) (x - mean(x)) / sqrt(mean((x - mean(x))^2))))
  z1 <- as.data.frame(scale(d))
  syn <- "A =~ apo1 + apo2 + apo3 + apo4\nP =~ pro1 + pro2 + pro3 + pro4\nE =~ evi1 + evi2 + evi3 + evi4"
  run_cfa_end <- function(est, data = ds, mlr = "yb") run_analysis("factor", data, list(items = af, model = "reg", factors = fa3, estimator = est,
                                                                                       reg_bic = FALSE, reg_position = 100, reg_mlr = mlr))
  std_L <- function(r) as.matrix(fa_tab(r, "Cargas factoriales")[, 2:4])
  ref_L <- function(f) unclass(lavaan::lavInspect(f, "std")$lambda)
  for (est in c("ULS", "MLR", "MLM", "ULSMV")) {
    r <- if (est == "MLM") run_cfa_end("MLR", mlr = "sb") else run_cfa_end(est)
    lav_est <- est
    ref <- lavaan::cfa(syn, if (est %in% c("MLR", "MLM")) z else z1, estimator = lav_est, std.lv = TRUE)
    fm <- lavaan::fitMeasures(ref)
    ft <- fa_tab(r, "Ajuste del modelo")
    expect_equal(unname(std_L(r)), unname(ref_L(ref)), tolerance = 1e-3, info = est)
    if (est == "ULS") {
      # Residual de Browne con teoría normal (el χ² de ULS por defecto desde lavaan 0.6-18).
      # lavaan 0.6 devuelve la prueba sola; lavaan 0.7, una lista con la est\u00e1ndar y esta.
      bt <- lavaan::lavTest(ref, test = "browne.residual.nt")
      if (is.null(bt$stat)) bt <- bt[["browne.residual.nt"]]
      expect_equal(ft$chisq, bt$stat, tolerance = 1e-3, info = est)
    } else {
      expect_equal(ft$chisq, unname(fm["chisq.scaled"]), tolerance = 1e-3, info = est)
      expect_equal(ft$cfi, unname(fm["cfi.scaled"]), tolerance = 1e-3, info = est)
      expect_equal(ft$rmsea, unname(fm["rmsea.scaled"]), tolerance = 1e-3, info = est)
    }
  }
  # DWLS con datos cuantitativos (WLSMV en lavaan, con ordered = FALSE).
  r <- run_cfa_end("WLSMV")
  ref <- lavaan::cfa(syn, z1, estimator = "WLSMV", ordered = FALSE, std.lv = TRUE)
  fm <- lavaan::fitMeasures(ref)
  ft <- fa_tab(r, "Ajuste del modelo")
  expect_equal(unname(std_L(r)), unname(ref_L(ref)), tolerance = 1e-3)
  expect_equal(ft$chisq, unname(fm["chisq.scaled"]), tolerance = 1e-3)
  expect_equal(ft$rmsea, unname(fm["rmsea.scaled"]), tolerance = 1e-3)
  # \u00cdtems ordinales: polic\u00f3ricas y Gamma de lavaan.
  ds2 <- ds
  for (v in af) ds2 <- set_measure(ds2, v, "ordinal")
  for (est in c("ULSMV", "WLSMV")) {
    r <- run_cfa_end(est, ds2)
    ref <- lavaan::cfa(syn, d, estimator = est, ordered = af, std.lv = TRUE)
    fm <- lavaan::fitMeasures(ref)
    ft <- fa_tab(r, "Ajuste del modelo")
    expect_equal(unname(std_L(r)), unname(ref_L(ref)), tolerance = 1e-3, info = paste("ordinal", est))
    expect_equal(ft$chisq, unname(fm["chisq.scaled"]), tolerance = 1e-3, info = paste("ordinal", est))
    expect_equal(ft$cfi, unname(fm["cfi.scaled"]), tolerance = 1e-3, info = paste("ordinal", est))
    expect_equal(ft$rmsea, unname(fm["rmsea.scaled"]), tolerance = 1e-3, info = paste("ordinal", est))
  }
})

test_that("regularizado: la posici\u00f3n 0 con rotaci\u00f3n target es el AFE con target de COMET", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("GPArotation")
  ds <- example_dataset()
  af <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  fa3 <- list(list(name = "A", items = paste0("apo", 1:4)), list(name = "P", items = paste0("pro", 1:4)),
              list(name = "E", items = paste0("evi", 1:4)))
  r <- run_analysis("factor", ds, list(items = af, model = "reg", factors = fa3, reg_bic = FALSE, reg_position = 0))
  e <- run_analysis("factor", ds, list(items = af, model = "efa", rotation = "target", factors = fa3, chisq_bartlett = FALSE))
  Lr <- as.matrix(fa_tab(r, "Cargas factoriales")[, 2:4])
  Le <- as.matrix(fa_tab(e, "Cargas factoriales")[, 2:4])
  expect_equal(unname(Lr), unname(Le), tolerance = 5e-3)
  expect_equal(fa_tab(r, "Ajuste del modelo")$chisq, fa_tab(e, "Ajuste del modelo")$chisq, tolerance = 1e-3)
  expect_equal(fa_tab(r, "Ajuste del modelo")$df, fa_tab(e, "Ajuste del modelo")$df)
})

test_that("AFC con un ítem en dos factores: carga cruzada libre, como en lavaan", {
  skip_if_not_installed("lavaan")
  ds <- example_dataset()
  af <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  fa3 <- list(list(name = "A", items = paste0("apo", 1:4)), list(name = "P", items = c(paste0("pro", 1:4), "apo4")),
              list(name = "E", items = paste0("evi", 1:4)))
  r <- run_analysis("factor", ds, list(items = af, model = "cfa", factors = fa3))
  d <- na.omit(analysis_data(ds)[af])
  ref <- lavaan::cfa("A =~ apo1 + apo2 + apo3 + apo4\nP =~ pro1 + pro2 + pro3 + pro4 + apo4\nE =~ evi1 + evi2 + evi3 + evi4", d)
  expect_equal(fa_tab(r, "Ajuste del modelo")$chisq, as.numeric(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-6)
  expect_equal(fa_tab(r, "Ajuste del modelo")$df, as.numeric(lavaan::fitMeasures(ref, "df")))
})

test_that("AFEC con división de la muestra: alineación, retención, ajuste y gráfico", {
  # Alineación: una permutación con un signo cambiado se deshace.
  L <- matrix(c(.8, .7, .6, 0, 0, 0, 0, 0, 0, .7, .6, .5), 6, 2)
  al <- ecfa_align(-L[, 2:1], L)
  expect_equal(sweep((-L[, 2:1])[, al$perm], 2, al$sign, "*"), L)
  skip_if_not_installed("lavaan")
  ds <- example_dataset()
  it <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  r <- run_analysis("factor", ds, list(items = it, model = "ecfa", n_factors = 3, ecfa_rule = "sig",
                                       ecfa_split = TRUE, ecfa_reps = 4, ecfa_seed = 7))
  titles <- vapply(r$items, function(x) if (is.null(x$title)) "" else localize(x$title, "es"), "")
  expect_true(any(grepl("Retenci\u00f3n de las cargas", titles)))
  expect_true(any(grepl("Ajuste del AFC en las r\u00e9plicas", titles)))
  expect_true(any(grepl("cargas en las r\u00e9plicas", titles)))
  ret <- attr(r$items[[which(grepl("Retenci\u00f3n", titles))]]$data, "values")
  expect_true(all(unlist(ret[-1]) >= 0 & unlist(ret[-1]) <= 1))
  # Las cargas principales (con la regla de significación) se retienen siempre.
  expect_equal(ret$f1[1:3], c(1, 1, 1))
  # Misma semilla, mismo resultado.
  r2 <- run_analysis("factor", ds, list(items = it, model = "ecfa", n_factors = 3, ecfa_rule = "sig",
                                        ecfa_split = TRUE, ecfa_reps = 4, ecfa_seed = 7))
  expect_equal(attr(r2$items[[which(grepl("Retenci\u00f3n", titles))]]$data, "values"), ret)
  # Cualquier n\u00famero de r\u00e9plicas, sin m\u00ednimo de 100 (Pablo, 19-12), tambi\u00e9n una sola.
  expect_equal(resolve_options(get_analysis("factor"), list(ecfa_reps = 4))$ecfa_reps, 4)
  r1 <- run_analysis("factor", ds, list(items = it, model = "ecfa", n_factors = 3, ecfa_rule = "sig",
                                        ecfa_split = TRUE, ecfa_reps = 1, ecfa_seed = 7))
  expect_false(any(vapply(r1$items, `[[`, "", "type") == "error"))
})

test_that("varianza explicada: % acumulado por defecto, tambi\u00e9n oblicua (referencia: psych::fa, como jamovi)", {
  skip_if_not_installed("lavaan"); skip_if_not_installed("psych"); skip_if_not_installed("GPArotation")
  ds <- example_dataset()
  items <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
  d <- stats::na.omit(analysis_data(ds)[items])
  for (rot in c("oblimin", "varimax")) {
    r <- run_analysis("factor", ds, list(items = items, n_factors = 3, estimator = "ML", rotation = rot))
    vt <- fa_tab(r, "Varianza explicada")
    expect_true(all(c("ss", "pct", "cum") %in% names(vt)))
    ref <- psych::fa(d, nfactors = 3, fm = "ml", rotate = rot)
    va <- ref$Vaccounted
    # Los factores pueden salir en otro orden: se comparan ordenados.
    expect_equal(sort(vt$ss), sort(unname(va["SS loadings", ])), tolerance = 2e-3)
    expect_equal(vt$cum[3], 100 * unname(va["Cumulative Var", 3]), tolerance = 2e-3)
    expect_equal(vt$cum, cumsum(vt$pct), tolerance = 1e-10)
  }
})
