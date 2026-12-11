fa_tab2 <- function(r, title, values = TRUE) {
  it <- Filter(function(it) it$type == "table" && identical(it$title, title), r$items)
  if (!length(it)) return(NULL)
  if (values) attr(it[[1]]$data, "values") else it[[1]]$data
}

no_error <- function(r) {
  errs <- Filter(function(it) identical(it$type, "error"), r$items)
  expect_true(length(errs) == 0, info = paste(vapply(errs, `[[`, "", "text"), collapse = " | "))
}

# Población bifactor con una carga cruzada en un específico.
bf_population <- function() {
  Lg <- c(.6, .5, .6, .5, .5, .6, .4, .6, .5, .5, .6, .4)
  Ls <- matrix(0, 12, 3)
  Ls[1:4, 1] <- c(.5, .4, .5, .4); Ls[5:8, 2] <- c(.4, .5, .4, .5); Ls[9:12, 3] <- c(.5, .4, .4, .5)
  Ls[4, 2] <- .3
  L <- cbind(Lg, Ls)
  R <- L %*% t(L); diag(R) <- 1
  list(L = L, R = R)
}

first_order <- function(R, k) {
  fo <- psych::fa(R, nfactors = k, rotate = "none", fm = "minres")
  # Primer orden oblicuo: oblimin (como en COMET) si está GPArotation; si no, promax.
  if (requireNamespace("GPArotation", quietly = TRUE)) {
    ob <- GPArotation::oblimin(unclass(fo$loadings), normalize = FALSE, eps = 1e-8, maxit = 5000)
    list(L = unclass(ob$loadings), Phi = ob$Phi)
  } else {
    pr <- stats::promax(unclass(fo$loadings))
    Phi <- solve(crossprod(pr$rotmat)); d <- sqrt(diag(Phi))
    list(L = sweep(unclass(pr$loadings), 2, d, "*"), Phi = Phi / outer(d, d))
  }
}
match_cols <- function(est, L) {
  perm <- apply(abs(stats::cor(est[, -1], L[, -1])), 2, which.max)
  cbind(est[, 1], est[, -1][, perm])
}

test_that("SLiD recupera un bifactor con cargas no proporcionales (donde Schmid-Leiman se sesga)", {
  Lg <- c(.7, .6, .5, .4, .7, .6, .5, .4, .7, .6, .5, .4)
  Ls <- matrix(0, 12, 3)
  Ls[1:4, 1] <- c(.2, .4, .5, .6); Ls[5:8, 2] <- c(.6, .5, .4, .3); Ls[9:12, 3] <- c(.3, .5, .3, .5)
  L <- cbind(Lg, Ls); R <- L %*% t(L); diag(R) <- 1
  A0 <- unclass(psych::fa(R, nfactors = 4, rotate = "none", fm = "minres")$loadings)
  fo <- first_order(R, 3)
  sl <- schmid_leiman(fo$L, fo$Phi)
  r <- slid(A0, sl$loadings)
  expect_true(r$converged)
  expect_equal(unname(match_cols(r$loadings, L)), unname(L), tolerance = 1e-3)
  expect_gt(max(abs(sl$loadings[, 1] - Lg)), .05)
})

test_that("SLiD con una carga cruzada: mejora a Schmid-Leiman en el factor general", {
  pop <- bf_population()
  A0 <- unclass(psych::fa(pop$R, nfactors = 4, rotate = "none", fm = "minres")$loadings)
  fo <- first_order(pop$R, 3)
  sl <- schmid_leiman(fo$L, fo$Phi)
  r <- slid(A0, sl$loadings)
  expect_true(r$converged)
  err <- function(x) mean(abs(x - pop$L[, 1]))
  expect_lt(err(r$loadings[, 1]), err(sl$loadings[, 1]))
  expect_lt(err(r$loadings[, 1]), .05)
})

test_that("Schmid-Leiman coincide con psych::schmid", {
  skip_if_not_installed("GPArotation")
  pop <- bf_population()
  ps <- suppressWarnings(psych::schmid(pop$R, nfactors = 3, fm = "minres", rotate = "oblimin", plot = FALSE))
  sl <- schmid_leiman(unclass(ps$oblique), ps$phi)
  expect_equal(abs(unname(sl$loadings[, 1])), abs(unname(ps$sl[, 1])), tolerance = 1e-3)
  expect_equal(abs(c(sl$specific)), abs(c(ps$sl[, 2:4])), tolerance = 1e-3)
})

test_that("bi-cuartim\u00edn: el criterio no es peor que el de GPArotation::bifactorT", {
  skip_if_not_installed("GPArotation")
  pop <- bf_population()
  A0 <- unclass(psych::fa(pop$R, nfactors = 4, rotate = "none", fm = "minres")$loadings)
  ours <- bifactor_jb(A0, starts = 20)
  ref <- GPArotation::bifactorT(A0, normalize = FALSE, eps = 1e-6, maxit = 2000)
  expect_lte(ours$f, crit_biquartimin(unclass(ref$loadings))$f + 1e-6)
  # Misma solución que GPArotation desde la identidad.
  one <- gpa_orth(A0, crit_biquartimin)
  expect_equal(one$f, crit_biquartimin(unclass(ref$loadings))$f, tolerance = 1e-5)
})

test_that("\u00edndices bifactor: \u03c9, \u03c9h, \u03c9hs, ECV, PUC e I-ECV con sus f\u00f3rmulas", {
  pop <- bf_population()
  L <- pop$L
  Th <- diag(1 - rowSums(L^2))
  bi <- bifactor_indices(L, 1, 2:4, Th)
  S <- L %*% t(L) + Th
  expect_equal(bi$table$omega_h[1], sum(L[, 1])^2 / sum(S))
  expect_equal(bi$table$omega[1], 1 - sum(Th) / sum(S))
  ix <- 1:4
  expect_equal(bi$table$omega_h[2], sum(L[ix, 2])^2 / sum(S[ix, ix]))
  expect_equal(bi$ecv, sum(L[, 1]^2) / sum(L^2))
  expect_equal(bi$table$ecv[2], sum(L[ix, 2]^2) / (sum(L[ix, 2]^2) + sum(L[ix, 1]^2)))
  expect_equal(bi$puc, (66 - 3 * 6) / 66)
  expect_equal(bi$iecv, L[, 1]^2 / rowSums(L^2))
  expect_equal(bi$table$h[1], hancock_h(L[, 1]))
  # ARPB: cero si las cargas coinciden.
  expect_equal(arpb(L[, 1], L[, 1]), 0)
  expect_equal(arpb(L[, 1] * 1.1, L[, 1]), .1)
})

test_that("Schmid-Leiman de un segundo orden reproduce la matriz implicada", {
  L1 <- matrix(0, 9, 3); L1[1:3, 1] <- .7; L1[4:6, 2] <- .6; L1[7:9, 3] <- .8
  Gam <- matrix(c(.8, .7, .6), 3, 1)
  Psi <- Gam %*% t(Gam); diag(Psi) <- 1
  hb <- higher_to_bifactor(L1, Gam)
  expect_equal(hb$loadings %*% hb$Phi %*% t(hb$loadings), L1 %*% Psi %*% t(L1))
  expect_equal(hb$gen, 1)
  # Con dos factores de segundo orden correlacionados.
  L1 <- matrix(0, 12, 4); for (j in 1:4) L1[(3 * j - 2):(3 * j), j] <- .7
  Gam <- matrix(0, 4, 2); Gam[1:2, 1] <- c(.8, .7); Gam[3:4, 2] <- c(.6, .7)
  Phi2 <- matrix(c(1, .5, .5, 1), 2)
  Psi <- Gam %*% Phi2 %*% t(Gam); diag(Psi) <- 1
  hb <- higher_to_bifactor(L1, Gam, Phi2)
  expect_equal(hb$loadings %*% hb$Phi %*% t(hb$loadings), L1 %*% Psi %*% t(L1))
})

test_that("sintaxis del bifactor y del segundo orden", {
  bs <- bifactor_syntax(paste0("v", 1:6), list(1:6), list(1:3, 4:6), matrix(integer(0), 0, 2))
  expect_equal(bs$latents, c("G1", "F1", "F2"))
  expect_true(all(c("G1 ~~ 0*F1", "G1 ~~ 0*F2", "F1 ~~ 0*F2") %in% bs$lines))
  bs2 <- bifactor_syntax(paste0("v", 1:6), list(1:3, 4:6), list(1:3, 4:6), matrix(integer(0), 0, 2), generals_cor = TRUE)
  expect_false("G1 ~~ 0*G2" %in% bs2$lines)
  expect_equal(higher_syntax(list(1:3)), "H1 =~ F1 + F2 + F3")
  expect_equal(higher_syntax(list(1:2)), "H1 =~ eq1*F1 + eq1*F2")
  # Invarianza longitudinal: cada ocasión con sus factores, ítems y etiquetas.
  l <- inv_occasion_lines(c("F1 =~ v1 + v2", "H1 =~ eq1*F1 + eq1*F2"), 2, c(v1 = "v7", v2 = "v8"))
  expect_equal(l, c("F1_o2 =~ v7 + v8", "H1_o2 =~ eq1_o2*F1_o2 + eq1_o2*F2_o2"))
  # Pasos de la invarianza.
  expect_equal(vapply(inv_step_defs(FALSE, TRUE, TRUE, FALSE), `[[`, "", "id"), c("configural", "metric", "scalar"))
  expect_equal(vapply(inv_step_defs(TRUE, TRUE, TRUE, TRUE), `[[`, "", "id"), c("configural", "thresholds", "metric", "scalar", "strict"))
  expect_equal(inv_step_defs(TRUE, TRUE, TRUE, FALSE)[[4]]$equal, c("thresholds", "loadings", "intercepts"))
  # Invarianza parcial.
  ch <- inv_free_choices(c("a", "b"))
  expect_length(ch, 6)
  expect_equal(inv_partial(ch[c(1, 4, 6)], c("a", "b"), c("v1", "v2"), list("F1", "F1"), c(NA, 3)),
               c("F1=~v1", "v2|t1", "v2|t2", "v2|t3", "v2~~v2"))
  # Criterios.
  expect_true(inv_holds("metric", c(cfi = -.005, rmsea = .01, srmr = .02), "chen"))
  expect_false(inv_holds("scalar", c(cfi = -.005, rmsea = .01, srmr = .02), "chen"))
  expect_true(inv_holds("scalar", c(cfi = -.005, rmsea = .03, srmr = .02), "cheung"))
})

# Con lavaan y semTools (en la integración continua) --------------------------------------------

hs_ds <- function(cols = paste0("x", 1:9), scale = FALSE) {
  d <- lavaan::HolzingerSwineford1939[c("school", cols)]
  if (scale) d[cols] <- lapply(d[cols], function(x) as.numeric(scale(x)))
  comet_dataset(d, "hs")
}
hs_f <- list(list(name = "Visual", items = c("x1", "x2", "x3")), list(name = "Textual", items = c("x4", "x5", "x6")),
             list(name = "Speed", items = c("x7", "x8", "x9")))

test_that("AFC bifactor: cargas y ajuste como lavaan; \u03c9h con sus f\u00f3rmulas", {
  skip_if_not_installed("lavaan")
  pop <- bf_population()
  set.seed(5)
  X <- MASS::mvrnorm(1000, rep(0, 12), pop$R)
  d <- as.data.frame(X); names(d) <- paste0("i", 1:12)
  ds <- comet_dataset(d, "bf")
  fs <- list(list(name = "S1", items = paste0("i", 1:4)), list(name = "S2", items = paste0("i", 5:8)), list(name = "S3", items = paste0("i", 9:12)))
  r <- run_analysis("factor", ds, list(items = names(d), model = "cfa", structure = "bifactor", factors = fs,
                                       bf_indices = TRUE, bf_iecv = TRUE, bf_arpb = TRUE, bf_compare = TRUE))
  no_error(r)
  # Holzinger y Swineford (dif\u00edcil de estimar como bifactor): sin errores de COMET.
  old <- options(comet.debug = TRUE); on.exit(options(old), add = TRUE)
  no_error(run_analysis("factor", hs_ds(), list(items = paste0("x", 1:9), model = "cfa", structure = "bifactor", factors = hs_f, bf_compare = TRUE)))
  ref <- lavaan::cfa(paste("G =~", paste(names(d), collapse = " + "), "\nS1 =~ i1+i2+i3+i4\nS2 =~ i5+i6+i7+i8\nS3 =~ i9+i10+i11+i12"),
                     d, orthogonal = TRUE)
  Lr <- unclass(lavaan::lavInspect(ref, "std")$lambda)
  Lr <- sweep(Lr, 2, ifelse(colSums(Lr) < 0, -1, 1), "*")
  L <- as.matrix(fa_tab2(r, "Cargas factoriales")[, paste0("f", 1:4)])
  expect_equal(unname(L), unname(Lr), tolerance = 1e-4)
  ft <- fa_tab2(r, "Ajuste del modelo")
  expect_equal(nrow(ft), 3)
  expect_equal(ft$chisq[3], unname(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-4)
  bi <- fa_tab2(r, "\u00cdndices bifactor")
  Th <- unclass(lavaan::lavInspect(ref, "std")$theta)
  S <- Lr %*% t(Lr) + Th
  expect_equal(bi$omega_h[1], sum(Lr[, 1])^2 / sum(S), tolerance = 1e-4)
  expect_equal(nrow(bi), 4)
  expect_false(is.null(fa_tab2(r, "I-ECV de cada \u00edtem")))
  expect_true(any(vapply(r$items, function(it) it$type == "note" && grepl("ARPB", it$text), TRUE)))
})

test_that("AFC de segundo orden: \u03c9h del de segundo orden como semTools::reliabilityL2", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("semTools")
  r <- run_analysis("factor", hs_ds(scale = TRUE), list(items = paste0("x", 1:9), model = "cfa", structure = "higher", factors = hs_f,
                                                        bf_indices = TRUE))
  no_error(r)
  d <- lavaan::HolzingerSwineford1939; d[paste0("x", 1:9)] <- lapply(d[paste0("x", 1:9)], function(x) as.numeric(scale(x)))
  ref <- lavaan::cfa("V =~ x1+x2+x3\nT =~ x4+x5+x6\nS =~ x7+x8+x9\nH =~ V + T + S", d)
  gt <- fa_tab2(r, "Cargas de segundo orden")
  g_ref <- unclass(lavaan::lavInspect(ref, "std")$beta)[c("V", "T", "S"), "H"]
  expect_equal(abs(gt$h1), abs(unname(g_ref)), tolerance = 1e-4)
  bi <- fa_tab2(r, "\u00cdndices bifactor")
  rl <- suppressWarnings(semTools::reliabilityL2(ref, "H"))
  expect_equal(bi$omega_h[1], unname(rl[["omegaL1"]]), tolerance = 1e-3)
  expect_false(is.null(fa_tab2(r, "Soluci\u00f3n de Schmid-Leiman")))
})

test_that("AFE bifactor (SLiD, Schmid-Leiman y bi-cuartim\u00edn) y de segundo orden", {
  skip_if_not_installed("lavaan")
  ds <- hs_ds()
  for (m in c("slid", "sl", "jb")) {
    r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "efa", structure = "bifactor", n_factors = 3,
                                         bifactor_method = m, bf_indices = TRUE, save_scores = TRUE))
    no_error(r)
    L <- fa_tab2(r, "Cargas factoriales")
    expect_equal(ncol(L), 1 + 4 + 1, info = m)
    expect_false(is.null(fa_tab2(r, "\u00cdndices bifactor")), info = m)
    expect_length(r$save, 4)
  }
  r <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "efa", structure = "higher", n_factors = 3, rotation = "oblimin"))
  expect_false(is.null(fa_tab2(r, "Cargas de segundo orden")))
  r2 <- run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "efa", structure = "higher", n_factors = 3, rotation = "varimax"))
  expect_true(any(vapply(r2$items, `[[`, "", "type") == "error"))
})

test_that("invarianza entre grupos: \u03c7\u00b2 de cada paso como lavaan con group.equal", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("semTools")
  r <- run_analysis("factor", hs_ds(), list(items = paste0("x", 1:9), model = "cfa", factors = hs_f, inv_type = "groups",
                                            inv_group = "school", inv_score = TRUE, inv_dmacs = TRUE, inv_by_group = TRUE, inv_means = TRUE))
  it <- fa_tab2(r, "Invarianza de medida entre grupos")
  d <- lavaan::HolzingerSwineford1939
  m <- "V =~ x1+x2+x3\nT =~ x4+x5+x6\nS =~ x7+x8+x9"
  cf <- lavaan::cfa(m, d, group = "school")
  me <- lavaan::cfa(m, d, group = "school", group.equal = "loadings")
  sc <- lavaan::cfa(m, d, group = "school", group.equal = c("loadings", "intercepts"))
  expect_equal(it$chisq, unname(c(lavaan::fitMeasures(cf, "chisq"), lavaan::fitMeasures(me, "chisq"), lavaan::fitMeasures(sc, "chisq"))),
               tolerance = 1e-4)
  expect_equal(it$df, c(48, 54, 60))
  expect_equal(it$holds[2:3], c("S\u00ed", "No"))
  expect_false(is.null(fa_tab2(r, "Igualdades que m\u00e1s empeoran el ajuste")))
  mm <- fa_tab2(r, "Medias y varianzas latentes")
  expect_equal(nrow(mm), 3)
  dm <- fa_tab2(r, "Tama\u00f1o del efecto de la no invarianza (dMACS)")
  expect_equal(nrow(dm), 9)
  expect_true(all(dm$dmacs >= 0))
  # Invarianza parcial: el intercepto de x3 libre, como group.partial.
  r2 <- run_analysis("factor", hs_ds(), list(items = paste0("x", 1:9), model = "cfa", factors = hs_f, inv_type = "groups",
                                             inv_group = "school", inv_free = "\u03bd/\u03c4 x3"))
  sp <- lavaan::cfa(m, d, group = "school", group.equal = c("loadings", "intercepts"), group.partial = "x3~1")
  expect_equal(fa_tab2(r2, "Invarianza de medida entre grupos")$chisq[3], unname(lavaan::fitMeasures(sp, "chisq")), tolerance = 1e-4)
})

test_that("invarianza longitudinal: configural como lavaan con los errores del mismo \u00edtem correlacionados", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("semTools")
  set.seed(3)
  n <- 400
  f <- MASS::mvrnorm(n, c(0, .3), matrix(c(1, .6, .6, 1.2), 2))
  e <- MASS::mvrnorm(n, rep(0, 8), diag(.5, 8) + kronecker(matrix(c(0, .1, .1, 0), 2), diag(4)))
  X <- cbind(f[, 1] %o% c(.8, .7, .6, .7), f[, 2] %o% c(.8, .7, .6, .7)) + e
  d <- as.data.frame(X); names(d) <- c(paste0("a", 1:4), paste0("b", 1:4))
  ds <- comet_dataset(d, "long")
  r <- run_analysis("factor", ds, list(items = names(d), model = "cfa", factors = list(list(name = "F", items = paste0("a", 1:4))),
                                       inv_type = "long", occasions = list(list(name = "T1", items = paste0("a", 1:4)),
                                                                           list(name = "T2", items = paste0("b", 1:4))),
                                       inv_means = TRUE))
  it <- fa_tab2(r, "Invarianza de medida longitudinal")
  ref <- lavaan::cfa("F1 =~ a1+a2+a3+a4\nF2 =~ b1+b2+b3+b4\na1~~b1\na2~~b2\na3~~b3\na4~~b4", d, meanstructure = TRUE)
  expect_equal(it$chisq[1], unname(lavaan::fitMeasures(ref, "chisq")), tolerance = 1e-4)
  expect_equal(it$df, c(15, 18, 21))
  mm <- fa_tab2(r, "Medias y varianzas latentes")
  expect_equal(nrow(mm), 1)
  expect_lt(abs(mm$mean - .3), .2)
})

test_that("invarianza con \u00edtems ordinales: paso de umbrales (Wu y Estabrook)", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("semTools")
  set.seed(4)
  n <- 600
  g <- rep(c("A", "B"), each = n / 2)
  f <- rnorm(n)
  X <- sapply(1:5, function(j) cut(.7 * f + rnorm(n, sd = .7), c(-Inf, -1, 0, 1, Inf), labels = FALSE))
  d <- data.frame(g = factor(g), X); names(d) <- c("g", paste0("o", 1:5))
  for (v in paste0("o", 1:5)) d[[v]] <- factor(d[[v]], ordered = TRUE)
  ds <- comet_dataset(d, "ord")
  r <- run_analysis("factor", ds, list(items = paste0("o", 1:5), model = "cfa", factors = list(list(name = "F", items = paste0("o", 1:5))),
                                       inv_type = "groups", inv_group = "g"))
  it <- fa_tab2(r, "Invarianza de medida entre grupos")
  expect_equal(it$step[2], "Umbrales")
  expect_true(all(diff(it$df) > 0))
})
