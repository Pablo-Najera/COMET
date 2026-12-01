# Análisis factorial regularizado y ECFA (sin lavaan; con lavaan, en test-factor.R)

reg_sim <- function(n = 500, seed = 1) {
  set.seed(seed)
  L <- matrix(0, 12, 3); L[1:4, 1] <- .7; L[5:8, 2] <- .7; L[9:12, 3] <- .7; L[5, 1] <- .4; L[10, 2] <- .3
  Phi <- matrix(.3, 3, 3); diag(Phi) <- 1
  S <- L %*% Phi %*% t(L); diag(S) <- 1
  X <- as.data.frame(MASS::mvrnorm(n, rep(0, 12), S)); names(X) <- paste0("i", 1:12)
  X
}

test_that("la trayectoria cumple las condiciones de optimalidad (KKT) con el lazo y MCP", {
  X <- reg_sim(); R <- cor(X)
  for (pen in c("lasso", "mcp")) {
    pa <- reg_path(R, nrow(X), list(1:4, 5:8, 9:12), penalty = pen, n_lambda = 20)
    lay <- pa$layout
    for (i in c(5, 12, 20)) {
      x <- pa$solutions[[i]]$x; lam <- pa$lambda[i]
      m <- reg_unpack(x, lay); Si <- solve(m$Sigma)
      g <- as.vector(crossprod(reg_dsigma(m, lay), as.vector(Si - Si %*% R %*% Si)))
      z <- lay$pen & x == 0; nz <- lay$pen & x != 0
      dpen <- if (pen == "lasso") lam * sign(x[nz]) else sign(x[nz]) * pmax(lam - abs(x[nz]) / 3, 0)
      if (any(z)) expect_lte(max(abs(g[z])), lam * (1 + 1e-4))
      if (any(nz)) expect_lt(max(abs(g[nz] + dpen)), 1e-4)
      expect_lt(max(abs(g[!lay$pen])), 1e-4)
    }
    # El primer lambda es el AFC: ninguna carga cruzada.
    expect_equal(pa$solutions[[1]]$n_cross, 0)
  }
})

test_that("el BIC recupera las cargas cruzadas simuladas", {
  X <- reg_sim(n = 1000)
  fac <- list(list(name = "A", items = paste0("i", 1:4)), list(name = "B", items = paste0("i", 5:8)),
              list(name = "C", items = paste0("i", 9:12)))
  r <- run_analysis("factor", X, list(items = names(X), model = "reg", factors = fac))
  lt <- Filter(function(it) identical(it$title, "Cargas factoriales"), r$items)[[1]]
  L <- as.matrix(attr(lt$data, "values")[, 2:4])
  expect_true(L[5, 1] > .25 && L[10, 2] > .1)
  main <- matrix(FALSE, 12, 3); main[1:4, 1] <- main[5:8, 2] <- main[9:12, 3] <- TRUE
  cross <- L[!main]; cross <- cross[-match(c(L[5, 1], L[10, 2]), cross)]
  expect_true(all(abs(cross) < .05))
  # Con la penalización al máximo, el AFC.
  r2 <- run_analysis("factor", X, list(items = names(X), model = "reg", factors = fac, reg_bic = FALSE, reg_position = 100))
  lt2 <- Filter(function(it) identical(it$title, "Cargas factoriales"), r2$items)[[1]]
  expect_true(all(as.matrix(attr(lt2$data, "values")[, 2:4])[!main] == 0))
})

test_that("con poca penalización, el ajuste se acerca al del AFE de máxima verosimilitud", {
  X <- reg_sim(); R <- cor(X); n <- nrow(X)
  pa <- reg_path(R, n, list(1:4, 5:8, 9:12), n_lambda = 40, ratio = .001)
  f <- psych::fa(R, 3, n.obs = n, fm = "ml", rotate = "none")
  expect_equal(pa$solutions[[40]]$fit_value, f$objective, tolerance = 1e-3)
})

test_that("ECFA con la regla de R² (vectores q y PVAF)", {
  L <- matrix(c(.7, .6, .5, .1, .0, .0,
                .0, .1, .4, .6, .7, .6), ncol = 2)
  Phi <- diag(2)
  cands <- ecfa_candidates(L, Phi)
  # Con factores ortogonales, R² = suma de las cargas al cuadrado.
  expect_equal(cands[[3]]$pvaf, c(.25 / .41, 1))
  Q <- ecfa_q_r2(cands, 2, .9)
  expect_equal(Q[3, ], c(TRUE, TRUE))
  expect_equal(Q[2, ], c(TRUE, FALSE))
  expect_equal(ecfa_q_r2(cands, 2, .5)[3, ], c(TRUE, FALSE))
  # Oblicuos: el candidato de un factor es el de mayor coeficiente de estructura.
  Phi2 <- matrix(c(1, .5, .5, 1), 2)
  c2 <- ecfa_candidates(L, Phi2)
  S <- L %*% Phi2
  expect_equal(c2[[4]]$factors[[1]], which.max(S[4, ]^2))
  expect_equal(c2[[4]]$pvaf[2], 1)
  # Significación: cada ítem conserva su carga mayor.
  P <- matrix(.5, 6, 2)
  expect_equal(rowSums(ecfa_q_sig(L, P, .05)), rep(1, 6))
  P[3, 2] <- .001
  expect_equal(ecfa_q_sig(L, P, .05)[3, ], c(TRUE, TRUE))
  expect_equal(ecfa_q_sig(L, P, .05, bonferroni = TRUE)[3, ], c(TRUE, TRUE))
  P[3, 2] <- .01
  expect_equal(ecfa_q_sig(L, P, .05, bonferroni = TRUE)[3, ], c(TRUE, FALSE))
})

test_that("transici\u00f3n suave (red el\u00e1stica): condiciones de optimalidad y menos ceros cerca del AFE", {
  X <- reg_sim(); R <- cor(X)
  pa <- reg_path(R, nrow(X), list(1:4, 5:8, 9:12), n_lambda = 20, smooth = TRUE)
  lay <- pa$layout
  expect_equal(pa$alpha[c(1, 20)], c(1, 0))
  for (i in c(5, 12, 19)) {
    x <- pa$solutions[[i]]$x; l1 <- pa$lambda[i] * pa$alpha[i]; l2 <- pa$lambda[i] * (1 - pa$alpha[i])
    m <- reg_unpack(x, lay)
    g <- reg_loss_gh(m, pa$loss, lay)$g
    z <- lay$pen & x == 0; nz <- lay$pen & x != 0
    if (any(z)) expect_lte(max(abs(g[z])), l1 * (1 + 1e-4) + 1e-8)
    if (any(nz)) expect_lt(max(abs(g[nz] + l1 * sign(x[nz]) + l2 * x[nz])), 1e-4)
  }
  expect_equal(pa$solutions[[20]]$n_cross, sum(!lay$main))
  expect_equal(pa$solutions[[1]]$n_cross, 0)
})

test_that("ULS: condiciones de optimalidad y AFC en el extremo", {
  X <- reg_sim(); R <- cor(X)
  lu <- reg_make_loss(R, "LS")
  pa <- reg_path(R, nrow(X), list(1:4, 5:8, 9:12), n_lambda = 15, loss = lu)
  expect_equal(pa$solutions[[1]]$n_cross, 0)
  lay <- pa$layout
  x <- pa$solutions[[8]]$x; lam <- pa$lambda[8]
  g <- reg_loss_gh(reg_unpack(x, lay), lu, lay)$g
  nz <- lay$pen & x != 0
  if (any(nz)) expect_lt(max(abs(g[nz] + lam * sign(x[nz]))), 1e-4)
  expect_lt(max(abs(g[!lay$pen])), 1e-4)
})
