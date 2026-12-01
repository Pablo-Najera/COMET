# Análisis factorial regularizado (entre el AFE y el AFC) -----------------------------------
#
# Modelo de factores con las cargas principales libres (las de cada ítem en
# su factor) y las cargas cruzadas penalizadas con el lazo o MCP (Jacobucci et
# al., 2016; Huang et al., 2017; Scharf y Nestler, 2019). Con un lambda
# grande, todas las cargas cruzadas valen 0 (el AFC); con lambda pequeño, el
# modelo se acerca al AFE. Se estima sobre la matriz de correlaciones con la
# función de ajuste de máxima verosimilitud:
#
#   F(theta) = log|Sigma| + tr(R Sigma^-1) - log|R| - p + sum P_lambda(|lambda_cruzada|)
#
# con un algoritmo de tipo Newton: en cada iteración se resuelve por descenso
# por coordenadas (en C, src/penalized.c) la aproximación cuadrática con la
# información de Fisher y se avanza con búsqueda lineal (Tseng y Yun, 2009),
# como lslx (Huang, 2020). La trayectoria se recorre de lambda máximo (el
# AFC) a mínimo con arranques en caliente.

# Parámetros: cargas (p x k, por columnas), correlaciones entre factores
# (triángulo inferior), varianzas de error y covarianzas entre errores.
reg_layout <- function(p, k, groups, errors) {
  main <- matrix(FALSE, p, k)
  for (f in seq_len(k)) main[groups[[f]], f] <- TRUE
  nl <- p * k; nphi <- k * (k - 1) / 2; ne <- nrow(errors)
  type <- c(rep("lambda", nl), rep("phi", nphi), rep("theta", p), rep("err", ne))
  pen <- c(!as.vector(main), rep(FALSE, nphi + p + ne))
  lb <- c(rep(-Inf, nl + nphi), rep(1e-3, p), rep(-Inf, ne))
  list(p = p, k = k, main = main, errors = errors, type = type, pen = pen, lb = lb,
       phi_idx = if (k > 1) which(lower.tri(diag(k)), arr.ind = TRUE) else matrix(integer(0), 0, 2))
}

reg_unpack <- function(x, lay) {
  p <- lay$p; k <- lay$k
  L <- matrix(x[seq_len(p * k)], p, k)
  Phi <- diag(k)
  if (k > 1) {
    ph <- x[p * k + seq_len(nrow(lay$phi_idx))]
    Phi[lay$phi_idx] <- ph
    Phi[lay$phi_idx[, 2:1, drop = FALSE]] <- ph
  }
  off <- p * k + nrow(lay$phi_idx)
  Theta <- diag(x[off + seq_len(p)], p)
  if (nrow(lay$errors)) {
    e <- x[off + p + seq_len(nrow(lay$errors))]
    Theta[lay$errors] <- e
    Theta[lay$errors[, 2:1, drop = FALSE]] <- e
  }
  list(L = L, Phi = Phi, Theta = Theta, Sigma = L %*% Phi %*% t(L) + Theta)
}

reg_pack <- function(L, Phi, Theta, lay) {
  c(as.vector(L), if (lay$k > 1) Phi[lay$phi_idx], diag(Theta), if (nrow(lay$errors)) Theta[lay$errors])
}

# Derivadas de Sigma respecto de cada parámetro, como columnas de vec().
reg_dsigma <- function(m, lay) {
  p <- lay$p; k <- lay$k
  LP <- m$L %*% m$Phi
  q <- length(lay$type)
  D <- matrix(0, p * p, q)
  col <- 0
  for (f in seq_len(k)) for (j in seq_len(p)) {
    col <- col + 1
    Dj <- matrix(0, p, p)
    Dj[j, ] <- LP[, f]; Dj[, j] <- Dj[, j] + LP[, f]
    D[, col] <- Dj
  }
  if (k > 1) for (r in seq_len(nrow(lay$phi_idx))) {
    col <- col + 1
    a <- lay$phi_idx[r, 1]; b <- lay$phi_idx[r, 2]
    D[, col] <- m$L[, a] %o% m$L[, b] + m$L[, b] %o% m$L[, a]
  }
  for (j in seq_len(p)) { col <- col + 1; D[(j - 1) * p + j, col] <- 1 }
  for (r in seq_len(nrow(lay$errors))) {
    col <- col + 1
    a <- lay$errors[r, 1]; b <- lay$errors[r, 2]
    D[(b - 1) * p + a, col] <- 1; D[(a - 1) * p + b, col] <- 1
  }
  D
}

reg_penalty <- function(x, pen, lambda, gamma, type) {
  a <- abs(x[pen])
  if (type == "lasso") return(lambda * sum(a))
  sum(ifelse(a <= gamma * lambda, lambda * a - a^2 / (2 * gamma), gamma * lambda^2 / 2))
}

# Función de ajuste ML (sin penalizar); Inf si Sigma o Phi no son definidas positivas.
reg_fml <- function(m, R, logdetR) {
  ch <- tryCatch(chol(m$Sigma), error = function(e) NULL)
  if (is.null(ch) || (ncol(m$Phi) > 1 && is.null(tryCatch(chol(m$Phi), error = function(e) NULL)))) return(Inf)
  Si <- chol2inv(ch)
  2 * sum(log(diag(ch))) + sum(R * Si) - logdetR - nrow(R)
}

# Estimación para un lambda, desde x.
reg_fit_one <- function(x, R, lay, lambda, gamma = 3, type = "lasso", maxit = 300, tol = 1e-7) {
  logdetR <- as.numeric(determinant(R)$modulus)
  pen_i <- as.integer(lay$pen); ptype <- if (type == "lasso") 1L else 2L
  obj <- function(x) { m <- reg_unpack(x, lay); reg_fml(m, R, logdetR) + reg_penalty(x, lay$pen, lambda, gamma, type) }
  f0 <- obj(x)
  converged <- FALSE
  for (it in seq_len(maxit)) {
    m <- reg_unpack(x, lay)
    Si <- solve(m$Sigma)
    G <- Si - Si %*% R %*% Si
    D <- reg_dsigma(m, lay)
    g <- as.vector(crossprod(D, as.vector(G)))
    p <- lay$p
    q <- length(x)
    AD <- Si %*% matrix(D, p, p * q)
    ADt <- aperm(array(AD, c(p, p, q)), c(2, 1, 3))
    M <- Si %*% matrix(ADt, p, p * q)
    H <- crossprod(D, matrix(M, p * p, q))
    H <- (H + t(H)) / 2
    diag(H) <- diag(H) + 1e-8
    xn <- .Call(comet_cd_quad, H, g, x, x, pen_i, as.double(lambda), as.double(gamma), ptype,
                as.double(lay$lb), 500L, 1e-10)
    d <- xn - x
    delta <- sum(g * d) + reg_penalty(xn, lay$pen, lambda, gamma, type) - reg_penalty(x, lay$pen, lambda, gamma, type)
    t <- 1; f1 <- Inf
    for (ls in 1:30) {
      xt <- x + t * d
      xt[lay$pen & abs(xt) < 1e-12] <- 0
      f1 <- obj(xt)
      if (is.finite(f1) && f1 <= f0 + 1e-4 * t * min(delta, 0)) break
      t <- t / 2
    }
    if (!is.finite(f1)) break
    step <- max(abs(xt - x))
    x <- xt
    change <- f0 - f1
    f0 <- f1
    if (step < tol || abs(change) < 1e-12) { converged <- TRUE; break }
  }
  list(x = x, objective = f0, converged = converged, iterations = it)
}

# Factores con las cargas principales positivas en conjunto.
reg_flip <- function(x, lay) {
  m <- reg_unpack(x, lay)
  s <- ifelse(colSums(m$L * lay$main) < 0, -1, 1)
  if (all(s == 1)) return(x)
  reg_pack(sweep(m$L, 2, s, "*"), m$Phi * outer(s, s), m$Theta, lay)
}

#' Trayectoria del análisis factorial regularizado
#'
#' @param R Matriz de correlaciones.
#' @param n Tamaño de la muestra.
#' @param groups Lista con los ítems (índices) de cada factor: sus cargas no
#'   se penalizan; el resto (cargas cruzadas), sí.
#' @param errors Matriz de dos columnas con las parejas de ítems con
#'   covarianza entre errores.
#' @param penalty "lasso" o "mcp".
#' @param gamma Parámetro de MCP.
#' @param n_lambda Número de valores de lambda.
#' @param ratio Lambda mínimo como proporción del máximo.
#' @param progress Función opcional de avance.
#' @return Lista con `lambda` y, para cada valor, la solución y el ajuste.
#' @keywords internal
#' @noRd
reg_path <- function(R, n, groups, errors = matrix(integer(0), 0, 2), penalty = "lasso", gamma = 3,
                     n_lambda = 50, ratio = .01, progress = NULL) {
  p <- ncol(R); k <- length(groups)
  lay <- reg_layout(p, k, groups, errors)
  L0 <- matrix(0, p, k); L0[lay$main] <- .6
  Th0 <- diag(pmax(1 - rowSums(L0^2) * 1, .2), p)
  x <- reg_pack(L0, diag(k), Th0, lay)
  # AFC: todas las cargas cruzadas en 0.
  cfa <- reg_fit_one(x, R, lay, lambda = 1e6, gamma = gamma, type = penalty)
  x <- reg_flip(cfa$x, lay)
  m <- reg_unpack(x, lay)
  Si <- solve(m$Sigma)
  g <- as.vector(crossprod(reg_dsigma(m, lay), as.vector(Si - Si %*% R %*% Si)))
  lmax <- max(abs(g[lay$pen]), 1e-6) * 1.0001
  lambdas <- lmax * exp(seq(0, log(ratio), length.out = n_lambda))
  logdetR <- as.numeric(determinant(R)$modulus)
  moments <- p * (p + 1) / 2
  sols <- vector("list", n_lambda)
  for (i in seq_along(lambdas)) {
    if (!is.null(progress)) progress(i, n_lambda)
    fit <- reg_fit_one(x, R, lay, lambdas[i], gamma = gamma, type = penalty)
    x <- reg_flip(fit$x, lay)
    m <- reg_unpack(x, lay)
    fml <- reg_fml(m, R, logdetR)
    npar <- sum(x[lay$pen] != 0) + sum(!lay$pen)
    chisq <- n * fml
    sols[[i]] <- list(x = x, L = m$L, Phi = m$Phi, Theta = m$Theta, Sigma = m$Sigma, fml = fml, chisq = chisq,
                      npar = npar, df = moments - npar, n_cross = sum(x[lay$pen] != 0),
                      aic = chisq + 2 * npar, bic = chisq + log(n) * npar, converged = fit$converged)
  }
  list(lambda = lambdas, solutions = sols, layout = lay, n = n, R = R)
}

# Índices de ajuste de una solución (como lavaan con ML; N en el denominador).
reg_fit_indices <- function(sol, R, n) {
  p <- ncol(R)
  chisq <- sol$chisq; df <- sol$df
  chi0 <- -n * as.numeric(determinant(R)$modulus); df0 <- p * (p - 1) / 2
  pv <- if (df > 0) stats::pchisq(chisq, df, lower.tail = FALSE) else NA
  cfi <- 1 - max(chisq - df, 0) / max(chisq - df, chi0 - df0, 0)
  tli <- if (df > 0) ((chi0 / df0) - (chisq / df)) / ((chi0 / df0) - 1) else NA
  rmsea <- if (df > 0) sqrt(max(chisq - df, 0) / (df * n)) else NA
  ci <- c(NA, NA)
  if (df > 0) {
    ncp_at <- function(prob) {
      f <- function(l) stats::pchisq(chisq, df, ncp = l) - prob
      if (f(0) < 0) return(0)
      hi <- max(chisq * 2, 10)
      while (f(hi) > 0) hi <- hi * 2
      stats::uniroot(f, c(0, hi), tol = 1e-8)$root
    }
    ci <- sqrt(c(ncp_at(.95), ncp_at(.05)) / (df * n))
  }
  Rimp <- stats::cov2cor(sol$Sigma)
  res <- (R - Rimp)[lower.tri(R, diag = TRUE)]
  srmr <- sqrt(mean(res^2))
  list(chisq = chisq, df = df, pvalue = pv, cfi = cfi, tli = tli, rmsea = rmsea, rmsea_lo = ci[1], rmsea_hi = ci[2],
       srmr = srmr, aic = sol$aic, bic = sol$bic)
}

# Solución estandarizada (las correlaciones implicadas en la diagonal valen 1).
reg_standardize <- function(sol) {
  d <- sqrt(diag(sol$Sigma))
  list(L = sol$L / d, Phi = sol$Phi, Theta = sol$Theta / outer(d, d))
}
