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

reg_penalty <- function(x, pen, lambda, gamma, type, ridge = 0) {
  a <- abs(x[pen])
  if (type == "lasso") return(lambda * sum(a) + ridge / 2 * sum(a^2))
  sum(ifelse(a <= gamma * lambda, lambda * a - a^2 / (2 * gamma), gamma * lambda^2 / 2))
}

# Función de ajuste: máxima verosimilitud o mínimos cuadrados (ULS, DWLS) sobre
# los elementos de la matriz de correlaciones (con la diagonal o, con ítems
# ordinales, sin ella), con pesos w.
reg_make_loss <- function(R, type = "ML", w = NULL, diag = TRUE) {
  p <- ncol(R)
  if (type == "ML")
    return(list(type = "ML", R = R, p = p, diag = TRUE, logdetR = as.numeric(determinant(R)$modulus),
                idx = which(lower.tri(R, diag = TRUE))))
  idx <- which(lower.tri(R, diag = diag))
  if (is.null(w)) w <- rep(1, length(idx))
  list(type = "LS", R = R, p = p, diag = diag, idx = idx, w = w, s = R[idx])
}

pd_ok <- function(M) ncol(M) < 2 || !is.null(tryCatch(chol(M), error = function(e) NULL))

# Función de ajuste (sin penalizar); Inf si no es admisible.
reg_loss_value <- function(m, loss) {
  if (!pd_ok(m$Phi)) return(Inf)
  if (loss$type == "ML") return(reg_fml(m, loss$R, loss$logdetR))
  e <- loss$s - m$Sigma[loss$idx]
  sum(loss$w * e^2) / 2
}

# Estadístico de contraste: N veces la función de ajuste ML, o N veces la suma
# ponderada de los residuos al cuadrado (como lavaan con ULS y DWLS).
# Como lavaan: N con ML; N - 1 con ULS y DWLS.
reg_stat <- function(value, loss, n) if (loss$type == "ML") n * value else 2 * (n - 1) * value

# Gradiente y matriz de información (Fisher con ML; Gauss-Newton con mínimos
# cuadrados).
reg_loss_gh <- function(m, loss, lay) {
  D <- reg_dsigma(m, lay)
  p <- lay$p; q <- ncol(D)
  if (loss$type == "ML") {
    Si <- solve(m$Sigma)
    G <- Si - Si %*% loss$R %*% Si
    g <- as.vector(crossprod(D, as.vector(G)))
    AD <- Si %*% matrix(D, p, p * q)
    ADt <- aperm(array(AD, c(p, p, q)), c(2, 1, 3))
    M <- Si %*% matrix(ADt, p, p * q)
    H <- crossprod(D, matrix(M, p * p, q))
  } else {
    Dv <- D[loss$idx, , drop = FALSE]
    e <- loss$s - m$Sigma[loss$idx]
    g <- -as.vector(crossprod(Dv, loss$w * e))
    H <- crossprod(Dv, loss$w * Dv)
  }
  H <- (H + t(H)) / 2
  diag(H) <- diag(H) + 1e-8
  list(g = g, H = H)
}

# Función de ajuste ML (sin penalizar); Inf si Sigma o Phi no son definidas positivas.
reg_fml <- function(m, R, logdetR) {
  ch <- tryCatch(chol(m$Sigma), error = function(e) NULL)
  if (is.null(ch) || (ncol(m$Phi) > 1 && is.null(tryCatch(chol(m$Phi), error = function(e) NULL)))) return(Inf)
  Si <- chol2inv(ch)
  2 * sum(log(diag(ch))) + sum(R * Si) - logdetR - nrow(R)
}

# Estimación para un lambda (lazo o MCP; con ridge > 0, red elástica), desde x.
reg_fit_one <- function(x, loss, lay, lambda, gamma = 3, type = "lasso", ridge = 0, maxit = 300, tol = 1e-7) {
  if (is.matrix(loss)) loss <- reg_make_loss(loss)
  pen_i <- as.integer(lay$pen); ptype <- if (type == "lasso") 1L else 2L
  obj <- function(x) reg_loss_value(reg_unpack(x, lay), loss) + reg_penalty(x, lay$pen, lambda, gamma, type, ridge)
  f0 <- obj(x)
  converged <- FALSE
  for (it in seq_len(maxit)) {
    m <- reg_unpack(x, lay)
    gh <- reg_loss_gh(m, loss, lay)
    xn <- .Call(comet_cd_quad, gh$H, gh$g, x, x, pen_i, as.double(lambda), as.double(gamma), ptype,
                as.double(lay$lb), 500L, 1e-10, as.double(ridge))
    d <- xn - x
    delta <- sum(gh$g * d) + reg_penalty(xn, lay$pen, lambda, gamma, type, ridge) - reg_penalty(x, lay$pen, lambda, gamma, type, ridge)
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

# Solución de una x: con ítems ordinales (sin la diagonal en la función de
# ajuste), las varianzas de error son 1 - h^2.
reg_solution <- function(x, loss, lay, n, npar = NULL, converged = TRUE) {
  m <- reg_unpack(x, lay)
  if (!loss$diag) {
    diag(m$Theta) <- 1 - rowSums((m$L %*% m$Phi) * m$L)
    m$Sigma <- m$L %*% m$Phi %*% t(m$L) + m$Theta
  }
  val <- reg_loss_value(m, loss)
  if (is.null(npar)) npar <- sum(x[lay$pen] != 0) + sum(!lay$pen) - if (loss$diag) 0 else lay$p
  moments <- if (loss$diag) lay$p * (lay$p + 1) / 2 else lay$p * (lay$p - 1) / 2
  chisq <- reg_stat(val, loss, n)
  list(x = x, L = m$L, Phi = m$Phi, Theta = m$Theta, Sigma = m$Sigma, fit_value = val, chisq = chisq,
       npar = npar, df = moments - npar, n_cross = sum(m$L[!lay$main] != 0),
       aic = chisq + 2 * npar, bic = chisq + log(n) * npar, converged = converged)
}

# Extremo de la menor penalización como AFE con rotación target parcialmente
# especificada (Browne, 2001) hacia el modelo: cargas cruzadas con objetivo 0
# y principales libres. Se estima el AFE (lambda = 0, desde la solución con
# menos penalización) y se rota con GPArotation desde esa solución.
reg_target_solution <- function(x, loss, lay, n) {
  fit <- reg_fit_one(x, loss, lay, lambda = 0)
  m <- reg_unpack(fit$x, lay)
  k <- lay$k
  U <- chol(m$Phi)
  A <- m$L %*% t(U)
  W <- 1 * !lay$main
  rot <- tryCatch(GPArotation::GPFoblq(A, Tmat = U, method = "pst", methodArgs = list(W = W, Target = matrix(0, lay$p, k)),
                                       maxit = 10000, eps = 1e-8),
                  error = function(e) NULL)
  if (is.null(rot)) return(NULL)
  L <- unclass(rot$loadings); Phi <- rot$Phi
  xx <- reg_flip(reg_pack(L, Phi, m$Theta, lay), lay)
  npar <- lay$p * k + k * (k - 1) / 2 - k * (k - 1) + nrow(lay$errors) + if (loss$diag) lay$p else 0
  sol <- reg_solution(xx, loss, lay, n, npar = npar, converged = fit$converged)
  sol$target <- TRUE
  sol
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
#' @param loss Función de ajuste ([reg_make_loss()]); por defecto, ML sobre R.
#' @param smooth Transición suave (solo con el lazo): red elástica con
#'   alfa = posición / 100, del lazo (en el AFC) a la penalización cuadrática
#'   (en el extremo del AFE), cuyo criterio de rotación es el de la target.
#' @param min_target El extremo de menor penalización como AFE con rotación
#'   target parcialmente especificada.
#' @return Lista con `lambda`, `alpha` y, para cada valor, la solución y el
#'   ajuste.
#' @keywords internal
#' @noRd
reg_path <- function(R, n, groups, errors = matrix(integer(0), 0, 2), penalty = "lasso", gamma = 3,
                     n_lambda = 50, ratio = .01, progress = NULL, loss = NULL, smooth = FALSE, min_target = FALSE) {
  if (is.null(loss)) loss <- reg_make_loss(R)
  p <- ncol(R); k <- length(groups)
  lay <- reg_layout(p, k, groups, errors)
  L0 <- matrix(0, p, k); L0[lay$main] <- .6
  Th0 <- diag(pmax(1 - rowSums(L0^2) * 1, .2), p)
  x <- reg_pack(L0, diag(k), Th0, lay)
  # AFC: todas las cargas cruzadas en 0.
  cfa <- reg_fit_one(x, loss, lay, lambda = 1e6, gamma = gamma, type = penalty)
  x <- reg_flip(cfa$x, lay)
  g <- reg_loss_gh(reg_unpack(x, lay), loss, lay)$g
  lmax <- max(abs(g[lay$pen]), 1e-6) * 1.0001
  lambdas <- lmax * exp(seq(0, log(ratio), length.out = n_lambda))
  alpha <- if (smooth && penalty == "lasso") seq(1, 0, length.out = n_lambda) else rep(1, n_lambda)
  sols <- vector("list", n_lambda)
  for (i in seq_along(lambdas)) {
    if (!is.null(progress)) progress(i, n_lambda)
    fit <- reg_fit_one(x, loss, lay, lambdas[i] * alpha[i], gamma = gamma, type = penalty, ridge = lambdas[i] * (1 - alpha[i]))
    x <- reg_flip(fit$x, lay)
    sols[[i]] <- reg_solution(x, loss, lay, n, converged = fit$converged)
  }
  if (min_target && k > 1) {
    ts <- reg_target_solution(x, loss, lay, n)
    if (!is.null(ts)) sols[[n_lambda]] <- ts
  }
  list(lambda = lambdas, alpha = alpha, solutions = sols, layout = lay, n = n, R = R, loss = loss)
}

# Índices de ajuste de una solución (como lavaan; N en el denominador). Con
# `robust` (lista con Gamma y el tipo de corrección), también los escalados.
reg_fit_indices <- function(sol, R, n, loss = NULL, robust = NULL, lay = NULL) {
  if (is.null(loss)) loss <- reg_make_loss(R)
  p <- ncol(R)
  chisq <- sol$chisq; df <- sol$df
  df0 <- p * (p - 1) / 2
  off <- which(lower.tri(R))
  chi0 <- if (loss$type == "ML") -n * as.numeric(determinant(R)$modulus)
          else reg_stat(sum((loss$w * loss$s^2)[match(off, loss$idx)], na.rm = TRUE) / 2, loss, n)
  # Con ULS y DWLS sobre datos cuantitativos y sin corrección robusta, el
  # estadístico de los residuos de Browne con teoría normal (como lavaan).
  browne <- loss$type == "LS" && loss$diag && is.null(robust) && !is.null(lay)
  if (browne) {
    b <- reg_browne(sol, R, n, lay)
    chisq <- b$T; chi0 <- b$T0
  }
  # RMSEA: N con ML; N - 1 con ULS y DWLS (como lavaan).
  n_rmsea <- if (loss$type == "ML") n else n - 1
  idx <- function(T, T0, d, d0) {
    pv <- if (d > 0) stats::pchisq(T, d, lower.tail = FALSE) else NA
    cfi <- 1 - max(T - d, 0) / max(T - d, T0 - d0, 0)
    tli <- if (d > 0) ((T0 / d0) - (T / d)) / ((T0 / d0) - 1) else NA
    rmsea <- if (d > 0) sqrt(max(T - d, 0) / (d * n_rmsea)) else NA
    ci <- c(NA, NA)
    if (d > 0) {
      ncp_at <- function(prob) {
        f <- function(l) stats::pchisq(T, d, ncp = l) - prob
        if (f(0) < 0) return(0)
        hi <- max(T * 2, 10)
        while (f(hi) > 0) hi <- hi * 2
        stats::uniroot(f, c(0, hi), tol = 1e-8)$root
      }
      ci <- sqrt(c(ncp_at(.95), ncp_at(.05)) / (d * n_rmsea))
    }
    list(chisq = T, pvalue = pv, cfi = cfi, tli = tli, rmsea = rmsea, rmsea_lo = ci[1], rmsea_hi = ci[2])
  }
  out <- idx(chisq, chi0, df, df0)
  Rimp <- stats::cov2cor(sol$Sigma)
  res <- (R - Rimp)[lower.tri(R, diag = loss$diag)]
  out$srmr <- sqrt(mean(res^2))
  out$df <- df; out$aic <- sol$aic; out$bic <- sol$bic; out$chisq0 <- chi0; out$browne <- browne
  if (!is.null(robust) && !is.null(lay) && df > 0) {
    sc <- reg_scaling(sol, loss, lay, robust)
    if (!is.null(sc)) {
      Ts <- sc$apply(chisq, sc$model); T0s <- sc$apply(chi0, sc$base)
      r <- idx(Ts, T0s, df, df0)
      names(r) <- paste0(names(r), ".scaled")
      out <- c(out, r, list(scaling = sc$model))
    }
  }
  out
}

# Corrección robusta del estadístico (Satorra y Bentler, 1994; escalado y
# desplazado de Asparouhov y Muthén, 2010) con la matriz de covarianzas
# asintótica Gamma de los estadísticos muestrales (N x ACOV):
#   U = W - W D (D' W D)^-1 D' W; c = tr(U Gamma) / gl, o bien
#   a = sqrt(gl / tr((U Gamma)^2)), b = gl - a tr(U Gamma).
# D: derivadas de los estadísticos respecto de los parámetros activos (los
# libres y las cargas cruzadas distintas de 0).
reg_scaling <- function(sol, loss, lay, robust) {
  if (identical(robust$type, "yb")) {
    yb <- reg_yuan_bentler(sol, robust$X, lay)
    return(list(model = c(c = yb$c), base = c(c = yb$c0), apply = function(T, s) T / s[["c"]]))
  }
  Gamma <- robust$Gamma
  stat_idx <- loss$idx
  if (nrow(Gamma) != length(stat_idx)) return(NULL)
  m <- reg_unpack(sol$x, lay)
  m$Sigma <- sol$Sigma; m$Theta <- sol$Theta; m$L <- sol$L; m$Phi <- sol$Phi
  D <- reg_dsigma(m, lay)[stat_idx, , drop = FALSE]
  active <- (!lay$pen | sol$x != 0)
  if (!loss$diag) active[lay$type == "theta"] <- FALSE
  D <- D[, active, drop = FALSE]
  W <- reg_weight(loss, sol$Sigma)
  # Inversa generalizada: con la rotación target del extremo (AFE), k(k - 1)
  # direcciones de los parámetros son redundantes (la rotación).
  Uf <- function(W, D) if (ncol(D)) W - W %*% D %*% MASS::ginv(crossprod(D, W %*% D)) %*% t(D) %*% W else W
  # Modelo nulo: solo las varianzas (con la diagonal).
  D0 <- matrix(0, length(stat_idx), 0)
  if (loss$diag) {
    dpos <- which(stat_idx %in% ((seq_len(lay$p) - 1) * lay$p + seq_len(lay$p)))
    D0 <- diag(length(stat_idx))[, dpos, drop = FALSE]
  }
  W0 <- reg_weight(loss, diag(diag(loss$R)))
  tr_of <- function(U) { UG <- U %*% Gamma; c(sum(diag(UG)), sum(UG * t(UG))) }
  mod <- tr_of(Uf(W, D)); base <- tr_of(Uf(W0, D0))
  df <- sol$df; df0 <- lay$p * (lay$p - 1) / 2
  if (robust$type == "sb") {
    list(model = c(c = mod[1] / df), base = c(c = base[1] / df0), apply = function(T, s) T / s[["c"]])
  } else {
    ab <- function(tr, d) { a <- sqrt(d / tr[2]); c(a = a, b = d - a * tr[1]) }
    list(model = ab(mod, df), base = ab(base, df0), apply = function(T, s) s[["a"]] * T + s[["b"]])
  }
}

# Estadístico de los residuos de Browne (1984) con teoría normal, con la
# matriz de pesos en la muestra: T = (N - 1) e' U e (como lavaan), U = W - W D (D' W D)^- D' W, y
# el del modelo nulo (solo las varianzas).
reg_browne <- function(sol, R, n, lay) {
  ml <- reg_make_loss(R)
  W <- reg_weight(ml, R)
  m <- reg_unpack(sol$x, lay)
  m$L <- sol$L; m$Phi <- sol$Phi; m$Theta <- sol$Theta; m$Sigma <- sol$Sigma
  D <- reg_dsigma(m, lay)[ml$idx, , drop = FALSE]
  D <- D[, !lay$pen | sol$x != 0, drop = FALSE]
  Uf <- function(D) if (ncol(D)) W - W %*% D %*% MASS::ginv(crossprod(D, W %*% D)) %*% t(D) %*% W else W
  e <- (R - sol$Sigma)[ml$idx]
  dpos <- which(ml$idx %in% ((seq_len(lay$p) - 1) * lay$p + seq_len(lay$p)))
  e0 <- R[ml$idx]; e0[dpos] <- 0
  D0 <- diag(length(ml$idx))[, dpos, drop = FALSE]
  list(T = (n - 1) * sum(e * (Uf(D) %*% e)), T0 = (n - 1) * sum(e0 * (Uf(D0) %*% e0)))
}

# Matriz de pesos de la función de ajuste, en los estadísticos usados.
reg_weight <- function(loss, Sigma) {
  if (loss$type == "LS") return(diag(loss$w, length(loss$w)))
  # ML: 1/2 D' (Sigma^-1 x Sigma^-1) D en los elementos de vech(S), con D la
  # matriz de duplicación: para (i, j) y (k, l),
  # [s_ik s_jl + s_il s_jk] multiplicado por 1/2 por cada elemento diagonal.
  p <- loss$p
  Si <- solve(Sigma)
  I <- (loss$idx - 1) %% p + 1; J <- (loss$idx - 1) %/% p + 1
  f <- Si[I, I] * Si[J, J] + Si[I, J] * Si[J, I]
  mm <- ifelse(I == J, .5, 1)
  f * outer(mm, mm)
}

# Solución estandarizada (las correlaciones implicadas en la diagonal valen 1).
reg_standardize <- function(sol) {
  d <- sqrt(diag(sol$Sigma))
  list(L = sol$L / d, Phi = sol$Phi, Theta = sol$Theta / outer(d, d))
}

# Matriz Gamma (N x ACOV) de las covarianzas de los datos tipificados, sin
# suponer normalidad, en el orden de lower.tri(diag = TRUE), como lavaan con
# los datos tipificados: con ML (que reescala la matriz a N), con la DT de N;
# con ULS y DWLS (matriz con N - 1), con la DT de N - 1.
reg_gamma_continuous <- function(X, divisor = c("N", "N-1")) {
  divisor <- match.arg(divisor)
  Z <- scale(as.matrix(X), scale = FALSE)
  Z <- sweep(Z, 2, sqrt(colSums(Z^2) / (nrow(Z) - (divisor == "N-1"))), "/")
  ij <- which(lower.tri(diag(ncol(Z)), diag = TRUE), arr.ind = TRUE)
  Dm <- Z[, ij[, 1], drop = FALSE] * Z[, ij[, 2], drop = FALSE]
  Dc <- sweep(Dm, 2, colMeans(Dm))
  crossprod(Dc) / nrow(Z)
}

# Correlaciones policóricas y su Gamma (N x ACOV), con lavaan, en el orden de
# lower.tri(diag = FALSE).
reg_ordinal_stats <- function(X) {
  d <- as.data.frame(lapply(as.data.frame(X), ordered))
  # Alias sintácticos: los nombres de los ítems pueden llevar espacios o
  # tildes, que la sintaxis de lavaan no admite.
  v <- names(d) <- paste0("v", seq_along(d))
  fit0 <- lav_call("cfa", list(model = paste("f =~", paste(v, collapse = " + ")), data = d, ordered = v, estimator = "WLSMV"))
  R <- unclass(lavaan::lavInspect(fit0, "sampstat")$cov)
  G <- lavaan::lavInspect(fit0, "gamma")
  if (is.list(G)) G <- G[[1]]
  G <- unclass(G)
  ij <- which(lower.tri(R), arr.ind = TRUE)
  nm <- rownames(G)
  pos <- if (!is.null(nm)) {
    a <- match(paste0(v[ij[, 2]], "~~", v[ij[, 1]]), nm)
    b <- match(paste0(v[ij[, 1]], "~~", v[ij[, 2]]), nm)
    ifelse(is.na(a), b, a)
  } else nrow(G) - nrow(ij) + seq_len(nrow(ij))
  if (anyNA(pos)) pos <- nrow(G) - nrow(ij) + seq_len(nrow(ij))
  dimnames(R) <- NULL
  list(R = R, Gamma = G[pos, pos, drop = FALSE])
}

# Corrección de Yuan y Bentler (2000) del estadístico ML, en la versión de
# Mplus que usa lavaan con MLR (datos completos):
#   c = [tr(A1^-1 B1) - tr(A0^-1 B0)] / gl,
# con A la información observada y B la de primer orden (producto de las
# puntuaciones de cada caso) del modelo saturado (1) y del modelo (0),
# medias incluidas. El modelo saturado se evalúa en la matriz muestral (con
# structured = TRUE, en la implicada). Coincide con el escalado de MLR de
# lavaan (validado en la integración continua).
reg_yuan_bentler <- function(sol, X, lay, structured = FALSE) {
  Z <- scale(as.matrix(X), scale = FALSE)
  Z <- sweep(Z, 2, sqrt(colMeans(Z^2)), "/")
  n <- nrow(Z); p <- ncol(Z)
  S <- crossprod(Z) / n
  Sig <- sol$Sigma
  Si <- solve(Sig)
  m <- reg_unpack(sol$x, lay)
  m$L <- sol$L; m$Phi <- sol$Phi; m$Theta <- sol$Theta; m$Sigma <- Sig
  active <- !lay$pen | sol$x != 0
  D <- reg_dsigma(m, lay)[, active, drop = FALSE]
  # Puntuaciones de cada caso respecto de vec(Sigma): 1/2 (S^-1 z z' S^-1 - S^-1).
  case_scores <- function(Pinv) {
    ZP <- Z %*% Pinv
    t(vapply(seq_len(n), function(i) 0.5 * (as.vector(ZP[i, ] %o% ZP[i, ]) - as.vector(Pinv)), numeric(p * p)))
  }
  # Modelo: B0 con las puntuaciones de los parámetros activos; A0, hessiano
  # observado (numérico) de la log-verosimilitud media.
  Gc <- case_scores(Si)
  s0 <- Gc %*% D
  B0 <- crossprod(s0) / n
  ml <- reg_make_loss(S)
  grad <- function(x) { mm <- reg_unpack(x, lay); reg_loss_gh(mm, ml, lay)$g[active] }
  x0 <- sol$x
  idx <- which(active)
  h <- 1e-5
  A0 <- vapply(idx, function(j) { xp <- x0; xm <- x0; xp[j] <- xp[j] + h; xm[j] <- xm[j] - h; (grad(xp) - grad(xm)) / (2 * h) }, numeric(length(idx)))
  A0 <- 0.5 * (A0 + t(A0)) / 2
  tr0 <- sum(diag(MASS::ginv(A0) %*% B0)) + sum(diag(Si %*% S))
  # Saturado: vech(Sigma) libre.
  P1 <- if (structured) Sig else S
  P1i <- solve(P1)
  vidx <- which(lower.tri(diag(p), diag = TRUE))
  I <- (vidx - 1) %% p + 1; J <- (vidx - 1) %/% p + 1
  Dp <- matrix(0, p * p, length(vidx))
  Dp[cbind(vidx, seq_along(vidx))] <- 1
  Dp[cbind((I - 1) * p + J, seq_along(vidx))] <- 1
  s1 <- case_scores(P1i) %*% Dp
  B1 <- crossprod(s1) / n
  A1 <- reg_weight(reg_make_loss(P1), P1)
  tr1 <- sum(diag(solve(A1, B1))) + sum(diag(P1i %*% S))
  # Modelo nulo (solo las varianzas): en su estimación, observada = esperada.
  S0 <- diag(diag(S)); S0i <- solve(S0)
  dpos <- which(I == J)
  s00 <- case_scores(S0i) %*% Dp[, dpos, drop = FALSE]
  B00 <- crossprod(s00) / n
  A00 <- reg_weight(reg_make_loss(S0), S0)[dpos, dpos, drop = FALSE]
  tr00 <- sum(diag(solve(A00, B00))) + sum(diag(S0i %*% S))
  df0 <- p * (p - 1) / 2
  list(c = (tr1 - tr0) / sol$df, c0 = (tr1 - tr00) / df0, tr1 = tr1, tr0 = tr0)
}
