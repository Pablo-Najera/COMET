# Índices del Análisis factorial -------------------------------------------------------------
#
# Funciones sobre matrices (cargas estandarizadas L, correlaciones entre
# factores Phi, matriz de covarianzas de los errores Theta), independientes de
# lavaan para poder comprobarlas por separado.
#
# Referencias:
# - FDI² (cuadrado del índice de determinación): diag(Φ Λ' Σ⁻¹ Λ Φ), con la
#   matriz implicada Σ = Λ Φ Λ' + Θ (Grice, 2001; Beauducel, 2011). Es la
#   fiabilidad de las puntuaciones factoriales por regresión (Ferrando y
#   Lorenzo-Seva, 2018) y, en el modelo lineal, coincide con ORION.
# - SR (sensitivity ratio) = sqrt(ρ / (1 − ρ)); EPTD (porcentaje esperado de
#   diferencias verdaderas) = 100 [1/2 + arcsen(sqrt(ρ)) / π], con ρ = FDI²
#   (Ferrando y Lorenzo-Seva, 2018).
# - H (Hancock y Mueller, 2001): Σ(λ²/(1−λ²)) / (1 + Σ(λ²/(1−λ²))) con las
#   cargas del factor.
# - ω de cada factor (McDonald, 1999): (Σλ)² ψ / ((Σλ)² ψ + Σθ), con la
#   solución sin estandarizar (puntuación suma de los ítems) y las
#   covarianzas entre errores de sus ítems (como semTools::compRelSEM con
#   obs.var = FALSE); ω de la puntuación total: 1'ΛΦΛ'1 / 1'Σ1.
# - Índice de simplicidad de Bentler (1977): |M| / |diag(M)|, M = (Λ²)'(Λ²).
# - Haberman (2008): una subpuntuación aporta valor si su PRMSE (fiabilidad,
#   α) es mayor que la PRMSE de la puntuación total como predictora de la
#   subpuntuación verdadera.
# - KMO y Bartlett: psych::KMO y psych::cortest.bartlett.

fdi2 <- function(L, Phi, Theta) {
  Sigma <- L %*% Phi %*% t(L) + Theta
  d <- diag(Phi %*% t(L) %*% solve(Sigma) %*% L %*% Phi, names = FALSE)
  pmin(pmax(d, 0), 1)
}

score_sr <- function(rho) sqrt(rho / (1 - rho))
score_eptd <- function(rho) 100 * (.5 + asin(sqrt(rho)) / pi)

hancock_h <- function(l) {
  l <- l[abs(l) < 1]
  a <- sum(l^2 / (1 - l^2))
  a / (1 + a)
}

omega_factor <- function(l, Theta_sub, psi = 1) (sum(l))^2 * psi / ((sum(l))^2 * psi + sum(Theta_sub))

omega_total <- function(L, Phi, Theta) {
  one <- rep(1, nrow(L))
  num <- drop(t(one) %*% L %*% Phi %*% t(L) %*% one)
  num / (num + drop(t(one) %*% Theta %*% one))
}

bentler_simplicity <- function(L) {
  M <- crossprod(L^2)
  det(M) / prod(diag(M))
}

# Haberman (2008) con las puntuaciones observadas (sumas) de cada subescala.
haberman <- function(X, groups) {
  S <- vapply(groups, function(g) rowSums(X[, g, drop = FALSE]), numeric(nrow(X)))
  if (is.null(dim(S))) S <- matrix(S, nrow = nrow(X))
  C <- stats::cov(S)
  vX <- sum(C)
  out <- lapply(seq_along(groups), function(s) {
    rel <- rel_alpha(stats::cov(X[, groups[[s]], drop = FALSE]))
    vt <- rel * C[s, s]
    cov_tx <- vt + sum(C[s, -s])
    prmse_x <- cov_tx^2 / (vt * vX)
    data.frame(prmse_s = rel, prmse_x = prmse_x, var = rel / prmse_x)
  })
  do.call(rbind, out)
}
