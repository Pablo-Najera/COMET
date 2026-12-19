# Motor del MANOVA ---------------------------------------------------------------------
#
# Sobre el mismo modelo lineal multivariante del ANOVA (anova_engine.R).
#
# - Varias VD sin factores intra: Y (n x p) y una matriz H por término.
# - Doblemente multivariado (varias VD medidas en las mismas celdas intra):
#   las columnas van por VD (todas las celdas de la primera VD, luego las de
#   la segunda...). Los efectos entre-sujetos usan la media de las celdas de
#   cada VD; cada término intra W, los contrastes C_W de cada VD (I_p ⊗ C_W),
#   como el MANOVA de medidas repetidas de SPSS.
# - Pruebas de Pillai, Wilks (F de Rao), Hotelling-Lawley y Roy con las
#   aproximaciones F de stats::summary.manova.
# - Comparaciones multivariadas por parejas: T² de Hotelling sobre las medias
#   marginales estimadas de las VD (F exacta con gl p y gl_e - p + 1).
# - Análisis discriminante descriptivo de un efecto: autovalores de E⁻¹H,
#   correlaciones canónicas, reducción de dimensiones (Bartlett),
#   coeficientes estandarizados, de estructura y centroides.

# Pruebas multivariadas ------------------------------------------------------------------

manova_tests <- function(H, E, df_h, df_e) {
  eig <- Re(eigen(solve(E, H), only.values = TRUE)$values)
  eig <- pmax(eig, 0)
  p <- length(eig); q <- df_h
  s <- min(p, q); n <- 0.5 * (df_e - p - 1); m <- 0.5 * (abs(p - q) - 1)
  # Pillai
  V <- sum(eig / (1 + eig))
  t1 <- 2 * m + s + 1; t2 <- 2 * n + s + 1
  pillai <- c(V, (t2 / t1 * V) / (s - V), s * t1, s * t2)
  # Wilks (F de Rao)
  L <- prod(1 / (1 + eig))
  w1 <- df_e - 0.5 * (p - q + 1); w2 <- (p * q - 2) / 4; w3 <- p^2 + q^2 - 5
  w3 <- if (w3 > 0) sqrt(((p * q)^2 - 4) / w3) else 1
  wilks <- c(L, ((L^(-1 / w3) - 1) * (w1 * w3 - 2 * w2)) / p / q, p * q, w1 * w3 - 2 * w2)
  # Hotelling-Lawley
  U <- sum(eig)
  hotelling <- c(U, (2 * (s * n + 1) * U) / s / s / t1, s * t1, 2 * (s * n + 1))
  # Roy (límite superior)
  th <- max(eig); r1 <- max(p, q); r2 <- df_e - r1 + q
  roy <- c(th, (r2 * th) / r1, r1, r2)
  out <- as.data.frame(rbind(pillai, wilks, hotelling, roy))
  names(out) <- c("value", "F", "df1", "df2")
  out$test <- rownames(out)
  out$p <- stats::pf(out$F, out$df1, out$df2, lower.tail = FALSE)
  rownames(out) <- NULL
  attr(out, "eigen") <- eig
  out
}

# Tamaños del efecto multivariados a partir de la F aproximada de cada
# prueba (como effectsize::F_to_eta2 y F_to_omega2): η²p coincide con V/s
# (Pillai), 1 - Λ^(1/t) (Wilks), etc.
manova_effect <- function(F, df1, df2) {
  list(eta2p = F * df1 / (F * df1 + df2),
       omega2p = pmax(0, df1 * (F - 1) / (F * df1 + df2 + 1)))
}

# Transformaciones de las columnas: entre-sujetos (media de las celdas de
# cada VD) y de cada término intra (contrastes de cada VD).
manova_transforms <- function(p, within) {
  k <- if (length(within)) prod(vapply(within, function(f) length(f$levels), 0)) else 1
  out <- list(list(name = "between", T = kronecker(diag(p), matrix(1 / sqrt(k), k, 1))))
  if (length(within)) {
    wnames <- vapply(within, `[[`, "", "name")
    for (w in all_subsets(length(within)))
      out[[length(out) + 1]] <- list(name = paste(wnames[w], collapse = " \u00d7 "), within = w,
                                     T = kronecker(diag(p), within_contrasts(within, w)))
  }
  out
}

# Tabla de efectos multivariados: una fila por efecto (estratos como en el
# ANOVA), con las cuatro pruebas.
manova_table <- function(m, p, type) {
  term_names <- vapply(m$labels, function(l) gsub("`", "", gsub(":", " \u00d7 ", l, fixed = TRUE)), "")
  rows <- list()
  for (tr in manova_transforms(p, m$within)) {
    s <- term_sscp(m, m$Y %*% tr$T, type)
    idx <- if (tr$name == "between") seq_along(m$labels) + 1 else seq_along(s$H)
    effects <- if (tr$name == "between") term_names else c(tr$name, if (length(term_names)) paste(term_names, tr$name, sep = " \u00d7 "))
    for (j in seq_along(idx)) {
      i <- idx[j]
      t <- manova_tests(s$H[[i]], s$E, s$df[i], m$df_e)
      t$effect <- effects[j]
      t$stratum <- tr$name
      t$df_h <- s$df[i]
      rows[[length(rows) + 1]] <- t
    }
  }
  do.call(rbind, rows)
}

# Comparaciones multivariadas por parejas -----------------------------------------------

# T² de Hotelling de la diferencia entre dos combinaciones de niveles (filas a
# y b de la rejilla de medias marginales), con todas las VD a la vez.
manova_pair <- function(m, grid, cols, a, b) {
  p <- length(cols)
  Sigma <- m$E / m$df_e
  La <- grid$L[a, , drop = FALSE]; Lb <- grid$L[b, , drop = FALSE]
  Wa <- grid$W[, a]; Wb <- grid$W[, b]
  est <- vapply(cols, function(cv) drop(La %*% m$B[, cv] %*% Wa - Lb %*% m$B[, cv] %*% Wb), 0)
  xx <- function(L1, L2) drop(L1 %*% m$XtXi %*% t(L2))
  V <- matrix(0, p, p)
  for (i in seq_len(p)) for (j in seq_len(p)) {
    S <- Sigma[cols[[i]], cols[[j]], drop = FALSE]
    V[i, j] <- xx(La, La) * drop(Wa %*% S %*% Wa) - xx(La, Lb) * drop(Wa %*% S %*% Wb) -
      xx(Lb, La) * drop(Wb %*% S %*% Wa) + xx(Lb, Lb) * drop(Wb %*% S %*% Wb)
  }
  T2 <- drop(t(est) %*% solve(V, est))
  df2 <- m$df_e - p + 1
  F <- T2 * df2 / (p * m$df_e)
  list(T2 = T2, F = F, df1 = p, df2 = df2, p = stats::pf(F, p, df2, lower.tail = FALSE), est = est)
}

# Supuestos --------------------------------------------------------------------------------

# M de Box: igualdad de las matrices de covarianzas entre los grupos (celdas
# de los factores entre-sujetos), con las aproximaciones χ² y F de Box (1949).
box_m <- function(Y, g) {
  g <- droplevels(as.factor(g))
  p <- ncol(Y)
  # Solo las celdas con más casos que VD: con n <= p, la matriz de
  # covarianzas de la celda es singular (su logaritmo del determinante es -Inf
  # o, por redondeo, enorme) y M sale infinita con p = 0. Como SPSS, se usan las
  # celdas no singulares; con menos de dos, no se calcula.
  ok <- table(g) > p
  # (Antes se recortaba g pero no Y: las filas quedaban desalineadas.)
  keep <- !is.na(g) & g %in% names(ok)[ok]
  g <- droplevels(g[keep]); Y <- Y[keep, , drop = FALSE]
  lv <- levels(g); k <- length(lv)
  none <- list(M = NA_real_, chisq = NA_real_, df = NA_real_, p_chisq = NA_real_, F = NA_real_, df1 = NA_real_, df2 = NA_real_,
               p = NA_real_, dropped = sum(!ok))
  if (k < 2) return(none)
  n <- as.numeric(table(g)); N <- sum(n)
  S <- lapply(lv, function(l) stats::cov(Y[g == l, , drop = FALSE]))
  Sp <- Reduce(`+`, Map(function(Si, ni) (ni - 1) * Si, S, n)) / (N - k)
  logdet <- function(A) { d <- determinant(A, logarithm = TRUE); if (d$sign <= 0) NA_real_ else as.numeric(d$modulus) }
  ld <- vapply(S, logdet, 0)
  if (anyNA(ld) || is.na(logdet(Sp))) return(list(M = NA_real_, chisq = NA_real_, df = NA_real_, p_chisq = NA_real_,
                                                  F = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_))
  M <- (N - k) * logdet(Sp) - sum((n - 1) * ld)
  c1 <- (sum(1 / (n - 1)) - 1 / (N - k)) * (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (k - 1))
  c2 <- (p - 1) * (p + 2) / (6 * (k - 1)) * (sum(1 / (n - 1)^2) - 1 / (N - k)^2)
  df1 <- p * (p + 1) * (k - 1) / 2
  chisq <- M * (1 - c1)
  if (c2 > c1^2) {
    df2 <- (df1 + 2) / (c2 - c1^2)
    F <- M / (df1 / (1 - c1 - df1 / df2))
  } else {
    df2 <- (df1 + 2) / (c1^2 - c2)
    b <- df2 / (1 - c1 + 2 / df2)
    F <- df2 * M / (df1 * (b - M))
  }
  if (!is.finite(M) || !is.finite(F) || F < 0) return(none)
  list(M = M, chisq = chisq, df = df1, p_chisq = stats::pchisq(chisq, df1, lower.tail = FALSE),
       F = F, df1 = df1, df2 = df2, p = stats::pf(F, df1, df2, lower.tail = FALSE), dropped = sum(!ok))
}

# Prueba de esfericidad de Bartlett sobre la matriz de correlaciones residual
# (¿están correlacionadas las VD?).
bartlett_sphericity <- function(E, df_e) {
  R <- stats::cov2cor(E)
  p <- ncol(R)
  chisq <- -(df_e - (2 * p + 5) / 6) * log(det(R))
  df <- p * (p - 1) / 2
  list(chisq = chisq, df = df, p = stats::pchisq(chisq, df, lower.tail = FALSE))
}

# Homogeneidad de pendientes multivariada: interacciones de cada covariable
# con los factores entre-sujetos, añadidas al modelo (tipo III, Pillai).
manova_slopes <- function(frame, between, covariates, Y) {
  bq <- function(x) paste0("`", x, "`")
  rhs <- c(bq(covariates), paste(bq(between), collapse = " * "),
           vapply(covariates, function(cv) paste0(bq(cv), ":(", paste(bq(between), collapse = " * "), ")"), ""))
  tt <- stats::terms(stats::as.formula(paste("~", paste(rhs, collapse = " + "))))
  X <- stats::model.matrix(tt, frame, contrasts.arg = stats::setNames(rep(list("contr.sum"), length(between)), between))
  XtXi <- if (qr(X)$rank < ncol(X) || nrow(X) <= ncol(X) + ncol(Y)) NULL else tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(XtXi)) return(NULL)
  m <- list(X = X, assign = attr(X, "assign"), labels = attr(tt, "term.labels"), factors = attr(tt, "factors"), XtXi = XtXi)
  sc <- term_sscp(m, Y, 3)
  df_e <- nrow(X) - ncol(X)
  idx <- which(vapply(m$labels, function(l) grepl(":", l) && any(vapply(covariates, function(cv) grepl(cv, l, fixed = TRUE), TRUE)), TRUE))
  do.call(rbind, lapply(idx, function(i) {
    t <- manova_tests(sc$H[[i + 1]], sc$E, sc$df[i + 1], df_e)[1, ]
    t$effect <- gsub("`", "", gsub(":", " \u00d7 ", m$labels[i], fixed = TRUE))
    t
  }))
}

# Análisis discriminante descriptivo ---------------------------------------------------------

# Funciones discriminantes de un efecto entre-sujetos: autovectores de E⁻¹H
# escalados para que las puntuaciones tengan varianza intra-grupo 1.
manova_discriminant <- function(H, E, df_h, df_e) {
  W <- E / df_e
  R <- chol(E)
  Ri <- backsolve(R, diag(ncol(E)))
  A <- t(Ri) %*% H %*% Ri
  ev <- eigen((A + t(A)) / 2, symmetric = TRUE)
  nf <- min(ncol(E), df_h)
  lambda <- pmax(ev$values[seq_len(nf)], 0)
  a <- Ri %*% ev$vectors[, seq_len(nf), drop = FALSE]
  a <- sweep(a, 2, sqrt(colSums(a * (W %*% a))), "/")
  # Signo: la mayor carga estandarizada, positiva.
  std <- a * sqrt(diag(W))
  sg <- sign(std[cbind(apply(abs(std), 2, which.max), seq_len(nf))])
  a <- sweep(a, 2, sg, "*"); std <- sweep(std, 2, sg, "*")
  structure <- (W %*% a) / sqrt(diag(W))
  p <- ncol(E)
  red <- do.call(rbind, lapply(seq_len(nf), function(k) {
    L <- prod(1 / (1 + lambda[k:nf]))
    chisq <- -(df_e + df_h - (p + df_h + 1) / 2) * log(L)
    df <- (p - k + 1) * (df_h - k + 1)
    data.frame(from = k, wilks = L, chisq = chisq, df = df, p = stats::pchisq(chisq, df, lower.tail = FALSE))
  }))
  list(lambda = lambda, pct = 100 * lambda / sum(lambda), rc = sqrt(lambda / (1 + lambda)),
       raw = a, std = std, structure = structure, reduction = red)
}
