# Métodos para estimar el número de dimensiones ----------------------------------------------
#
# Programados aquí (sin EGAnet, EFAtools, igraph ni glasso). Referencias:
# - Análisis paralelo: Horn (1965); con componentes o con factores (matriz
#   reducida con las CMC en la diagonal), percentil 95 o media, datos
#   permutados o normales (Buja y Eyuboglu, 1992; Glorfeld, 1995).
# - MAP: Velicer (1976), con las correlaciones parciales al cuadrado, y
#   revisado (Velicer, Eaton y Fava, 2000), a la cuarta potencia.
# - Empirical Kaiser criterion: Braeken y van Assen (2017).
# - Hull: Lorenzo-Seva, Timmerman y Kiers (2011), con CAF (ULS) o CFI (ML).
# - Comparison data: Ruscio y Roche (2012), siguiendo su código (GenData).
# - NEST: Achim (2017).
# - EGA: Golino y Epskamp (2017); Golino et al. (2020). Red con el lazo
#   gráfico (Friedman, Hastie y Tibshirani, 2008) elegida por EBIC
#   (γ = 0,5; 100 valores de λ con λmín/λmáx = 0,1), comunidades con walktrap
#   (Pons y Latapy, 2005; 4 pasos) o Louvain (Blondel et al., 2008), y
#   comprobación de la unidimensionalidad con Louvain sobre la matriz de
#   correlaciones (como EGAnet 2).
# - bootEGA: Christensen y Golino (2021).

# Avance de un cálculo largo: llama a la función de la opción comet.progress
# (la pone la aplicación) unas 20 veces como mucho.
make_progress <- function(label, of = "de") {
  f <- getOption("comet.progress")
  if (!is.function(f)) return(NULL)
  function(i, total) {
    if (i == 1 || i == total || i %% max(1, total %/% 20) == 0) f(sprintf("%s: %d %s %d", label, i, of, total))
  }
}

dim_cor <- function(X, type) {
  if (type == "polychoric") {
    R <- tryCatch(suppressWarnings(suppressMessages(psych::polychoric(X, correct = 0, progress = FALSE)$rho)), error = function(e) NULL)
    if (!is.null(R)) return(R)
  }
  stats::cor(X)
}

reduced_eigen <- function(R) {
  smc <- tryCatch(1 - 1 / diag(solve(R)), error = function(e) rep(NA_real_, ncol(R)))
  Rr <- R
  diag(Rr) <- smc
  eigen(Rr, symmetric = TRUE, only.values = TRUE)$values
}

# Análisis paralelo --------------------------------------------------------------------------
parallel_analysis <- function(X, R, type = "pearson", base = "components", crit = "p95", reps = 500, data = "permutation",
                              progress = NULL) {
  n <- nrow(X); p <- ncol(X)
  ev <- function(M) if (base == "components") eigen(M, symmetric = TRUE, only.values = TRUE)$values else reduced_eigen(M)
  obs <- ev(R)
  sims <- t(vapply(seq_len(reps), function(b) {
    if (!is.null(progress)) progress(b, reps)
    Xb <- if (data == "permutation") apply(X, 2, sample) else matrix(stats::rnorm(n * p), n, p)
    ev(if (data == "permutation") dim_cor(Xb, type) else stats::cor(Xb))
  }, numeric(p)))
  ref <- if (crit == "p95") apply(sims, 2, stats::quantile, .95, names = FALSE) else colMeans(sims)
  above <- obs > ref
  k <- if (all(above)) p else which(!above)[1] - 1
  list(obs = obs, ref = ref, n = k)
}

# MAP de Velicer (r² y r⁴) -------------------------------------------------------------------------
velicer_map <- function(R) {
  p <- ncol(R)
  e <- eigen(R, symmetric = TRUE)
  off <- function(M) M[upper.tri(M)]
  out <- matrix(NA_real_, p - 1, 2, dimnames = list(NULL, c("map2", "map4")))
  for (m in 0:(p - 2)) {
    if (m == 0) P <- R else {
      A <- e$vectors[, seq_len(m), drop = FALSE] %*% diag(sqrt(e$values[seq_len(m)]), m)
      C <- R - A %*% t(A)
      d <- sqrt(diag(C))
      P <- C / outer(d, d)
    }
    out[m + 1, ] <- c(mean(off(P)^2), mean(off(P)^4))
  }
  list(table = data.frame(m = 0:(p - 2), out), n2 = which.min(out[, 1]) - 1, n4 = which.min(out[, 2]) - 1)
}

# Empirical Kaiser criterion -------------------------------------------------------------------
ekc <- function(R, n) {
  p <- ncol(R)
  l <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  ref <- vapply(seq_len(p), function(j) max((1 + sqrt(p / n))^2 * (p - sum(l[seq_len(j - 1)])) / (p - j + 1), 1), 0)
  above <- l > ref
  list(obs = l, ref = ref, n = if (all(above)) p else which(!above)[1] - 1)
}

# Hull ------------------------------------------------------------------------------------------------
efa_df <- function(p, m) ((p - m)^2 - (p + m)) / 2

kmo_overall <- function(R) {
  Ri <- tryCatch(solve(R), error = function(e) NULL)
  if (is.null(Ri)) return(NA_real_)
  P <- -Ri / sqrt(outer(diag(Ri), diag(Ri)))
  r2 <- sum(R[upper.tri(R)]^2); q2 <- sum(P[upper.tri(P)]^2)
  r2 / (r2 + q2)
}

hull_method <- function(R, n, max_m, fit = "caf") {
  p <- ncol(R)
  ms <- 0:max_m
  ms <- ms[efa_df(p, ms) >= 0]
  res <- t(vapply(ms, function(m) {
    if (m == 0) {
      f <- if (fit == "caf") { D <- R; 1 - kmo_overall(D) } else 0
      return(c(m = 0, f = f, df = p * (p - 1) / 2))
    }
    fa <- tryCatch(suppressWarnings(suppressMessages(psych::fa(R, nfactors = m, fm = if (fit == "caf") "uls" else "ml",
                                                             rotate = "none", n.obs = n, warnings = FALSE))),
                   error = function(e) NULL)
    if (is.null(fa)) return(c(m = m, f = NA, df = efa_df(p, m)))
    f <- if (fit == "caf") {
      L <- unclass(fa$loadings)
      D <- R - L %*% t(L); diag(D) <- 1
      1 - kmo_overall(D)
    } else {
      chi <- fa$STATISTIC; df <- fa$dof; chi0 <- fa$null.chisq; df0 <- fa$null.dof
      1 - max(chi - df, 0) / max(chi0 - df0, chi - df, 0)
    }
    c(m = m, f = f, df = efa_df(p, m))
  }, numeric(3)))
  tab <- as.data.frame(res)
  tab$st <- NA_real_
  ok <- !is.na(tab$f)
  pts <- tab[ok, ]
  # Fuera las soluciones que no ajustan mejor que otra más sencilla.
  keep <- rep(TRUE, nrow(pts))
  best <- -Inf
  for (i in seq_len(nrow(pts))) { if (pts$f[i] <= best) keep[i] <- FALSE else best <- pts$f[i] }
  pts <- pts[keep, ]
  # Fuera los puntos que no están en la frontera convexa superior.
  repeat {
    if (nrow(pts) < 3) break
    i <- 2:(nrow(pts) - 1)
    st <- ((pts$f[i] - pts$f[i - 1]) / (pts$df[i - 1] - pts$df[i])) / ((pts$f[i + 1] - pts$f[i]) / (pts$df[i] - pts$df[i + 1]))
    bad <- which(st <= 1)
    if (!length(bad)) { pts$st <- c(NA, st, NA); break }
    pts <- pts[-(i[bad[1]]), ]
  }
  tab$st[match(pts$m, tab$m)] <- pts$st
  # Sin puntos interiores en la frontera (solo dos soluciones), la más compleja
  # de ellas (como EFAtools).
  n_h <- if (!nrow(pts)) NA_integer_ else if (all(is.na(pts$st))) pts$m[nrow(pts)] else pts$m[which.max(pts$st)]
  list(table = tab, n = n_h, front = pts[, c("m", "f", "df")])
}

# Comparison data (Ruscio y Roche, 2012) ------------------------------------------------------------
cd_factor_analysis <- function(R, nf, max_iter = 50) {
  k <- ncol(R)
  old <- rep(99, k); h2 <- rep(0, k); change <- 1; it <- 0
  L <- matrix(0, k, nf)
  while (change >= .001 && it < max_iter) {
    it <- it + 1
    e <- eigen(R, symmetric = TRUE)
    L <- e$vectors[, seq_len(nf), drop = FALSE] %*% diag(sqrt(pmax(e$values[seq_len(nf)], 0)), nf)
    h2 <- rowSums(L^2)
    change <- max(abs(old - h2)); old <- h2
    diag(R) <- h2
  }
  L
}

cd_gen_data <- function(X, nf, N, max_trials = 5, mult = 1) {
  k <- ncol(X)
  dists <- vapply(seq_len(k), function(i) sort(sample(X[, i], N, replace = TRUE)), numeric(N))
  target <- stats::cor(X)
  inter <- target
  shared <- matrix(stats::rnorm(N * nf), N, nf)
  uniq <- matrix(stats::rnorm(N * k), N, k)
  build <- function(C) {
    L <- cd_factor_analysis(C, nf)
    L[L > 1] <- 1; L[L < -1] <- -1
    if (L[1, 1] < 0) L <- -L
    u <- sqrt(pmax(1 - rowSums(L^2), 0))
    D <- shared %*% t(L) + sweep(uniq, 2, u, "*")
    for (i in seq_len(k)) D[order(D[, i]), i] <- dists[, i]
    D
  }
  best_rmsr <- 1; trials <- 0; best <- inter; best_res <- 0 * inter
  while (trials < max_trials) {
    D <- build(inter)
    res <- target - stats::cor(D)
    rmsr <- sqrt(sum(res[lower.tri(res)]^2) / (.5 * (k * k - k)))
    if (rmsr < best_rmsr) {
      best_rmsr <- rmsr; best <- inter; best_res <- res
      inter <- inter + mult * res
      trials <- 0
    } else {
      trials <- trials + 1
      inter <- best + mult * .5^trials * best_res
    }
  }
  build(best)
}

comparison_data <- function(X, max_f, n_pop = 10000, n_samples = 500, alpha = .30, progress = NULL) {
  n <- nrow(X); k <- ncol(X)
  eig <- eigen(stats::cor(X), symmetric = TRUE, only.values = TRUE)$values
  rmsr <- matrix(NA_real_, n_samples, max_f)
  p_val <- rep(NA_real_, max_f)
  f <- 1; sig <- TRUE
  while (f <= max_f && sig) {
    if (!is.null(progress)) progress(f, max_f)
    pop <- cd_gen_data(X, f, n_pop)
    rmsr[, f] <- vapply(seq_len(n_samples), function(j) {
      # Con pocos casos, alguna muestra puede salir sin variación en un ítem: se repite.
      for (tr in 1:50) {
        Rs <- suppressWarnings(stats::cor(pop[sample.int(n_pop, n, replace = TRUE), ]))
        if (!anyNA(Rs)) break
      }
      if (anyNA(Rs)) return(NA_real_)
      e <- eigen(Rs, symmetric = TRUE, only.values = TRUE)$values
      sqrt(sum((e - eig)^2) / k)
    }, 0)
    if (f > 1) {
      p_val[f] <- suppressWarnings(stats::wilcox.test(rmsr[, f], rmsr[, f - 1], alternative = "less")$p.value)
      sig <- p_val[f] < alpha
    }
    if (sig) f <- f + 1
  }
  done <- which(!is.na(rmsr[1, ]))
  list(table = data.frame(m = done, rmsr = colMeans(rmsr[, done, drop = FALSE]), p = p_val[done]), n = f - 1)
}

# NEST (Achim, 2017) ------------------------------------------------------------------------------
nest_method <- function(R, n, max_m, reps = 1000, alpha = .05, progress = NULL) {
  p <- ncol(R)
  l <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  rows <- list()
  for (m in 0:max_m) {
    if (!is.null(progress)) progress(m + 1, max_m + 1)
    if (efa_df(p, m) < 0) break
    S <- if (m == 0) diag(p) else {
      fa <- tryCatch(suppressWarnings(suppressMessages(psych::fa(R, nfactors = m, fm = "ml", rotate = "none", n.obs = n,
                                                                 warnings = FALSE))), error = function(e) NULL)
      if (is.null(fa)) break
      L <- unclass(fa$loadings)
      M <- L %*% t(L); diag(M) <- 1
      M
    }
    Ch <- chol(S + diag(1e-10, p))
    sim <- vapply(seq_len(reps), function(b) {
      Z <- matrix(stats::rnorm(n * p), n, p) %*% Ch
      eigen(stats::cor(Z), symmetric = TRUE, only.values = TRUE)$values[m + 1]
    }, 0)
    ref <- stats::quantile(sim, 1 - alpha, names = FALSE)
    rows[[length(rows) + 1]] <- data.frame(m = m, eig = l[m + 1], ref = ref)
    if (l[m + 1] <= ref) return(list(table = do.call(rbind, rows), n = m))
  }
  list(table = do.call(rbind, rows), n = if (length(rows)) rows[[length(rows)]]$m + 1 else NA_integer_)
}

# EGA ---------------------------------------------------------------------------------------------
soft <- function(x, t) sign(x) * pmax(abs(x) - t, 0)

# Lazo gráfico (sin penalizar la diagonal), en C (src/glasso.c). Devuelve la
# matriz de precisión y W y B para arrancar en caliente el siguiente λ.
glasso_fit <- function(S, rho, W = NULL, B = NULL, thr = 1e-4, maxit = 100) {
  p <- ncol(S)
  if (is.null(W)) W <- S
  if (is.null(B)) B <- matrix(0, p - 1, p)
  r <- .Call(comet_glasso, S, as.double(rho), W, B, as.double(thr), as.integer(maxit))
  list(Theta = r[[1]], W = r[[2]], B = r[[3]])
}

# Versión en R (la misma; para comprobar la de C).
glasso_fit_r <- function(S, rho, W = NULL, B = NULL, thr = 1e-4, maxit = 100) {
  p <- ncol(S)
  if (is.null(W)) W <- S
  if (is.null(B)) B <- matrix(0, p - 1, p)
  dw <- thr * mean(abs(S[upper.tri(S)]))
  for (it in seq_len(maxit)) {
    change <- 0
    for (j in seq_len(p)) {
      W11 <- W[-j, -j, drop = FALSE]; s12 <- S[-j, j]
      b <- B[, j]
      for (inner in 1:200) {
        dlx <- 0
        for (i in seq_len(p - 1)) {
          old <- b[i]
          r <- s12[i] - sum(W11[i, ] * b) + W11[i, i] * b[i]
          b[i] <- soft(r, rho) / W11[i, i]
          dlx <- max(dlx, abs(b[i] - old))
        }
        if (dlx < 1e-5) break
      }
      w12 <- drop(W11 %*% b)
      change <- change + sum(abs(w12 - W[-j, j]))
      W[-j, j] <- w12; W[j, -j] <- w12
      B[, j] <- b
    }
    if (change / (p * (p - 1)) < dw) break
  }
  Theta <- matrix(0, p, p)
  for (j in seq_len(p)) {
    tjj <- 1 / (W[j, j] - sum(W[-j, j] * B[, j]))
    Theta[j, j] <- tjj
    Theta[-j, j] <- -B[, j] * tjj
  }
  Theta <- (Theta + t(Theta)) / 2
  list(Theta = Theta, W = W, B = B)
}

ebic_glasso <- function(R, n, gamma = .5, nlambda = 100, ratio = .1) {
  p <- ncol(R)
  lmax <- max(abs(R[upper.tri(R)]))
  lambdas <- exp(seq(log(lmax), log(lmax * ratio), length.out = nlambda))
  best <- NULL; best_ebic <- Inf; W <- NULL; B <- NULL
  for (lam in lambdas) {
    g <- glasso_fit(R, lam, W, B)
    W <- g$W; B <- g$B
    K <- g$Theta
    K[abs(K) < 1e-8 & row(K) != col(K)] <- 0
    E <- sum(K[upper.tri(K)] != 0)
    ld <- determinant(K, logarithm = TRUE)$modulus
    L <- n / 2 * (ld - sum(diag(R %*% K)))
    ebic <- -2 * L + E * log(n) + 4 * E * gamma * log(p)
    if (ebic < best_ebic) { best_ebic <- ebic; best <- K; best_lambda <- lam }
  }
  P <- -best / sqrt(outer(diag(best), diag(best)))
  diag(P) <- 0
  dimnames(P) <- dimnames(R)
  list(network = P, lambda = best_lambda)
}

modularity_w <- function(A, memb) {
  m2 <- sum(A)
  if (m2 == 0) return(0)
  k <- rowSums(A)
  same <- outer(memb, memb, "==")
  sum((A - outer(k, k) / m2)[same]) / m2
}

# Walktrap (Pons y Latapy, 2005), como igraph: bucle en cada nodo con el
# peso medio de sus aristas; solo se unen comunidades adyacentes.
walktrap <- function(A, steps = 4) {
  n <- ncol(A)
  memb_out <- rep(NA_integer_, n)
  conn <- which(rowSums(A) > 0)
  if (length(conn) < 2) { memb_out[conn] <- 1L; return(memb_out) }
  A0 <- A[conn, conn, drop = FALSE]
  nn <- length(conn)
  deg <- rowSums(A0 > 0)
  Al <- A0
  diag(Al) <- rowSums(A0) / deg
  d <- rowSums(Al)
  Pm <- Al / d
  Pt <- diag(nn)
  for (s in seq_len(steps)) Pt <- Pt %*% Pm
  comms <- lapply(seq_len(nn), function(i) i)
  prob <- lapply(seq_len(nn), function(i) Pt[i, ])
  adj <- A0 > 0
  memb <- seq_len(nn)
  best_q <- modularity_w(A0, memb); best_m <- memb
  active <- seq_len(nn)
  while (length(active) > 1) {
    best <- NULL; best_s <- Inf
    for (a in active) for (b in active) {
      if (b <= a) next
      if (!any(adj[comms[[a]], comms[[b]]])) next
      na <- length(comms[[a]]); nb <- length(comms[[b]])
      ds <- (na * nb / (na + nb)) * sum((prob[[a]] - prob[[b]])^2 / d) / nn
      if (ds < best_s) { best_s <- ds; best <- c(a, b) }
    }
    if (is.null(best)) break
    a <- best[1]; b <- best[2]
    na <- length(comms[[a]]); nb <- length(comms[[b]])
    prob[[a]] <- (na * prob[[a]] + nb * prob[[b]]) / (na + nb)
    comms[[a]] <- c(comms[[a]], comms[[b]])
    active <- setdiff(active, b)
    memb[comms[[a]]] <- a
    q <- modularity_w(A0, memb)
    if (q > best_q + 1e-12) { best_q <- q; best_m <- memb }
  }
  memb_out[conn] <- as.integer(factor(best_m, levels = unique(best_m)))
  memb_out
}

# Louvain (Blondel et al., 2008), con los nodos en su orden.
louvain <- function(A) {
  n <- ncol(A)
  memb <- seq_len(n)
  W <- A
  node_of <- seq_len(n)
  repeat {
    nw <- ncol(W)
    comm <- seq_len(nw)
    k <- rowSums(W); m2 <- sum(W)
    if (m2 == 0) break
    tot <- vapply(seq_len(nw), function(c) sum(k[comm == c]), 0)
    moved <- TRUE; any_move <- FALSE
    while (moved) {
      moved <- FALSE
      for (i in seq_len(nw)) {
        ci <- comm[i]
        tot[ci] <- tot[ci] - k[i]
        links <- tapply(W[i, -i], comm[-i], sum)
        cand <- as.integer(names(links))
        gain <- links - tot[cand] * k[i] / m2
        stay <- sum(W[i, -i][comm[-i] == ci]) - tot[ci] * k[i] / m2
        best <- ci; best_gain <- stay
        if (length(cand)) { j <- which.max(gain); if (gain[j] > best_gain + 1e-12) { best <- cand[j]; best_gain <- gain[j] } }
        comm[i] <- best
        tot[best] <- tot[best] + k[i]
        if (best != ci) { moved <- TRUE; any_move <- TRUE }
      }
    }
    comm <- as.integer(factor(comm, levels = unique(comm)))
    memb <- comm[memb]
    if (!any_move || max(comm) == nw) break
    nc <- max(comm)
    M <- matrix(0, nc, nc)
    for (a in seq_len(nc)) for (b in seq_len(nc)) M[a, b] <- sum(W[comm == a, comm == b])
    W <- M
  }
  as.integer(factor(memb, levels = unique(memb)))
}

ega <- function(R, n, algorithm = "walktrap") {
  net <- ebic_glasso(R, n)
  A <- abs(net$network)
  memb <- if (algorithm == "walktrap") walktrap(A) else {
    conn <- rowSums(A) > 0
    m <- rep(NA_integer_, ncol(A)); if (sum(conn) >= 1) m[conn] <- louvain(A[conn, conn, drop = FALSE]); m
  }
  # Unidimensionalidad: Louvain sobre las correlaciones (absolutas).
  Ra <- abs(R); diag(Ra) <- 0
  uni <- length(unique(louvain(Ra))) == 1
  if (uni) memb <- ifelse(is.na(memb), NA_integer_, 1L)
  names(memb) <- colnames(R)
  list(network = net$network, membership = memb, n = length(unique(stats::na.omit(memb))), unidimensional = uni, lambda = net$lambda)
}

# Etiquetas de una partición alineadas con las de referencia (máximo solapamiento).
align_membership <- function(m, ref) {
  out <- rep(NA_integer_, length(m))
  for (c in unique(stats::na.omit(m))) {
    sel <- which(m == c)
    tb <- table(factor(ref[sel], levels = unique(stats::na.omit(ref))))
    if (length(tb) && max(tb) > 0) out[sel] <- as.integer(names(tb)[which.max(tb)])
  }
  out
}

boot_ega <- function(X, R, type, ref_memb, reps = 500, boot = "parametric", algorithm = "walktrap", progress = NULL) {
  n <- nrow(X); p <- ncol(X)
  Ch <- chol(R + diag(1e-10, p))
  res <- lapply(seq_len(reps), function(b) {
    if (!is.null(progress)) progress(b, reps)
    Rb <- if (boot == "parametric") stats::cor(matrix(stats::rnorm(n * p), n, p) %*% Ch)
          else dim_cor(X[sample.int(n, n, replace = TRUE), , drop = FALSE], type)
    dimnames(Rb) <- dimnames(R)
    e <- tryCatch(ega(Rb, n, algorithm), error = function(err) NULL)
    if (is.null(e)) return(NULL)
    list(n = e$n, same = align_membership(e$membership, ref_memb) == ref_memb)
  })
  res <- Filter(Negate(is.null), res)
  dims <- vapply(res, `[[`, 0, "n")
  stab <- colMeans(do.call(rbind, lapply(res, function(r) { s <- r$same; s[is.na(s)] <- FALSE; s })))
  names(stab) <- colnames(R)
  list(dims = dims, stability = stab, reps = length(res))
}
