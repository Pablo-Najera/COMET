# Bifactor y segundo orden ---------------------------------------------------------------------
#
# Funciones sobre matrices, independientes de lavaan, para poder comprobarlas
# por separado:
#
# - gpa_orth(): rotación ortogonal por proyección del gradiente (Jennrich, 2001;
#   el algoritmo de GPArotation::GPForth), con el criterio que se le pase.
# - crit_pst(): target parcialmente especificada (Browne, 1972).
# - crit_biquartimin(): bi-cuartimín ortogonal de Jennrich y Bentler (2011),
#   como GPArotation::bifactorT.
# - schmid_leiman(): ortogonalización de Schmid y Leiman (1957) de una solución
#   oblicua de primer orden, con un factor de segundo orden extraído de las
#   correlaciones entre factores (mínimos residuos, como psych::schmid).
# - slid(): rotación target iterativa a partir de Schmid-Leiman con un punto de
#   corte empírico para cada factor específico (SLiD; García-Garzón, Abad y
#   Garrido, 2019): cargas normalizadas de Kaiser al cuadrado, ordenadas; corte
#   en el primer salto (diferencia con la anterior) mayor que la media de los
#   saltos. Las cargas del general siempre son libres. Se repite hasta que la
#   matriz objetivo no cambia (Abad et al., 2017).
# - bifactor_indices(): ω, ωh, ωs, ECV, I-ECV, PUC, H y FDI² de una solución
#   bifactor (Rodriguez, Reise y Haviland, 2016), también con varios factores
#   generales.
# - higher_to_bifactor(): transformación de Schmid-Leiman de un modelo de
#   segundo orden estimado (cargas de primer y segundo orden estandarizadas).

gpa_orth <- function(A, crit, Tmat = diag(ncol(A)), maxit = 1000, eps = 1e-6) {
  al <- 1
  L <- A %*% Tmat
  v <- crit(L)
  G <- crossprod(A, v$Gq)
  for (iter in seq_len(maxit)) {
    M <- crossprod(Tmat, G)
    S <- (M + t(M)) / 2
    Gp <- G - Tmat %*% S
    s <- sqrt(sum(Gp^2))
    if (s < eps) break
    al <- 2 * al
    for (i in 0:10) {
      X <- Tmat - al * Gp
      sv <- svd(X)
      Tt <- sv$u %*% t(sv$v)
      L <- A %*% Tt
      vt <- crit(L)
      if (vt$f < v$f - .5 * s^2 * al) break
      al <- al / 2
    }
    Tmat <- Tt; v <- vt
    G <- crossprod(A, v$Gq)
  }
  list(loadings = A %*% Tmat, Th = Tmat, f = v$f, converged = s < eps)
}

# W: 1 donde la carga tiene objetivo (0); B: valores objetivo.
crit_pst <- function(W, B = 0 * W) function(L) {
  D <- W * (L - B)
  list(f = sum(D^2), Gq = 2 * D)
}

crit_biquartimin <- function(L) {
  Ls <- L[, -1, drop = FALSE]
  L2 <- Ls^2
  N <- 1 - diag(ncol(Ls))
  L2N <- L2 %*% N
  list(f = sum(L2 * L2N), Gq = cbind(0, 4 * Ls * L2N))
}

# Orthogonal Procrustes (giro que acerca A a B).
procrustes_orth <- function(A, B) {
  sv <- svd(crossprod(A, B))
  sv$u %*% t(sv$v)
}

# Jennrich-Bentler bi-cuartimín ortogonal con arranques aleatorios: la solución
# con el menor criterio. El primer arranque es la identidad.
bifactor_jb <- function(A, starts = 30, seed = 1234) {
  m <- ncol(A)
  best <- gpa_orth(A, crit_biquartimin)
  if (starts > 1) with_seed(seed, {
    for (s in seq_len(starts - 1)) {
      T0 <- qr.Q(qr(matrix(stats::rnorm(m * m), m)))
      r <- gpa_orth(A, crit_biquartimin, T0)
      if (r$f < best$f - 1e-10) best <- r
    }
  })
  best$loadings <- orient_bifactor(best$loadings)
  best
}

# El general (columna 1) y cada específico, con la mayoría de las cargas positivas.
orient_bifactor <- function(L) {
  sgn <- ifelse(colSums(L) < 0, -1, 1)
  sweep(L, 2, sgn, "*")
}

# Schmid-Leiman: L (cargas de configuración de primer orden) y Phi
# (correlaciones entre factores). Con un factor de segundo orden.
schmid_leiman <- function(L, Phi) {
  k <- ncol(L)
  if (k < 3) stop("second order needs at least three first-order factors")
  f2 <- suppressWarnings(suppressMessages(psych::fa(Phi, nfactors = 1, fm = "minres", rotate = "none", warnings = FALSE)))
  g <- as.vector(f2$loadings)
  if (sum(g) < 0) g <- -g
  g <- pmin(g, .999)
  G <- L %*% g
  S <- sweep(L, 2, sqrt(1 - g^2), "*")
  A <- cbind(G, S)
  colnames(A) <- c("G", colnames(L) %||% paste0("F", seq_len(k)))
  list(loadings = A, gamma = g, general = as.vector(G), specific = S)
}

# Objetivo de SLiD a partir de la solución actual (columna 1: general).
slid_target <- function(A) {
  m <- ncol(A)
  h2 <- rowSums(A^2)
  W <- matrix(0, nrow(A), m)
  for (j in 2:m) {
    a <- A[, j]^2 / pmax(h2, 1e-12)
    s <- sort(a)
    d <- diff(s)
    if (!length(d)) next
    i <- which(d > mean(d))[1]
    if (is.na(i)) next
    W[, j] <- as.numeric(a <= s[i])
  }
  # Identificación (versión simplificada de las condiciones de Peeters, 2012,
  # para soluciones ortogonales): cada específico con al menos m − 1 cargas
  # con objetivo 0; si no, se fijan las menores de las libres.
  for (j in 2:m) {
    need <- (m - 1) - sum(W[, j])
    if (need > 0) {
      free <- which(W[, j] == 0)
      a <- A[free, j]^2
      W[free[order(a)[seq_len(min(need, length(free)))]], j] <- 1
    }
  }
  W
}

# SLiD: A0, cargas sin rotar con k + 1 factores; sl, solución de Schmid-Leiman
# con k específicos (columna 1: general).
slid <- function(A0, sl, maxit = 20) {
  Tm <- procrustes_orth(A0, sl)
  cur <- A0 %*% Tm
  W <- slid_target(sl)
  converged <- FALSE
  for (it in seq_len(maxit)) {
    r <- gpa_orth(A0, crit_pst(W), Tm)
    Tm <- r$Th; cur <- r$loadings
    W2 <- slid_target(cur)
    if (identical(W2, W)) { converged <- TRUE; break }
    W <- W2
  }
  list(loadings = orient_bifactor(cur), target = W, iterations = it, converged = converged)
}

# Solución de Schmid-Leiman como bifactor (sin rotar a target): las cargas
# ya ortogonalizadas.
sl_bifactor <- function(L, Phi) {
  sl <- schmid_leiman(L, Phi)
  list(loadings = orient_bifactor(sl$loadings), gamma = sl$gamma)
}

# Factor específico principal de cada ítem (para ωs y PUC): el de mayor carga
# absoluta entre los específicos.
main_specific <- function(L, spec) {
  apply(abs(L[, spec, drop = FALSE]), 1, function(r) if (all(r < 1e-8)) NA_integer_ else which.max(r))
}

# Índices de una solución bifactor estandarizada. L: cargas (ítems x factores);
# gen, spec: columnas de los generales y de los específicos; Phi: correlaciones
# entre factores (por defecto, ortogonales); Theta: covarianzas de los errores;
# gen_items: lista con los ítems de cada general (por defecto, todos);
# spec_items: los de cada específico (por defecto, por su carga principal).
bifactor_indices <- function(L, gen, spec, Theta, Phi = diag(ncol(L)), gen_items = NULL, spec_items = NULL) {
  p <- nrow(L)
  C <- L %*% Phi %*% t(L)
  Sigma <- C + Theta
  if (is.null(gen_items)) gen_items <- lapply(gen, function(g) which(abs(L[, g]) > 1e-8))
  if (is.null(spec_items)) {
    ms <- main_specific(L, spec)
    spec_items <- lapply(seq_along(spec), function(j) which(ms == j))
  }
  tot <- function(M, ix) sum(M[ix, ix, drop = FALSE])
  fd <- tryCatch(fdi2(L, Phi, Theta), error = function(e) rep(NA_real_, ncol(L)))
  rows <- list()
  for (j in seq_along(gen)) {
    g <- gen[j]; ix <- gen_items[[j]]
    v <- tot(Sigma, ix)
    lam <- L[ix, , drop = FALSE]
    common <- sum(lam^2)
    rows[[length(rows) + 1]] <- data.frame(
      factor = colnames(L)[g], type = "general", n_items = length(ix),
      omega = tot(C, ix) / v, omega_h = sum(L[ix, g])^2 / v,
      ecv = sum(L[ix, g]^2) / common,
      h = hancock_h(L[ix, g]), fdi = fd[g], stringsAsFactors = FALSE)
  }
  for (j in seq_along(spec)) {
    s <- spec[j]; ix <- spec_items[[j]]
    if (!length(ix)) {
      rows[[length(rows) + 1]] <- data.frame(factor = colnames(L)[s], type = "specific", n_items = 0, omega = NA, omega_h = NA,
                                             ecv = NA, h = hancock_h(L[abs(L[, s]) > 1e-8, s]), fdi = fd[s], stringsAsFactors = FALSE)
      next
    }
    v <- tot(Sigma, ix)
    gl <- L[ix, gen, drop = FALSE]
    rows[[length(rows) + 1]] <- data.frame(
      factor = colnames(L)[s], type = "specific", n_items = length(ix),
      omega = tot(C, ix) / v, omega_h = sum(L[ix, s])^2 / v,
      ecv = sum(L[ix, s]^2) / (sum(L[ix, s]^2) + sum(gl^2)),
      h = hancock_h(L[abs(L[, s]) > 1e-8, s]), fdi = fd[s], stringsAsFactors = FALSE)
  }
  tab <- do.call(rbind, rows)
  iecv <- rowSums(L[, gen, drop = FALSE]^2) / rowSums(L^2)
  ms <- main_specific(L, spec)
  puc <- if (length(gen) == 1 && !anyNA(ms)) {
    pairs <- p * (p - 1) / 2
    within <- sum(vapply(unique(ms), function(s) { n <- sum(ms == s); n * (n - 1) / 2 }, 0))
    (pairs - within) / pairs
  } else NA_real_
  ecv_total <- sum(L[, gen]^2) / sum(L^2)
  list(table = tab, iecv = iecv, puc = puc, ecv = ecv_total, main = ms)
}

# Sesgo relativo medio de las cargas (ARPB): cargas del modelo unidimensional
# frente a las del general.
arpb <- function(lambda_uni, lambda_gen) {
  ok <- abs(lambda_gen) > 1e-8
  mean(abs(lambda_uni[ok] - lambda_gen[ok]) / abs(lambda_gen[ok]))
}

# Schmid-Leiman de un modelo de segundo orden: L1 (ítems x primer orden), Gam
# (primer orden x segundo orden), Phi2 (correlaciones entre los de segundo
# orden). Devuelve las cargas en los de segundo orden (generales) y en los de
# primer orden residualizados (específicos).
higher_to_bifactor <- function(L1, Gam, Phi2 = diag(ncol(Gam))) {
  comm <- rowSums((Gam %*% Phi2) * Gam)
  G <- L1 %*% Gam
  S <- sweep(L1, 2, sqrt(pmax(1 - comm, 0)), "*")
  A <- cbind(G, S)
  colnames(A) <- c(colnames(Gam), colnames(L1))
  Phi <- diag(ncol(A)); q <- ncol(Gam)
  Phi[seq_len(q), seq_len(q)] <- Phi2
  list(loadings = A, Phi = Phi, gen = seq_len(q), spec = q + seq_len(ncol(L1)))
}

# Sintaxis del AFC bifactor: generales G1, G2... (con sus ítems) y
# específicos F1, F2...; todos ortogonales salvo, si se pide, los generales
# entre sí. Devuelve las líneas y los alias de los factores en orden.
bifactor_syntax <- function(alias, ggroups, groups, errors, generals_cor = FALSE) {
  gl <- paste0("G", seq_along(ggroups)); fl <- paste0("F", seq_along(groups))
  lines <- c(vapply(seq_along(ggroups), function(g) paste0(gl[g], " =~ ", paste(alias[ggroups[[g]]], collapse = " + ")), ""),
             vapply(seq_along(groups), function(f) paste0(fl[f], " =~ ", paste(alias[groups[[f]]], collapse = " + ")), ""))
  lat <- c(gl, fl)
  if (length(lat) > 1) {
    pr <- utils::combn(lat, 2)
    both_g <- pr[1, ] %in% gl & pr[2, ] %in% gl
    orth <- if (generals_cor) !both_g else rep(TRUE, ncol(pr))
    if (any(orth)) lines <- c(lines, paste0(pr[1, orth], " ~~ 0*", pr[2, orth]))
  }
  if (nrow(errors)) lines <- c(lines, paste(alias[errors[, 1]], "~~", alias[errors[, 2]]))
  list(lines = lines, latents = lat)
}

# Factores de segundo orden H1, H2... sobre los de primer orden F1, F2...;
# con dos factores de primer orden, sus cargas se igualan (etiqueta eq<h>).
higher_syntax <- function(hgroups) {
  vapply(seq_along(hgroups), function(h) {
    f <- paste0("F", hgroups[[h]])
    if (length(f) == 2) f <- paste0("eq", h, "*", f)
    paste0("H", h, " =~ ", paste(f, collapse = " + "))
  }, "")
}

# Modelo de segundo orden estimado: cargas de primer orden, correlaciones
# implicadas entre los factores de primer orden, cargas de segundo orden
# (estandarizadas) y correlaciones entre los de segundo orden.
higher_extract <- function(fit, fx, first, second) {
  std <- lavaan::lavInspect(fit, "std")
  lvn <- colnames(std$lambda)
  fi <- match(first, lvn)
  sg <- fx$sign[fi]
  cl <- unclass(lavaan::lavInspect(fit, "cor.lv")); cv <- unclass(lavaan::lavInspect(fit, "cov.lv"))
  Gam <- unclass(std$beta)[first, second, drop = FALSE] * sg
  hs <- ifelse(colSums(Gam) < 0, -1, 1)
  Gam <- sweep(Gam, 2, hs, "*")
  fx$L <- fx$L[, fi, drop = FALSE]; fx$Lu <- fx$Lu[, fi, drop = FALSE]
  fx$Phi <- cl[first, first, drop = FALSE] * outer(sg, sg)
  fx$Phi_u <- cv[first, first, drop = FALSE] * outer(sg, sg)
  fx$Phi2 <- cl[second, second, drop = FALSE] * outer(hs, hs)
  fx$Gam <- Gam
  fx$sign <- sg
  fx
}

# Cargas del modelo unidimensional (para el ARPB), por ítem.
fa_unidimensional <- function(model, alias, items, model_items, inames, fit_lavaan, errors) {
  a <- alias[match(model_items, items)]
  syn <- if (model == "efa") paste(fa_syntax("efa", a, 1, NULL, matrix(integer(0), 0, 2)), collapse = "\n")
         else paste0("U =~ ", paste(a, collapse = " + "))
  r <- tryCatch(if (model == "efa") fit_lavaan(syn, fa_rotation("none")) else fit_lavaan(syn), error = function(e) NULL)
  if (is.null(r)) return(NULL)
  l <- unclass(lavaan::lavInspect(r$fit, "std")$lambda)[, 1]
  if (sum(l) < 0) l <- -l
  stats::setNames(l, unname(inames[names(l)]))
}

# Ajuste de las otras estructuras con los mismos ítems y factores (AFC).
fa_compare_structures <- function(structure, alias, items, groups, errors, fit_lavaan, lang) {
  T <- function(es, en) if (lang == "es") es else en
  used <- sort(unique(unlist(groups)))
  k <- length(groups)
  cand <- list(
    corr = list(label = T("Factores correlacionados", "Correlated factors"),
                syntax = fa_syntax("cfa", alias, k, groups, errors)),
    bifactor = list(label = T("Bifactor (un general)", "Bifactor (one general)"),
                    syntax = bifactor_syntax(alias, list(used), groups, errors)$lines),
    higher = if (k >= 2) list(label = T("Segundo orden (uno)", "Second order (one)"),
                              syntax = c(fa_syntax("cfa", alias, k, groups, errors), higher_syntax(list(seq_len(k))))))
  cand <- cand[setdiff(names(cand), structure)]
  cand <- Filter(Negate(is.null), cand)
  rows <- list(); failed <- character(0)
  for (c in cand) {
    r <- tryCatch(fit_lavaan(paste(c$syntax, collapse = "\n")), error = function(e) NULL)
    if (is.null(r) || !isTRUE(lavaan::lavInspect(r$fit, "converged"))) { failed <- c(failed, c$label); next }
    rows[[length(rows) + 1]] <- list(label = c$label, fm = lavaan::fitMeasures(r$fit))
  }
  notes <- c(T("Comparaci\u00f3n con las otras estructuras, con los mismos \u00edtems y factores. El modelo de segundo orden est\u00e1 anidado en el de factores correlacionados y en el bifactor (Yung et al., 1999).",
               "Comparison with the other structures, with the same items and factors. The second-order model is nested in the correlated-factors and bifactor models (Yung et al., 1999)."),
             if (length(failed)) T(paste0("No convergieron: ", paste(failed, collapse = ", "), "."), paste0("Did not converge: ", paste(failed, collapse = ", "), ".")))
  list(rows = rows, notes = notes)
}

# Tablas del bifactor y del segundo orden: cargas de segundo orden, solución de
# Schmid-Leiman e índices bifactor.
fa_structure_output <- function(bif, fx, structure, model, options, s, lang, categorical, arpb_fit) {
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) format_number(x, d, lang, leading_zero = lead)
  out <- list()
  L <- bif$L
  if (isTRUE(bif$higher)) {
    Gam <- bif$gamma
    res <- 1 - rowSums((Gam %*% bif$Phi2) * Gam)
    gt <- data.frame(factor = rownames(Gam), stringsAsFactors = FALSE)
    for (j in seq_len(ncol(Gam))) gt[[paste0("h", j)]] <- Gam[, j]
    gt$res <- res
    attr(gt, "values") <- gt
    out[[length(out) + 1]] <- result_table(gt, c(list(res_col("factor", T("Factor de primer orden", "First-order factor"), "text")),
                                                 lapply(seq_len(ncol(Gam)), function(j) res_col(paste0("h", j), colnames(Gam)[j], "number_nolead")),
                                                 list(res_col("res", T("Varianza residual", "Residual variance"), "number_nolead"))),
      title = T("Cargas de segundo orden", "Second-order loadings"),
      notes = c(T("Soluci\u00f3n estandarizada. Varianza residual: la del factor de primer orden que no explica el de segundo orden.",
                  "Standardized solution. Residual variance: that of the first-order factor not explained by the second-order one."),
                if (model == "efa") T("AFE: factor de segundo orden extra\u00eddo de las correlaciones entre los factores de primer orden (m\u00ednimos residuos).",
                                      "EFA: second-order factor extracted from the correlations among the first-order factors (minimum residual)."),
                if (ncol(Gam) > 1) T(paste0("Correlaciones entre los factores de segundo orden: ",
                                            paste(fnum(bif$Phi2[upper.tri(bif$Phi2)], lead = FALSE), collapse = ", "), "."),
                                     paste0("Correlations among the second-order factors: ",
                                            paste(fnum(bif$Phi2[upper.tri(bif$Phi2)], lead = FALSE), collapse = ", "), "."))))
    st <- data.frame(item = rownames(L), stringsAsFactors = FALSE)
    for (j in seq_len(ncol(L))) st[[paste0("f", j)]] <- L[, j]
    attr(st, "values") <- st
    out[[length(out) + 1]] <- result_table(st, c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
                                                 lapply(seq_len(ncol(L)), function(j) res_col(paste0("f", j), colnames(L)[j], "number_nolead",
                                                                                              heat = isTRUE(options$color)))),
      title = T("Soluci\u00f3n de Schmid-Leiman", "Schmid-Leiman solution"),
      notes = T(paste("Cargas en los factores de segundo orden (generales) y en los de primer orden residualizados (espec\u00edficos), ortogonales",
                      "(Schmid y Leiman, 1957). Reproducen la misma matriz que el modelo de segundo orden."),
                paste("Loadings on the second-order (general) factors and on the residualized first-order (specific) factors, orthogonal",
                      "(Schmid and Leiman, 1957). They reproduce the same matrix as the second-order model.")))
  }
  if (isTRUE(options$bf_indices) || isTRUE(options$bf_iecv) || isTRUE(options$bf_arpb)) {
    bi <- tryCatch(bifactor_indices(L, bif$gen, bif$spec, bif$Theta, bif$Phi, bif$gen_items, bif$spec_items), error = function(e) NULL)
    if (is.null(bi)) return(c(out, list(note(T("No se pudieron calcular los \u00edndices bifactor.", "The bifactor indices could not be computed.")))))
    if (isTRUE(options$bf_indices)) {
      tb <- bi$table
      tb$type <- ifelse(tb$type == "general", if (isTRUE(bif$higher)) T("Segundo orden", "Second order") else T("General", "General"),
                        if (isTRUE(bif$higher)) T("Primer orden (residual)", "First order (residual)") else T("Espec\u00edfico", "Specific"))
      attr(tb, "values") <- tb
      out[[length(out) + 1]] <- result_table(tb, list(
        res_col("factor", T("Factor", "Factor"), "text"), res_col("type", T("Tipo", "Type"), "text"), res_col("n_items", T("\u00cdtems", "Items"), "integer"),
        res_col("omega", "\u03c9", "number_nolead"), res_col("omega_h", T("\u03c9h / \u03c9hs", "\u03c9h / \u03c9hs"), "number_nolead"),
        res_col("ecv", "ECV", "number_nolead"), res_col("h", "*H*", "number_nolead"), res_col("fdi", "FDI\u00b2", "number_nolead")),
        title = T("\u00cdndices bifactor", "Bifactor indices"),
        notes = c(T(paste("\u03c9: fiabilidad de la puntuaci\u00f3n suma de los \u00edtems del factor; \u03c9h (general) y \u03c9hs (espec\u00edficos): la parte",
                          "debida solo a ese factor. ECV: proporci\u00f3n de la varianza com\u00fan de esos \u00edtems que explica el factor.",
                          "*H*: replicabilidad del factor; FDI\u00b2: fiabilidad de su puntuaci\u00f3n factorial (Rodriguez et al., 2016)."),
                    paste("\u03c9: reliability of the sum score of the factor's items; \u03c9h (general) and \u03c9hs (specific): the part due",
                          "to that factor alone. ECV: proportion of those items' common variance explained by the factor.",
                          "*H*: replicability of the factor; FDI\u00b2: reliability of its factor score (Rodriguez et al., 2016).")),
                  T("\u00cdtems de cada espec\u00edfico: los suyos (en el AFE, los que cargan m\u00e1s en \u00e9l).",
                    "Items of each specific factor: its own (in EFA, those that load most on it)."),
                  if (length(bif$gen) == 1) T(sprintf("ECV del general: %s; PUC: %s.", fnum(bi$ecv, lead = FALSE), if (is.na(bi$puc)) "\u2014" else fnum(bi$puc, lead = FALSE)),
                                              sprintf("ECV of the general factor: %s; PUC: %s.", fnum(bi$ecv, lead = FALSE), if (is.na(bi$puc)) "\u2014" else fnum(bi$puc, lead = FALSE))),
                  if (categorical) T("Con \u00edtems ordinales, los \u00edndices se refieren a las variables de respuesta latentes.",
                                     "With ordinal items, the indices refer to the latent response variables.")))
    }
    if (isTRUE(options$bf_iecv)) {
      it <- data.frame(item = rownames(L), iecv = bi$iecv, stringsAsFactors = FALSE)
      attr(it, "values") <- it
      out[[length(out) + 1]] <- result_table(it, list(res_col("item", T("\u00cdtem", "Item"), "text"), res_col("iecv", "I-ECV", "number_nolead")),
        title = T("I-ECV de cada \u00edtem", "I-ECV of each item"),
        notes = T("Proporci\u00f3n de la varianza com\u00fan del \u00edtem que explica el factor general (o los de segundo orden).",
                  "Proportion of the item's common variance explained by the general (or second-order) factor."))
    }
    if (isTRUE(options$bf_arpb)) {
      if (length(bif$gen) != 1) {
        out[[length(out) + 1]] <- note(T("El ARPB se calcula con un solo factor general.", "ARPB is computed with a single general factor."))
      } else {
        lu <- arpb_fit()
        if (is.null(lu)) {
          out[[length(out) + 1]] <- note(T("No se pudo estimar el modelo unidimensional para el ARPB.", "The unidimensional model for ARPB could not be fitted."))
        } else {
          lg <- L[, bif$gen]; ok <- names(lu) %in% names(lg)
          v <- arpb(lu[ok], lg[names(lu)[ok]])
          out[[length(out) + 1]] <- note(T(sprintf(paste("ARPB (sesgo relativo medio de las cargas): %s. Diferencia media, en proporci\u00f3n, entre las cargas",
                                                         "de un modelo unidimensional y las del general (Rodriguez et al., 2016)."), fnum(v, lead = FALSE)),
                                           sprintf(paste("ARPB (average relative parameter bias): %s. Mean proportional difference between the loadings of a",
                                                         "unidimensional model and those of the general factor (Rodriguez et al., 2016)."), fnum(v, lead = FALSE))))
        }
      }
    }
  }
  out
}
