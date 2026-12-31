# Motor del ANOVA ----------------------------------------------------------------------
#
# Modelo lineal multivariante Y = X B + E, donde Y (n x k) son las medidas
# repetidas (k = 1 sin factores intra) y X el diseño entre-sujetos (factores
# con contrastes de suma cero y covariables centradas).
#
# - Efectos entre-sujetos: modelo univariante de Y 1/sqrt(k).
# - Efectos intra-sujetos: para cada término intra W, Y C_W con C_W una base
#   ortonormal de sus contrastes (producto de Kronecker de contr.poly y
#   vectores constantes); SC = traza de la matriz SSCP de la hipótesis.
# - SC de tipo III (Wald sobre los coeficientes), II (comparación de modelos
#   respetando la marginalidad) o I (secuencial), como car::Anova.
# - Esfericidad: Mauchly, épsilon de Greenhouse-Geisser y de Huynh-Feldt
#   (corrección de Lecoutre), como stats::mauchly.test y anova.mlm.
# - Medias marginales estimadas y sus contrastes con la matriz de covarianzas
#   del modelo multivariante (como emmeans con modelos mlm): los términos
#   intra usan la covarianza residual de las medidas y gl = gl del error.

# Factores intra-sujetos ------------------------------------------------------

# "tiempo(pre, post); tarea(A, B)" o "tiempo 3; tarea 2". Vacío: un factor con
# un nivel por columna.
# Las opciones guardan los factores por su nombre. El de por defecto («Medida»
# o «Measure») depende del idioma: el que venga de la interfaz, o de un proyecto
# hecho en el otro idioma, se pasa al del análisis. Lo que ya no existe se quita.
match_factor_options <- function(options, factors, default_name) {
  if (default_name %in% factors)
    for (o in c("contrast_factors", "posthoc_terms", "se_factors", "plot_x", "plot_lines", "plot_panels")) {
      x <- options[[o]]
      if (length(x)) options[[o]] <- unique(ifelse(x %in% c("Medida", "Measure") & !(x %in% factors), default_name, x))
    }
  options
}

parse_within <- function(text, columns, default_name = "Medida") {
  text <- trimws(if (is.null(text)) "" else text)
  if (!nzchar(text)) return(list(list(name = default_name, levels = columns)))
  parts <- trimws(strsplit(text, ";", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  lapply(parts, function(p) {
    m <- regmatches(p, regexec("^(.+?)\\s*\\((.*)\\)\\s*$", p))[[1]]
    if (length(m)) {
      lv <- trimws(strsplit(m[3], ",", fixed = TRUE)[[1]])
      return(list(name = trimws(m[2]), levels = lv[nzchar(lv)]))
    }
    m <- regmatches(p, regexec("^(.+?)\\s+(\\d+)$", p))[[1]]
    if (length(m)) {
      return(list(name = trimws(m[2]), levels = paste0(trimws(m[2]), seq_len(as.integer(m[3])))))
    }
    stop(structure(class = c("comet_within_syntax", "error", "condition"),
                   list(message = p, call = NULL)))
  })
}

# Celdas intra (el último factor cambia más rápido).
within_cells <- function(within) {
  if (!length(within)) return(data.frame(row.names = 1L))
  g <- expand.grid(rev(lapply(within, function(f) factor(f$levels, levels = f$levels))),
                   KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  g <- g[rev(seq_along(within))]
  names(g) <- vapply(within, `[[`, "", "name")
  g
}

# Base ortonormal de los contrastes de un término intra (subconjunto de factores).
within_contrasts <- function(within, term) {
  mats <- lapply(seq_along(within), function(i) {
    l <- length(within[[i]]$levels)
    if (i %in% term) stats::contr.poly(l) else matrix(1 / sqrt(l), l, 1)
  })
  Reduce(kronecker, mats)
}

# Todos los subconjuntos no vacíos (por tamaño y orden).
all_subsets <- function(m) {
  unlist(lapply(seq_len(m), function(s) utils::combn(m, s, simplify = FALSE)), recursive = FALSE)
}

# Ajuste ------------------------------------------------------------------------

# (X'X)⁻¹ con las columnas reescaladas: covariables en unidades muy grandes o
# muy pequeñas no la hacen numéricamente singular.
xtx_inv <- function(X) {
  s <- sqrt(colSums(X^2))
  s[s == 0] <- 1
  solve(crossprod(sweep(X, 2, s, "/"))) / outer(s, s)
}

anova_model <- function(Y, frame, between, covariates, within) {
  bq <- function(x) if (length(x)) paste0("`", x, "`") else character(0)
  rhs <- c(bq(covariates), if (length(between)) paste(bq(between), collapse = " * "))
  tt <- stats::terms(stats::as.formula(paste("~", if (length(rhs)) paste(rhs, collapse = " + ") else "1")))
  contr <- stats::setNames(rep(list("contr.sum"), length(between)), between)
  X <- stats::model.matrix(tt, frame, contrasts.arg = if (length(between)) contr else NULL)
  if (qr(X)$rank < ncol(X)) stop(structure(class = c("comet_anova_rank", "error", "condition"),
                                            list(message = "rank", call = NULL)))
  n <- nrow(X)
  df_e <- n - ncol(X)
  if (df_e < 1) stop(structure(class = c("comet_anova_df", "error", "condition"), list(message = "df", call = NULL)))
  XtXi <- xtx_inv(X)
  B <- XtXi %*% crossprod(X, Y)
  E <- crossprod(Y - X %*% B)
  list(Y = Y, X = X, tt = tt, assign = attr(X, "assign"), labels = attr(tt, "term.labels"),
       factors = attr(tt, "factors"), contrasts = contr, frame = frame, between = between,
       covariates = covariates, within = within, cells = within_cells(within),
       XtXi = XtXi, B = B, E = E, df_e = df_e, n = n)
}

# Matrices SSCP de la hipótesis de cada término (0 = intersección) para Ym.
term_sscp <- function(m, Ym, type) {
  X <- m$X; assign <- m$assign
  B <- m$XtXi %*% crossprod(X, Ym)
  E <- crossprod(Ym - X %*% B)
  rss <- function(cols) {
    if (!length(cols)) return(crossprod(Ym))
    crossprod(qr.resid(qr(X[, cols, drop = FALSE]), Ym))
  }
  fac <- m$factors
  contains <- function(u, t) u != t && all((fac[, t] > 0) <= (fac[, u] > 0))
  H <- lapply(c(0, seq_along(m$labels)), function(t) {
    if (type == 3 || (type == 2 && t == 0)) {
      cols <- which(assign == t)
      L <- diag(ncol(X))[cols, , drop = FALSE]
      LB <- L %*% B
      crossprod(LB, solve(L %*% m$XtXi %*% t(L), LB))
    } else if (type == 1) {
      rss(which(assign < t)) - rss(which(assign <= t))
    } else {
      keep <- c(0, Filter(function(u) u != t && !contains(u, t), seq_along(m$labels)))
      rss(which(assign %in% keep)) - rss(which(assign %in% c(keep, t)))
    }
  })
  list(H = H, E = E, df = c(1, vapply(seq_along(m$labels), function(t) sum(assign == t), 0)))
}

# Esfericidad a partir de la SSCP residual de los contrastes ortonormales.
sphericity <- function(E, df_e) {
  q <- ncol(E)
  if (q < 2) return(list(gg = 1, hf = 1, W = NA_real_, chisq = NA_real_, df = NA_real_, p = NA_real_))
  lambda <- Re(eigen(E, only.values = TRUE)$values)
  gg <- sum(lambda)^2 / sum(lambda^2) / q
  hf <- min(1, ((df_e + 1) * q * gg - 2) / (q * (df_e - q * gg)))
  W <- chisq <- p <- f <- NA_real_
  if (df_e >= q && all(lambda > 0)) {
    logW <- log(det(E)) - q * log(sum(diag(E)) / q)
    rho <- 1 - (2 * q^2 + q + 2) / (6 * q * df_e)
    w2 <- (q + 2) * (q - 1) * (q - 2) * (2 * q^3 + 6 * q^2 + 3 * q + 2) / (288 * (df_e * q * rho)^2)
    chisq <- -df_e * rho * logW
    f <- q * (q + 1) / 2 - 1
    p1 <- stats::pchisq(chisq, f, lower.tail = FALSE)
    p2 <- stats::pchisq(chisq, f + 4, lower.tail = FALSE)
    W <- exp(logW); p <- p1 + w2 * (p2 - p1)
  }
  list(gg = gg, hf = hf, W = W, chisq = chisq, df = f, p = p)
}

# Tabla ANOVA: lista de estratos (entre-sujetos y uno por término intra).
anova_tables <- function(m, type) {
  k <- ncol(m$Y)
  term_names <- vapply(m$labels, function(l) gsub("`", "", gsub(":", " \u00d7 ", l, fixed = TRUE)), "")
  # Entre-sujetos
  yb <- m$Y %*% rep(1 / sqrt(k), k)
  s <- term_sscp(m, yb, type)
  between <- data.frame(effect = term_names, ss = vapply(s$H[-1], function(h) h[1, 1], 0), df = s$df[-1],
                        stringsAsFactors = FALSE)
  strata <- list(list(name = "between", rows = between, ss_e = s$E[1, 1], df_e = m$df_e, q = 1,
                      sph = sphericity(matrix(1), m$df_e)))
  # Intra-sujetos
  if (length(m$within)) {
    wnames <- vapply(m$within, `[[`, "", "name")
    for (w in all_subsets(length(m$within))) {
      C <- within_contrasts(m$within, w)
      q <- ncol(C)
      s <- term_sscp(m, m$Y %*% C, type)
      wl <- paste(wnames[w], collapse = " \u00d7 ")
      rows <- data.frame(effect = c(wl, if (length(term_names)) paste(term_names, wl, sep = " \u00d7 ")),
                         ss = vapply(s$H, function(h) sum(diag(h)), 0), df = s$df * q, stringsAsFactors = FALSE)
      strata[[length(strata) + 1]] <- list(name = wl, rows = rows, ss_e = sum(diag(s$E)), df_e = m$df_e * q, q = q,
                                           sph = sphericity(s$E, m$df_e), within = w)
    }
  }
  for (i in seq_along(strata)) {
    st <- strata[[i]]
    r <- st$rows
    ms_e <- st$ss_e / st$df_e
    r$ms <- r$ss / r$df
    r$F <- r$ms / ms_e
    r$p <- stats::pf(r$F, r$df, st$df_e, lower.tail = FALSE)
    r$df_e <- rep(st$df_e, nrow(r))
    strata[[i]]$rows <- r
    strata[[i]]$ms_e <- ms_e
  }
  strata
}

# Tamaños del efecto (como effectsize para aov y aovlist) -----------------------

anova_effect_sizes <- function(strata, n, observed = character(0)) {
  all_rows <- do.call(rbind, lapply(strata, function(s) s$rows))
  ss_res <- vapply(strata, `[[`, 0, "ss_e")
  ss_total <- sum(all_rows$ss) + sum(ss_res)
  subj <- strata[[1]]
  rm <- length(strata) > 1
  obs <- vapply(strsplit(all_rows$effect, " \u00d7 ", fixed = TRUE), function(parts) any(parts %in% observed), TRUE)
  obs_ss <- sum(all_rows$ss[obs])
  out <- lapply(seq_along(strata), function(i) {
    s <- strata[[i]]; r <- s$rows
    within <- i > 1
    eta2 <- r$ss / ss_total
    eta2p <- r$ss / (r$ss + s$ss_e)
    obs_i <- obs[match(r$effect, all_rows$effect)]
    eta2g <- r$ss / (r$ss + sum(ss_res) + obs_ss - r$ss * obs_i)
    # Denominadores de ω² escritos como SS_efecto + D (para el IC, ver es_ci()).
    if (rm) {
      D2 <- ss_total - r$ss + subj$ms_e
      Dp <- within * s$ss_e + subj$ss_e + subj$ms_e
    } else {
      D2 <- ss_total - r$ss + s$ms_e
      Dp <- (n - r$df) * s$ms_e
    }
    omega2 <- pmax(0, (r$ss - r$df * s$ms_e) / (r$ss + D2))
    omega2p <- pmax(0, (r$ss - r$df * s$ms_e) / (r$ss + Dp))
    data.frame(effect = r$effect, F = r$F, df = r$df, df_e = rep(s$df_e, nrow(r)), eta2 = eta2, eta2p = eta2p, eta2g = eta2g,
               omega2 = omega2, omega2p = omega2p, mse = rep(s$ms_e, nrow(r)), D2 = rep_len(D2, nrow(r)), Dp = rep_len(Dp, nrow(r)),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# IC de un tamaño del efecto por la F no centrada (como effectsize::F_to_eta2):
# se invierte la F observada para obtener los límites del parámetro de no
# centralidad (λ) y se convierten a λ / (λ + N). η² y ω² estiman el mismo
# parámetro poblacional, así que, con la F observada, su IC es el mismo; con
# ω² se usa siempre la F observada (sin apaños cuando ω² se trunca en 0).
# IC de un tamaño del efecto por inversión de la *F* no centrada. Con `omega`
# (list(mse, D)), los límites del parámetro de no centralidad se convierten en
# la *F* equivalente, 1 + λ/gl, y esta en ω² con la misma fórmula que la
# estimación puntual: (F − 1) gl MSe / (F gl MSe + D). Así el IC corresponde
# al mismo índice que se estima (también en los diseños de medidas repetidas,
# cuyo ω² incluye la varianza entre sujetos).
es_ci <- function(es, df, df_e, level, F_obs = NULL, omega = NULL) {
  f <- if (!is.null(F_obs) && is.finite(F_obs)) F_obs else {
    es <- max(0, es)
    (es / df) / ((1 - es) / df_e)
  }
  if (!is.finite(f)) return(c(NA_real_, NA_real_))
  bound <- function(p) {
    g <- function(ncp) stats::pf(f, df, df_e, ncp) - p
    g0 <- g(0)
    if (!is.finite(g0)) return(NA_real_)
    if (g0 <= 0) return(0)
    # Con una *F* enorme (ajuste casi perfecto), pf() no centrada no converge.
    tryCatch(suppressWarnings(stats::uniroot(g, c(0, max(10, f * df * 2)), extendInt = "downX", tol = 1e-10)$root),
             error = function(e) NA_real_)
  }
  ncp <- c(bound((1 + level) / 2), bound((1 - level) / 2))
  if (!is.null(omega)) {
    Fb <- 1 + ncp / df
    return(pmax(0, (Fb - 1) * df * omega$mse / (Fb * df * omega$mse + omega$D)))
  }
  ncp / (ncp + df + df_e + 1)
}

# Medias marginales estimadas -------------------------------------------------

# Rejilla de una combinación de factores (entre y/o intra), con los vectores
# L (fila del diseño entre-sujetos promediada) y w (pesos de las celdas intra).
emm_grid <- function(m, factors) {
  bf <- intersect(factors, m$between)
  wnames <- vapply(m$within, `[[`, "", "name")
  wf <- intersect(factors, wnames)
  blev <- lapply(m$between, function(b) levels(m$frame[[b]]))
  names(blev) <- m$between
  # Rejilla completa entre-sujetos (covariables en su media, que es 0).
  full <- if (length(m$between)) expand.grid(blev, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE) else data.frame(row.names = 1L)
  nd <- full
  for (b in m$between) nd[[b]] <- factor(nd[[b]], levels = blev[[b]])
  for (cv in m$covariates) nd[[cv]] <- 0
  if (!nrow(nd)) nd <- data.frame(.x = 0)
  Xg <- stats::model.matrix(m$tt, nd, contrasts.arg = if (length(m$between)) m$contrasts else NULL)
  cells <- m$cells
  k <- ncol(m$Y)
  wlev <- stats::setNames(lapply(m$within[match(wf, wnames)], `[[`, "levels"), wf)
  combos <- expand.grid(c(blev[bf], wlev),
                        KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  combos <- combos[factors]
  if (!length(factors)) combos <- data.frame(row.names = 1L)
  L <- matrix(0, max(1, nrow(combos)), ncol(m$X))
  W <- matrix(0, k, max(1, nrow(combos)))
  for (i in seq_len(max(1, nrow(combos)))) {
    rows <- rep(TRUE, max(1, nrow(full)))
    for (b in bf) rows <- rows & full[[b]] == combos[[b]][i]
    L[i, ] <- colMeans(Xg[rows, , drop = FALSE])
    cl <- rep(TRUE, k)
    for (f in wf) cl <- cl & cells[[f]] == combos[[f]][i]
    W[, i] <- cl / sum(cl)
  }
  list(combos = combos, L = L, W = W)
}

emm_estimates <- function(m, grid) {
  est <- vapply(seq_len(nrow(grid$L)), function(i) drop(grid$L[i, , drop = FALSE] %*% m$B %*% grid$W[, i]), 0)
  Sigma <- m$E / m$df_e
  V <- (grid$L %*% m$XtXi %*% t(grid$L)) * (t(grid$W) %*% Sigma %*% grid$W)
  list(est = est, V = V, df = m$df_e)
}

# Contrastes lineales (filas de Cmat) sobre unas medias marginales.
emm_contrast <- function(e, Cmat) {
  est <- drop(Cmat %*% e$est)
  se <- sqrt(pmax(0, diag(Cmat %*% e$V %*% t(Cmat))))
  t <- est / se
  data.frame(est = est, se = se, t = t, df = e$df, p = 2 * stats::pt(abs(t), e$df, lower.tail = FALSE))
}

# F conjunta de un conjunto de contrastes.
emm_joint <- function(e, Cmat) {
  est <- Cmat %*% e$est
  V <- Cmat %*% e$V %*% t(Cmat)
  q <- qr(V)$rank
  F <- drop(t(est) %*% MASS_ginv(V) %*% est) / q
  list(F = F, df1 = q, df2 = e$df, p = stats::pf(F, q, e$df, lower.tail = FALSE))
}

# Inversa generalizada (Moore-Penrose) sin dependencias.
MASS_ginv <- function(X, tol = sqrt(.Machine$double.eps)) {
  s <- svd(X)
  pos <- s$d > max(tol * s$d[1L], 0)
  if (!any(pos)) return(array(0, dim(X)[2L:1L]))
  s$v[, pos, drop = FALSE] %*% ((1 / s$d[pos]) * t(s$u[, pos, drop = FALSE]))
}

# Todas las parejas de niveles: matriz de contrastes y etiquetas.
pairwise_matrix <- function(labels) {
  m <- length(labels)
  pr <- utils::combn(m, 2)
  C <- matrix(0, ncol(pr), m)
  C[cbind(seq_len(ncol(pr)), pr[1, ])] <- 1
  C[cbind(seq_len(ncol(pr)), pr[2, ])] <- -1
  list(C = C, i = pr[1, ], j = pr[2, ], label = paste(labels[pr[1, ]], "\u2212", labels[pr[2, ]]))
}

# Ajustes de p de una familia de comparaciones por parejas de m medias.
adjust_p <- function(t, df, p, m, method) {
  switch(method,
    none = p,
    tukey = stats::ptukey(abs(t) * sqrt(2), m, df, lower.tail = FALSE),
    scheffe = stats::pf(t^2 / (m - 1), m - 1, df, lower.tail = FALSE),
    bonferroni = stats::p.adjust(p, "bonferroni"),
    holm = stats::p.adjust(p, "holm"),
    bh = stats::p.adjust(p, "BH"),
    by = stats::p.adjust(p, "BY"))
}

# Nombre de cada corrección.
adjust_name <- function(method, lang = "es") {
  c(tukey = "Tukey", bonferroni = "Bonferroni", holm = "Holm", scheffe = "Scheff\u00e9",
    bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
    none = if (lang == "es") "sin corregir" else "uncorrected")[[method]]
}

# Correcciones de la tasa de falsos descubrimientos: sin IC simultáneos.
fdr_method <- function(method) method %in% c("bh", "by")

# Nombre de cada corrección para stats::p.adjust.
padj_method <- function(method) c(bonferroni = "bonferroni", holm = "holm", bh = "BH", by = "BY", none = "none")[[method]]

# Valor crítico para IC ajustados.
adjust_crit <- function(level, df, m, n_comp, method) {
  switch(method,
    tukey = stats::qtukey(level, m, df) / sqrt(2),
    scheffe = sqrt((m - 1) * stats::qf(level, m - 1, df)),
    bonferroni = , holm = stats::qt(1 - (1 - level) / (2 * n_comp), df),
    stats::qt((1 + level) / 2, df))
}

# Pesos de los contrastes planificados sobre m niveles.
contrast_weights <- function(type, labels, lang = "es") {
  m <- length(labels)
  T <- function(es, en) if (lang == "es") es else en
  mean_of <- function(idx) paste0(T("media(", "mean("), paste(labels[idx], collapse = ", "), ")")
  rows <- list(); lab <- character(0)
  add <- function(w, l) { rows[[length(rows) + 1]] <<- w; lab <<- c(lab, l) }
  switch(type,
    deviation = for (i in seq_len(m - 1)) { w <- rep(-1 / m, m); w[i] <- w[i] + 1; add(w, paste(labels[i], "\u2212", T("media global", "grand mean"))) },
    simple = for (i in 2:m) { w <- rep(0, m); w[i] <- 1; w[1] <- -1; add(w, paste(labels[i], "\u2212", labels[1])) },
    difference = for (i in 2:m) { w <- rep(0, m); w[i] <- 1; w[1:(i - 1)] <- -1 / (i - 1); add(w, paste(labels[i], "\u2212", if (i == 2) labels[1] else mean_of(1:(i - 1)))) },
    helmert = for (i in 1:(m - 1)) { w <- rep(0, m); w[i] <- 1; w[(i + 1):m] <- -1 / (m - i); add(w, paste(labels[i], "\u2212", if (i == m - 1) labels[m] else mean_of((i + 1):m))) },
    repeated = for (i in 1:(m - 1)) { w <- rep(0, m); w[i] <- 1; w[i + 1] <- -1; add(w, paste(labels[i], "\u2212", labels[i + 1])) },
    polynomial = {
      P <- stats::contr.poly(m)
      nm <- c(T("Lineal", "Linear"), T("Cuadr\u00e1tico", "Quadratic"), T("C\u00fabico", "Cubic"))
      for (i in seq_len(ncol(P))) add(P[, i], if (i <= 3) nm[i] else T(paste("Grado", i), paste("Degree", i)))
    })
  list(C = do.call(rbind, rows), label = lab)
}

# Pruebas alternativas ----------------------------------------------------------

brown_forsythe_f <- function(y, g) {
  g <- droplevels(as.factor(g))
  n <- tapply(y, g, length); m <- tapply(y, g, mean); v <- tapply(y, g, stats::var)
  N <- sum(n); gm <- mean(y)
  den <- (1 - n / N) * v
  F <- sum(n * (m - gm)^2) / sum(den)
  cc <- den / sum(den)
  df2 <- 1 / sum(cc^2 / (n - 1))
  list(F = F, df1 = length(n) - 1, df2 = df2, p = stats::pf(F, length(n) - 1, df2, lower.tail = FALSE))
}

games_howell <- function(y, g, level) {
  g <- droplevels(as.factor(g))
  lv <- levels(g); m <- length(lv)
  n <- tapply(y, g, length); mu <- tapply(y, g, mean); v <- tapply(y, g, stats::var)
  pw <- pairwise_matrix(lv)
  out <- lapply(seq_along(pw$i), function(r) {
    i <- pw$i[r]; j <- pw$j[r]
    se <- sqrt(v[i] / n[i] + v[j] / n[j])
    df <- (v[i] / n[i] + v[j] / n[j])^2 / ((v[i] / n[i])^2 / (n[i] - 1) + (v[j] / n[j])^2 / (n[j] - 1))
    d <- mu[i] - mu[j]
    t <- d / se
    crit <- stats::qtukey(level, m, df) / sqrt(2)
    data.frame(label = pw$label[r], est = unname(d), se = unname(se), t = unname(t), df = unname(df),
               p = stats::ptukey(abs(unname(t)) * sqrt(2), m, unname(df), lower.tail = FALSE),
               low = unname(d - crit * se), high = unname(d + crit * se))
  })
  do.call(rbind, out)
}

dunn_test <- function(y, g) {
  g <- droplevels(as.factor(g))
  lv <- levels(g)
  r <- rank(y); N <- length(y)
  n <- tapply(r, g, length); rb <- tapply(r, g, mean)
  ties <- table(y); tc <- sum(ties^3 - ties) / (12 * (N - 1))
  pw <- pairwise_matrix(lv)
  z <- (rb[pw$i] - rb[pw$j]) / sqrt((N * (N + 1) / 12 - tc) * (1 / n[pw$i] + 1 / n[pw$j]))
  p <- 2 * stats::pnorm(abs(z), lower.tail = FALSE)
  data.frame(label = pw$label, z = unname(z), p = unname(p),
             p_bonferroni = stats::p.adjust(unname(p), "bonferroni"), p_holm = stats::p.adjust(unname(p), "holm"))
}

# Durbin-Conover tras Friedman (Conover, 1999): Y es n x k (bloques x tratamientos).
conover_friedman <- function(Y, labels) {
  b <- nrow(Y); k <- ncol(Y)
  R <- t(apply(Y, 1, rank))
  Rj <- colSums(R)
  A <- sum(R^2)
  se <- sqrt(2 * (b * A - sum(Rj^2)) / ((b - 1) * (k - 1)))
  pw <- pairwise_matrix(labels)
  t <- (Rj[pw$i] - Rj[pw$j]) / se
  df <- (b - 1) * (k - 1)
  p <- 2 * stats::pt(abs(t), df, lower.tail = FALSE)
  data.frame(label = pw$label, t = unname(t), df = df, p = unname(p),
             p_bonferroni = stats::p.adjust(unname(p), "bonferroni"), p_holm = stats::p.adjust(unname(p), "holm"))
}
