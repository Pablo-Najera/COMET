# Regresión logística ------------------------------------------------------------------------
#
# Un único análisis; el modelo se deduce de la VD: dos categorías → binaria;
# ordinal con más de dos → ordinal (odds proporcionales); nominal con más de
# dos → multinomial. Predictores, interacciones y bloques como en la
# regresión lineal (linreg_design).
#
# Fórmulas y referencias:
# - Binaria: máxima verosimilitud (stats::glm.fit, binomial); B, ET, z de
#   Wald y p como summary(glm). OR = exp(B) con IC de Wald.
# - Ordinal: MASS::polr (logit o probit); umbrales y pendientes.
# - Multinomial: Newton-Raphson del logit multinomial con categoría de
#   referencia; ET de la información observada (como nnet::multinom).
# - Prueba del modelo: χ² de razón de verosimilitudes frente al modelo nulo;
#   cambio entre bloques con la diferencia de −2LL.
# - Pseudo-R²: McFadden, Cox-Snell, Nagelkerke y Tjur (binaria), como
#   performance::r2_*.
# - Hosmer-Lemeshow con deciles de probabilidad (performance::performance_hosmer).
# - Brant (1990): odds proporcionales, comparando las pendientes de los
#   logits binarios acumulados.
# - IC de B, OR y umbrales por verosimilitud perfilada (Venzon y Moolgavkar,
#   1988), como confint() de glm y MASS::polr (los umbrales, programados
#   aquí). IC de Wald como opción.
# - AUC: probabilidad de que un caso con el evento tenga mayor probabilidad
#   pronosticada que uno sin él (ET de DeLong et al., 1988).
# - le Cessie-van Houwelingen: suma de cuadrados de los residuos sin agrupar
#   (Hosmer et al., 1997; como rms::residuals.lrm(type = "gof")).

analysis_logreg <- function() {
  L <- function(es, en) list(es = es, en = en)
  inter_choices <- function(values) {
    p <- unique(c(values$block1, values$block2, values$block3))
    if (length(p) < 2) return(character(0))
    unname(unlist(lapply(2:min(3, length(p)), function(k) apply(utils::combn(p, k), 2, paste, collapse = " \u00d7 "))))
  }
  comet_analysis(
    id = "logreg", menu = "regression", order = 3,
    title = L("Regresi\u00f3n log\u00edstica", "Logistic regression"),
    keywords = kw(c("binaria", "dicotomica", "ordinal", "multinomial", "odds ratio", "razon de ventajas", "pseudo r cuadrado",
                    "nagelkerke", "mcfadden", "hosmer-lemeshow", "tabla de clasificacion", "curva roc", "auc", "odds proporcionales",
                    "brant", "probit"),
                  c("binary", "dichotomous", "ordinal", "multinomial", "odds ratio", "pseudo r squared",
                    "nagelkerke", "mcfadden", "hosmer-lemeshow", "classification table", "roc curve", "auc", "proportional odds",
                    "brant", "probit")),
    options = list(
      opt_section("variables",
        opt_variables("dv", L("Variable dependiente", "Dependent variable"), measures = c("nominal", "ordinal"), multiple = FALSE,
                      help = L(paste("Dos categor\u00edas: regresi\u00f3n binaria. Ordinal con m\u00e1s de dos: ordinal (odds proporcionales).",
                                     "Nominal con m\u00e1s de dos: multinomial."),
                               paste("Two categories: binary regression. Ordinal with more than two: ordinal (proportional odds).",
                                     "Nominal with more than two: multinomial."))),
        opt_variables("block1", L("Predictores", "Predictors"), measures = c("continuous", "nominal", "ordinal"),
                      help = L("Los categ\u00f3ricos entran con codificaci\u00f3n ficticia.", "Categorical predictors enter with dummy coding.")),
        opt_variables("block2", L("Predictores a\u00f1adidos en el bloque 2", "Predictors added in block 2"),
                      measures = c("continuous", "nominal", "ordinal"), required = FALSE),
        opt_variables("block3", L("Predictores a\u00f1adidos en el bloque 3", "Predictors added in block 3"),
                      measures = c("continuous", "nominal", "ordinal"), required = FALSE),
        opt_pick("interactions", L("Interacciones", "Interactions"), of = c("block1", "block2", "block3"), choices = inter_choices,
                 help = L("Cada interacci\u00f3n entra en el bloque de su \u00faltimo componente.",
                          "Each interaction enters in the block of its last component."))
      ),
      opt_section("initial",
        opt_choice("dv_reference", L("Categor\u00eda de referencia de la VD", "Reference category of the DV"),
                   list(first = L("Primera", "First"), last = L("\u00daltima", "Last")),
                   help = L(paste("Binaria: se modela la probabilidad de la otra categor\u00eda (el evento).",
                                  "Multinomial: cada categor\u00eda se compara con la de referencia. No se aplica a la ordinal."),
                            paste("Binary: the probability of the other category (the event) is modeled.",
                                  "Multinomial: each category is compared with the reference. Not used in the ordinal model."))),
        opt_choice("reference", L("Categor\u00eda de referencia de los predictores", "Reference category of predictors"),
                   list(first = L("Primera", "First"), last = L("\u00daltima", "Last"))),
        opt_choice("link", L("Enlace (ordinal)", "Link (ordinal)"), list(logit = "Logit", probit = "Probit")),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_choice("ci_method", L("IC de los coeficientes", "Coefficient CIs"),
                   list(profile = L("Verosimilitud perfilada", "Profile likelihood"), wald = "Wald"),
                   help = L(paste("La verosimilitud perfilada no supone que la distribuci\u00f3n de *B* sea normal y se comporta",
                                  "mejor con muestras peque\u00f1as o efectos grandes; es la de confint() en R."),
                            paste("The profile likelihood does not assume a normal distribution of *B* and behaves better",
                                  "with small samples or large effects; it is the one from confint() in R."))),
        opt_checkbox("center", L("Centrar los predictores cuantitativos", "Center quantitative predictors"), FALSE),
        opt_report()
      ),
      opt_section("assumptions",
        opt_checkbox("hosmer", L("Ajuste de Hosmer-Lemeshow (binaria)", "Hosmer-Lemeshow fit (binary)"), TRUE),
        opt_checkbox("lecessie", L("Ajuste de le Cessie-van Houwelingen (binaria)", "le Cessie-van Houwelingen fit (binary)"), TRUE,
                     help = L(paste("Prueba de la suma de cuadrados de los residuos sin agrupar los casos: no depende de c\u00f3mo se formen",
                                    "los grupos, como Hosmer-Lemeshow, y suele tener m\u00e1s potencia (Hosmer et al., 1997)."),
                              paste("Unweighted sum of squared residuals test without grouping the cases: it does not depend on how",
                                    "groups are formed, as Hosmer-Lemeshow does, and usually has more power (Hosmer et al., 1997)."))),
        opt_checkbox("brant", L("Odds proporcionales: prueba de Brant (ordinal)", "Proportional odds: Brant test (ordinal)"), TRUE),
        opt_checkbox("collinearity", L("Colinealidad (tolerancia y VIF)", "Collinearity (tolerance and VIF)"), TRUE),
        opt_choice("vif_type", L("VIF", "VIF"),
                   list(weighted = L("Ponderado por el modelo", "Weighted by the model"), unweighted = L("Solo entre los predictores", "Among the predictors only")),
                   help = L(paste("Ponderado: cu\u00e1nto aumenta la colinealidad la varianza de cada coeficiente en este modelo (binaria y ordinal).",
                                  "Solo entre los predictores: el de la regresi\u00f3n lineal; el \u00fanico posible en la multinomial."),
                            paste("Weighted: how much collinearity inflates the variance of each coefficient in this model (binary and ordinal).",
                                  "Among the predictors only: that of linear regression; the only one possible in the multinomial model.")),
                   show_if = function(v) isTRUE(v$collinearity))
      ),
      opt_section("effect",
        opt_checkbox("or", L("Razones de ventajas (OR)", "Odds ratios (OR)"), TRUE),
        opt_checkbox("pseudo", L("Pseudo-*R*\u00b2", "Pseudo-*R*\u00b2"), TRUE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
      ),
      opt_section("advanced",
        opt_checkbox("firth", L("Correcci\u00f3n de Firth (binaria)", "Firth's correction (binary)"), FALSE,
                     help = L(paste("M\u00e1xima verosimilitud penalizada (Firth, 1993): estimaciones finitas con separaci\u00f3n completa o casi",
                                    "completa y menos sesgo con muestras peque\u00f1as o eventos raros (Heinze y Schemper, 2002). El ajuste y los",
                                    "IC usan la verosimilitud penalizada, como logistf."),
                              paste("Penalized maximum likelihood (Firth, 1993): finite estimates with complete or quasi-complete separation and",
                                    "less bias with small samples or rare events (Heinze & Schemper, 2002). The fit and the CIs use the",
                                    "penalized likelihood, as logistf does."))),
        opt_checkbox("lrt", L("Pruebas de raz\u00f3n de verosimilitudes de cada predictor", "Likelihood ratio tests of each predictor"), FALSE),
        opt_checkbox("ic", L("AIC y BIC", "AIC and BIC"), FALSE),
        opt_checkbox("all_models", L("Coeficientes de todos los bloques", "Coefficients of all blocks"), FALSE),
        opt_checkbox("classification", L("Tabla de clasificaci\u00f3n", "Classification table"), TRUE),
        opt_number("cutoff", L("Punto de corte (binaria)", "Cut-off (binary)"), 0.5, min = 0.01, max = 0.99, step = 0.05)
      ),
      opt_section("plots",
        opt_checkbox("plot_roc", L("Curva ROC (binaria)", "ROC curve (binary)"), FALSE)
      ),
      opt_section("save",
        opt_checkbox("save_prob", L("Probabilidad pronosticada (binaria: del evento)", "Predicted probability (binary: of the event)"), FALSE),
        opt_checkbox("save_class", L("Categor\u00eda pronosticada", "Predicted category"), FALSE)
      )
    ),
    run = run_logreg,
    conditions = list(
      block3 = function(v) length(v$block2) > 0 || length(v$block3) > 0,
      cutoff = function(v) isTRUE(v$classification),
      brant = function(v) !identical(v$link, "probit"),
      all_models = function(v) length(v$block2) > 0)
  )
}

# Ajustes de los tres modelos ----------------------------------------------------------------

logit_binary_fit <- function(X, y01) {
  f <- suppressWarnings(stats::glm.fit(X, y01, family = stats::binomial()))
  if (!f$converged || f$rank < ncol(X)) return(NULL)
  p <- f$fitted.values
  V <- tryCatch(xtx_inv(X * sqrt(p * (1 - p))), error = function(e) NULL)
  if (is.null(V)) return(NULL)
  ll <- sum(y01 * log(p) + (1 - y01) * log(1 - p))
  list(B = stats::setNames(f$coefficients, colnames(X)), V = V, ll = ll, k = ncol(X) - 1, npar = ncol(X),
       prob = p, n = length(y01), separation = any(p < 1e-8 | p > 1 - 1e-8))
}

multinom_fit <- function(X, y, ref, fix = NULL, start = NULL) {
  lev <- levels(y); others <- setdiff(lev, ref)
  K1 <- length(others); p <- ncol(X); n <- nrow(X)
  Y <- vapply(others, function(l) as.numeric(y == l), numeric(n))
  beta <- if (is.null(start)) matrix(0, p, K1) else start
  # fix = c(índice, valor): parámetro fijado (para el perfil de verosimilitud).
  free <- seq_len(p * K1)
  if (!is.null(fix)) { beta[fix[1]] <- fix[2]; free <- free[-fix[1]] }
  probs <- function(beta) {
    eta <- X %*% beta
    # Máximo de cada fila (para evitar desbordamientos), sin apply(): con
    # muchos casos, apply() por filas era casi todo el tiempo del análisis.
    m <- pmax(0, eta[cbind(seq_len(nrow(eta)), max.col(eta, ties.method = "first"))])
    e <- exp(eta - m)
    e / (exp(-m) + rowSums(e))
  }
  loglik <- function(beta) {
    P <- probs(beta); P0 <- pmax(1 - rowSums(P), 1e-300)
    sum(log(ifelse(y == ref, P0, pmax(rowSums(P * Y), 1e-300))))
  }
  H <- NULL; converged <- FALSE
  ll_cur <- loglik(beta)
  for (it in seq_len(200)) {
    P <- probs(beta)
    grad <- as.vector(crossprod(X, Y - P))
    H <- matrix(0, p * K1, p * K1)
    for (a in seq_len(K1)) for (b in seq_len(K1)) {
      w <- P[, a] * ((a == b) - P[, b])
      H[(a - 1) * p + seq_len(p), (b - 1) * p + seq_len(p)] <- crossprod(X * w, X)
    }
    step <- rep(0, p * K1)
    st <- tryCatch(solve(H[free, free, drop = FALSE], grad[free]), error = function(e) NULL)
    if (is.null(st)) return(NULL)
    step[free] <- st
    # Newton amortiguado: se reduce el paso hasta que la verosimilitud no baje
    # (lejos del máximo, p. ej., en el perfil de verosimilitud).
    h <- 1
    for (k in 0:40) {
      cand <- beta + h * matrix(step, p, K1)
      ll_new <- loglik(cand)
      if (is.finite(ll_new) && ll_new >= ll_cur - 1e-10) break
      h <- h / 2
    }
    beta <- cand; ll_cur <- ll_new
    if (max(abs(h * step)) < 1e-9) { converged <- TRUE; break }
  }
  if (!converged) return(NULL)
  P <- probs(beta)
  P0 <- 1 - rowSums(P)
  pr <- cbind(P0, P)
  colnames(pr) <- c(ref, others)
  obs_p <- ifelse(y == ref, P0, rowSums(P * Y))
  dimnames(beta) <- list(colnames(X), others)
  list(B = beta, V = solve(H), ll = sum(log(obs_p)), k = (ncol(X) - 1) * K1, npar = length(beta), probs = pr[, lev],
       n = n, others = others, separation = any(pr < 1e-8))
}

ordinal_fit <- function(X, y, link) {
  Xp <- X[, -1, drop = FALSE]
  method <- if (link == "probit") "probit" else "logistic"
  f <- tryCatch(suppressWarnings(MASS::polr(y ~ Xp, Hess = TRUE, method = method)), error = function(e) NULL)
  # polr() quita los predictores redundantes: el modelo no es el pedido.
  if (is.null(f) || length(f$coefficients) != ncol(Xp)) return(NULL)
  # La matriz hessiana de polr es la de sus parámetros internos (el primer umbral
  # y los logaritmos de las distancias entre umbrales); vcov() la pasa a umbrales.
  V <- tryCatch(suppressMessages(stats::vcov(f)), error = function(e) NULL)
  if (is.null(V)) return(NULL)
  coefs <- c(f$coefficients, f$zeta)
  names(coefs) <- c(colnames(Xp), names(f$zeta))
  list(B = coefs, V = V, ll = as.numeric(stats::logLik(f)), k = ncol(Xp), npar = length(coefs), probs = f$fitted.values,
       n = length(y), nslope = ncol(Xp), zeta = f$zeta, fit = f)
}

# Log-verosimilitud del modelo ordinal de odds proporcionales (como polr):
# P(Y <= j) = F(zeta_j - X beta).
ordinal_ll <- function(beta, zeta, Xp, yi, link) {
  Fn <- if (link == "probit") stats::pnorm else stats::plogis
  eta <- if (ncol(Xp)) as.numeric(Xp %*% beta) else rep(0, length(yi))
  up <- c(zeta, Inf)[yi]; lo <- c(-Inf, zeta)[yi]
  pr <- Fn(up - eta) - Fn(lo - eta)
  if (any(!is.finite(pr)) || any(pr <= 0)) return(-Inf)
  sum(log(pr))
}

# Perfil de un umbral: se fija zeta_j = b y se maximiza el resto. Los demás
# umbrales se parametrizan como distancias positivas (exp) desde b, de modo
# que siempre quedan ordenados.
ordinal_threshold_llp <- function(X, y, j, link, fit) {
  Xp <- X[, -1, drop = FALSE]; yi <- as.integer(y)
  k <- ncol(Xp); zeta0 <- fit$zeta; J1 <- length(zeta0)
  beta0 <- unname(fit$B[seq_len(k)])
  function(b) {
    lo_idx <- rev(seq_len(j - 1)); hi_idx <- if (j < J1) (j + 1):J1 else integer(0)
    start_gap <- function(idx, from) { g <- abs(diff(c(from, zeta0[idx]))); log(pmax(g, 1e-3)) }
    par0 <- c(beta0, start_gap(lo_idx, b), start_gap(hi_idx, b))
    unpack <- function(par) {
      beta <- par[seq_len(k)]
      lg <- par[k + seq_along(lo_idx)]; hg <- par[k + length(lo_idx) + seq_along(hi_idx)]
      zeta <- numeric(J1); zeta[j] <- b
      if (length(lo_idx)) zeta[lo_idx] <- b - cumsum(exp(lg))
      if (length(hi_idx)) zeta[hi_idx] <- b + cumsum(exp(hg))
      list(beta = beta, zeta = zeta)
    }
    obj <- function(par) { u <- unpack(par); v <- ordinal_ll(u$beta, u$zeta, Xp, yi, link); if (is.finite(v)) -v else 1e10 }
    if (!length(par0)) return(-obj(numeric(0)))
    o <- tryCatch(stats::optim(par0, obj, method = "BFGS", control = list(reltol = 1e-12, maxit = 500)), error = function(e) NULL)
    if (is.null(o) || o$value >= 1e10) NULL else -o$value
  }
}

# IC por verosimilitud perfilada: valores de b con 2 (ll_max − ll_perfil(b)) = χ²_1.
# llp(b) devuelve la log-verosimilitud máxima con el parámetro fijado en b.
profile_ci <- function(llp, est, se, ll_max, level) {
  q <- stats::qchisq(level, 1)
  f <- function(b) { l <- llp(b); if (is.null(l) || !is.finite(l)) NA_real_ else 2 * (ll_max - l) - q }
  side <- function(dir) {
    step <- if (is.finite(se) && se > 0) se else 1
    lo <- est; hi <- est + dir * step
    for (k in seq_len(30)) {
      fv <- f(hi)
      if (is.na(fv)) return(NA_real_)   # no se pudo estimar el perfil: el que llama usa Wald
      if (fv > 0) break
      lo <- hi; step <- step * 2; hi <- est + dir * step
    }
    if (fv <= 0) return(dir * Inf)
    stats::uniroot(f, sort(c(lo, hi)), tol = 1e-9 * max(1, abs(est)))$root
  }
  c(side(-1), side(1))
}

# Regresión logística de Firth (1993): máxima verosimilitud penalizada con
# (1/2) log|X'WX|, que da estimaciones finitas con separación y reduce el
# sesgo con muestras pequeñas (Heinze y Schemper, 2002). Newton con la
# puntuación modificada X'(y - p + h (1/2 - p)), con h la diagonal de la
# matriz sombrero, y reducción del paso a la mitad si la verosimilitud
# penalizada no mejora (como logistf). `fix` = c(columna, valor) fija un
# coeficiente (perfil), con la penalización de todo el modelo.
firth_pll <- function(X, y01, b) {
  p <- stats::plogis(drop(X %*% b)); p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  ll <- sum(y01 * log(p) + (1 - y01) * log(1 - p))
  ld <- tryCatch(determinant(crossprod(X * (p * (1 - p)), X), logarithm = TRUE)$modulus, error = function(e) -Inf)
  list(pll = ll + 0.5 * as.numeric(ld), ll = ll, p = p)
}
firth_fit <- function(X, y01, fix = NULL, start = NULL, maxit = 100, tol = 1e-9) {
  k <- ncol(X)
  b <- if (is.null(start)) rep(0, k) else start
  free <- seq_len(k)
  if (!is.null(fix)) { b[fix[1]] <- fix[2]; free <- free[-fix[1]] }
  cur <- firth_pll(X, y01, b)
  for (it in seq_len(maxit)) {
    w <- cur$p * (1 - cur$p)
    info <- crossprod(X * w, X)
    Vi <- tryCatch(solve(info), error = function(e) NULL)
    if (is.null(Vi)) return(NULL)
    h <- rowSums((X %*% Vi) * X) * w
    U <- crossprod(X, y01 - cur$p + h * (0.5 - cur$p))
    if (!length(free)) break
    step <- drop(solve(info[free, free, drop = FALSE], U[free]))
    lam <- 1
    repeat {
      bn <- b; bn[free] <- b[free] + lam * step
      nw <- firth_pll(X, y01, bn)
      if (is.finite(nw$pll) && nw$pll >= cur$pll - 1e-12) break
      lam <- lam / 2
      if (lam < 1e-8) break
    }
    b <- bn; old <- cur; cur <- nw
    if (max(abs(lam * step)) < tol && abs(cur$pll - old$pll) < tol) break
  }
  w <- cur$p * (1 - cur$p)
  V <- tryCatch(xtx_inv(X * sqrt(w)), error = function(e) NULL)
  if (is.null(V) || any(!is.finite(b))) return(NULL)
  list(B = stats::setNames(b, colnames(X)), V = V, ll = cur$pll, ll_unpen = cur$ll, k = k - 1, npar = k,
       prob = cur$p, n = length(y01), separation = FALSE, firth = TRUE)
}

# Log-verosimilitud perfilada de un parámetro de cada tipo de modelo.
profile_llp <- function(type, X, y, j, event = NULL, ref = NULL, link = "logit", fit = NULL) {
  switch(type,
    firth = function(b) {
      f <- firth_fit(X, as.numeric(y == event), fix = c(j, b), start = fit$B)
      if (is.null(f)) NULL else f$ll
    },
    binary = function(b) {
      y01 <- as.numeric(y == event)
      off <- X[, j] * b
      Xr <- X[, -j, drop = FALSE]
      pr <- if (ncol(Xr)) {
        f <- suppressWarnings(stats::glm.fit(Xr, y01, offset = off, family = stats::binomial()))
        if (!f$converged) return(NULL)
        f$fitted.values
      } else stats::plogis(off)
      pr <- pmin(pmax(pr, 1e-300), 1 - 1e-16)
      sum(y01 * log(pr) + (1 - y01) * log(1 - pr))
    },
    multinomial = function(b) {
      f <- multinom_fit(X, y, ref, fix = c(j, b), start = fit$B)
      if (is.null(f)) NULL else f$ll
    },
    ordinal = function(b) {
      Xp <- X[, -1, drop = FALSE]
      off <- Xp[, j] * b
      Xr <- Xp[, -j, drop = FALSE]
      method <- if (link == "probit") "probit" else "logistic"
      f <- tryCatch(suppressWarnings(if (ncol(Xr)) MASS::polr(y ~ Xr + offset(off), method = method) else
        MASS::polr(y ~ offset(off), method = method)), error = function(e) NULL)
      if (is.null(f)) NULL else as.numeric(stats::logLik(f))
    })
}

# Prueba de Brant (1990) con los logits binarios acumulados.
brant_test <- function(X, y) {
  lev <- levels(y); J <- length(lev)
  fits <- lapply(seq_len(J - 1), function(j) {
    z <- as.numeric(as.integer(y) > j)
    f <- suppressWarnings(stats::glm.fit(X, z, family = stats::binomial()))
    list(b = f$coefficients, p = f$fitted.values)
  })
  p <- ncol(X); K <- J - 1
  info <- lapply(fits, function(f) xtx_inv(X * sqrt(f$p * (1 - f$p))))
  # Varianza conjunta de los coeficientes (Brant, 1990).
  Vall <- matrix(0, p * K, p * K)
  for (a in seq_len(K)) for (b in seq_len(K)) {
    idx_a <- (a - 1) * p + seq_len(p); idx_b <- (b - 1) * p + seq_len(p)
    if (a == b) { Vall[idx_a, idx_b] <- info[[a]]; next }
    lo <- min(a, b); hi <- max(a, b)
    w <- fits[[hi]]$p * (1 - fits[[lo]]$p)
    M <- info[[a]] %*% crossprod(X * w, X) %*% info[[b]]
    Vall[idx_a, idx_b] <- M
  }
  # Solo las pendientes (sin la constante).
  slope <- unlist(lapply(seq_len(K), function(a) (a - 1) * p + seq_len(p)[-1]))
  bstar <- unlist(lapply(fits, function(f) f$b[-1]))
  Vs <- Vall[slope, slope]
  q <- p - 1
  D <- do.call(rbind, lapply(2:K, function(j) { m <- matrix(0, q, q * K); m[, 1:q] <- diag(q); m[, (j - 1) * q + 1:q] <- -diag(q); m }))
  omni <- drop(t(D %*% bstar) %*% solve(D %*% Vs %*% t(D)) %*% (D %*% bstar))
  per <- vapply(seq_len(q), function(v) {
    Dv <- D[seq(v, nrow(D), by = q), , drop = FALSE]
    drop(t(Dv %*% bstar) %*% solve(Dv %*% Vs %*% t(Dv)) %*% (Dv %*% bstar))
  }, 0)
  list(omnibus = omni, df = q * (K - 1), per = per, df_per = K - 1, names = colnames(X)[-1])
}

auc_delong <- function(prob, y01) {
  pos <- prob[y01 == 1]; neg <- prob[y01 == 0]
  n1 <- length(pos); n0 <- length(neg)
  r <- rank(c(pos, neg))
  auc <- (sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  # Componentes estructurales (DeLong et al., 1988), con los rangos promedio.
  v10 <- (r[seq_len(n1)] - rank(pos)) / n0
  v01 <- 1 - (r[n1 + seq_len(n0)] - rank(neg)) / n1
  se <- sqrt(stats::var(v10) / n1 + stats::var(v01) / n0)
  c(auc = auc, se = se)
}

# Prueba de le Cessie-van Houwelingen-Copas-Hosmer (suma de cuadrados de los
# residuos sin ponderar; Hosmer et al., 1997), como rms::residuals.lrm(type = "gof").
lecessie_test <- function(X, y01, prob) {
  sse <- sum((y01 - prob)^2)
  wt <- prob * (1 - prob)
  z <- stats::lm.wfit(X, 1 - 2 * prob, wt)
  sd <- sqrt(sum(z$residuals^2 * wt))
  zz <- (sse - sum(wt)) / sd
  c(sse = sse, z = zz, p = 2 * stats::pnorm(-abs(zz)))
}

# Ejecución --------------------------------------------------------------------------------------

run_logreg <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  ci_title <- T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt))
  zq <- stats::qnorm((1 + level) / 2)
  dv <- options$dv
  blocks <- Filter(length, list(options$block1, setdiff(options$block2, options$block1),
                                setdiff(options$block3, c(options$block1, options$block2))))
  preds <- unique(unlist(blocks))
  if (dv %in% preds) return(results(error_message(T("La variable dependiente no puede ser tambi\u00e9n predictor.",
                                                    "The dependent variable cannot also be a predictor."))))
  inter <- options$interactions
  block_of <- function(t) max(vapply(strsplit(t, " \u00d7 ", fixed = TRUE)[[1]], function(p)
    which(vapply(blocks, function(b) p %in% b, TRUE))[1], 0))
  terms_by_block <- lapply(seq_along(blocks), function(b) c(blocks[[b]], inter[vapply(inter, block_of, 0) == b]))
  d <- data[c(dv, preds)]
  cc <- stats::complete.cases(d)
  d <- d[cc, , drop = FALSE]
  notes_pre <- if (any(!cc)) T(sprintf("Se excluyen %d casos con valores perdidos (exclusi\u00f3n por casos).", sum(!cc)),
                               sprintf("%d cases with missing values are excluded (listwise).", sum(!cc)))
  y <- droplevels(as.factor(d[[dv]]))
  lev <- levels(y)
  if (length(lev) < 2) return(results(error_message(T("La VD necesita al menos dos categor\u00edas con datos.",
                                                      "The DV needs at least two categories with data."))))
  one <- preds[vapply(preds, function(v) length(unique(d[[v]])) < 2, TRUE)]
  if (length(one)) return(results(error_message(T(sprintf("El predictor %s tiene un solo valor en los casos analizados.", one[1]),
                                                  sprintf("Predictor %s has a single value in the analyzed cases.", one[1])))))
  is_ordinal <- ctx$dataset$vars[[dv]]$measure == "ordinal"
  type <- if (length(lev) == 2) "binary" else if (is_ordinal) "ordinal" else "multinomial"
  ref <- if (options$dv_reference == "last") lev[length(lev)] else lev[1]
  event <- setdiff(lev, ref)[1]
  firth <- type == "binary" && isTRUE(options$firth)
  fit_model <- function(X) switch(type,
    binary = if (firth) firth_fit(X, as.numeric(y == event)) else logit_binary_fit(X, as.numeric(y == event)),
    multinomial = multinom_fit(X, y, ref),
    ordinal = ordinal_fit(X, factor(y, ordered = TRUE), options$link))
  # Modelo nulo
  X0 <- matrix(1, nrow(d), 1, dimnames = list(NULL, "(Intercept)"))
  ll0 <- switch(type,
    binary = if (firth) firth_fit(X0, as.numeric(y == event))$ll else { p1 <- mean(y == event); sum(ifelse(y == event, log(p1), log(1 - p1))) },
    { pk <- table(y) / length(y); sum(table(y) * log(pk)) })
  fits <- list(); designs <- list()
  for (b in seq_along(blocks)) {
    terms <- unlist(terms_by_block[seq_len(b)])
    designs[[b]] <- linreg_design(d, terms, options$reference, isTRUE(options$center))
    fb <- fit_model(designs[[b]]$X)
    if (!is.null(fb)) fits[[b]] <- fb
    if (is.null(fb)) return(results(error_message(T(
      paste("El modelo no converge: puede haber separaci\u00f3n completa, predictores redundantes o categor\u00edas con muy pocos casos.",
            if (type == "binary" && !firth) "Con separaci\u00f3n, la correcci\u00f3n de Firth (Opciones avanzadas) da estimaciones finitas." else ""),
      paste("The model does not converge: there may be complete separation, redundant predictors or categories with very few cases.",
            if (type == "binary" && !firth) "With separation, Firth's correction (Advanced options) gives finite estimates." else "")))))
  }
  nb <- length(fits)
  final <- fits[[nb]]
  n <- nrow(d)
  items <- list()
  type_txt <- switch(type, binary = T("binaria", "binary"), ordinal = T(if (options$link == "probit") "ordinal (l\u00edneas paralelas, probit)" else "ordinal (odds proporcionales, logit)",
                                                                        if (options$link == "probit") "ordinal (parallel lines, probit)" else "ordinal (proportional odds, logit)"),
                     multinomial = T("multinomial", "multinomial"))
  dv_note <- switch(type,
    binary = T(sprintf("Regresi\u00f3n %s: se modela la probabilidad de %s = %s (referencia: %s).", type_txt, dv, event, ref),
               sprintf("%s regression: the probability of %s = %s is modeled (reference: %s).", "Binary", dv, event, ref)),
    multinomial = T(sprintf("Regresi\u00f3n %s: cada categor\u00eda de %s frente a %s.", type_txt, dv, ref),
                    sprintf("Multinomial regression: each category of %s vs. %s.", dv, ref)),
    ordinal = T(sprintf("Regresi\u00f3n %s de %s (%s).", type_txt, dv, paste(lev, collapse = " < ")),
                sprintf("Ordinal regression (%s) of %s (%s).", if (options$link == "probit") "parallel lines, probit" else "proportional odds, logit", dv, paste(lev, collapse = " < "))))
  refs <- designs[[nb]]$refs
  ref_note <- if (length(refs)) paste0(T("Categor\u00edas de referencia de los predictores: ", "Reference categories of predictors: "),
                                       paste(sprintf("%s = %s", names(refs), unlist(refs)), collapse = "; "), ".")

  # Resumen y prueba del modelo
  ms <- do.call(rbind, lapply(seq_len(nb), function(b) {
    f <- fits[[b]]
    prev_ll <- if (b > 1) fits[[b - 1]]$ll else ll0
    prev_k <- if (b > 1) fits[[b - 1]]$k else 0
    chi <- 2 * (f$ll - ll0); dchi <- 2 * (f$ll - prev_ll); ddf <- f$k - prev_k
    cs <- 1 - exp(2 * (ll0 - f$ll) / n)
    tjur <- if (type == "binary") { yy <- y == event; mean(f$prob[yy]) - mean(f$prob[!yy]) } else NA
    data.frame(model = b, m2ll = -2 * f$ll, chi = chi, df = f$k, p = stats::pchisq(chi, f$k, lower.tail = FALSE),
               dchi = dchi, ddf = ddf, dp = stats::pchisq(dchi, ddf, lower.tail = FALSE),
               mcfadden = 1 - f$ll / ll0, coxsnell = cs, nagelkerke = cs / (1 - exp(2 * ll0 / n)), tjur = tjur,
               aic = -2 * f$ll + 2 * f$npar, bic = -2 * f$ll + log(n) * f$npar)
  }))
  cols <- c(if (nb > 1) list(res_col("model", T("Bloque", "Block"), "integer")),
            list(res_col("m2ll", "\u22122LL"), res_col("chi", "\u03c7\u00b2"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
            if (nb > 1) list(res_col("dchi", "\u0394\u03c7\u00b2"), res_col("ddf", T("\u0394*gl*", "\u0394*df*"), "integer"), res_col("dp", "*p* \u0394", "p")),
            if (isTRUE(options$pseudo)) c(list(res_col("mcfadden", "McFadden", "number_nolead"), res_col("coxsnell", "Cox-Snell", "number_nolead"),
                                               res_col("nagelkerke", "Nagelkerke", "number_nolead")),
                                          if (type == "binary") list(res_col("tjur", "Tjur", "number_nolead"))),
            if (isTRUE(options$ic)) list(res_col("aic", "AIC"), res_col("bic", "BIC")))
  attr(ms, "values") <- list(fits = fits, ll0 = ll0, type = type)
  items[[length(items) + 1]] <- result_table(ms, cols, title = T("Ajuste del modelo", "Model fit"),
    notes = c(dv_note, notes_pre, T("\u03c7\u00b2: raz\u00f3n de verosimilitudes frente al modelo nulo.", "\u03c7\u00b2: likelihood ratio vs. the null model."),
              if (nb > 1) paste0(T("Bloques: ", "Blocks: "), paste(vapply(seq_len(nb), function(b) sprintf("%d = %s", b, paste(terms_by_block[[b]], collapse = ", ")), ""), collapse = "; "), "."),
              if (firth) T("Con la correcci\u00f3n de Firth, \u22122LL, \u03c7\u00b2, pseudo-*R*\u00b2, AIC y BIC usan la verosimilitud penalizada (como logistf).",
                           "With Firth's correction, \u22122LL, \u03c7\u00b2, pseudo-*R*\u00b2, AIC and BIC use the penalized likelihood (as logistf does)."),
              if (isTRUE(final$separation)) T(paste("Hay probabilidades pronosticadas pr\u00e1cticamente de 0 o 1: posible separaci\u00f3n; interpreta los coeficientes con cautela",
                                                    "o usa la correcci\u00f3n de Firth (Opciones avanzadas)."),
                                              paste("Some predicted probabilities are practically 0 or 1: possible separation; interpret coefficients with caution",
                                                    "or use Firth's correction (Advanced options)."))))

  # Coeficientes
  profile <- !identical(options$ci_method, "wald")
  prof_fallback <- FALSE
  coef_table <- function(f, b) {
    se <- sqrt(diag(f$V))
    X <- designs[[b]]$X
    ci_of <- function(est, sej, idx, wald_only = FALSE) {
      if (!profile || wald_only) return(cbind(est - zq * sej, est + zq * sej))
      t(vapply(seq_along(est), function(i) {
        w <- c(est[i] - zq * sej[i], est[i] + zq * sej[i])
        ci <- tryCatch(profile_ci(profile_llp(if (firth) "firth" else type, X, if (type == "ordinal") factor(y, ordered = TRUE) else y, idx[i], event, ref,
                                              options$link, f), est[i], sej[i], f$ll, level), error = function(e) c(NA, NA))
        if (anyNA(ci)) { prof_fallback <<- TRUE; ci[is.na(ci)] <- w[is.na(ci)] }
        ci
      }, c(0, 0)))
    }
    if (type == "multinomial") {
      B <- f$B; p <- nrow(B)
      do.call(rbind, lapply(seq_len(ncol(B)), function(j) {
        est <- B[, j]; idx <- (j - 1) * p + seq_len(p); sej <- se[idx]
        ci <- ci_of(est, sej, idx)
        data.frame(model = b, cat = c(colnames(B)[j], rep("", p - 1)), term = c(T("(Constante)", "(Intercept)"), rownames(B)[-1]),
                   B = est, se = sej, z = est / sej, p = 2 * stats::pnorm(-abs(est / sej)), low = ci[, 1], high = ci[, 2],
                   stringsAsFactors = FALSE)
      }))
    } else if (type == "ordinal") {
      k <- f$nslope
      lab <- c(names(f$B)[seq_len(k)], paste0(T("Umbral ", "Threshold "), names(f$zeta)))
      est <- unname(f$B); sej <- unname(se)
      ci <- rbind(if (k) ci_of(est[seq_len(k)], sej[seq_len(k)], seq_len(k)),
                  if (profile) t(vapply(seq_along(f$zeta), function(j) {
                    e <- est[k + j]; sj <- sej[k + j]
                    ci <- tryCatch(profile_ci(ordinal_threshold_llp(X, factor(y, ordered = TRUE), j, options$link, f), e, sj, f$ll, level),
                                   error = function(err) c(NA, NA))
                    if (anyNA(ci)) { prof_fallback <<- TRUE; ci[is.na(ci)] <- c(e - zq * sj, e + zq * sj)[is.na(ci)] }
                    ci
                  }, c(0, 0))) else ci_of(est[-seq_len(k)], sej[-seq_len(k)], NULL, wald_only = TRUE))
      data.frame(model = b, cat = c(rep("", k), rep("", length(f$zeta))), term = lab, B = est, se = sej,
                 z = est / sej, p = 2 * stats::pnorm(-abs(est / sej)), low = ci[, 1], high = ci[, 2],
                 threshold = c(rep(FALSE, k), rep(TRUE, length(f$zeta))), stringsAsFactors = FALSE)
    } else {
      est <- unname(f$B); sej <- unname(se)
      ci <- ci_of(est, sej, seq_along(est))
      data.frame(model = b, cat = "", term = c(T("(Constante)", "(Intercept)"), names(f$B)[-1]), B = est, se = sej,
                 z = est / sej, p = 2 * stats::pnorm(-abs(est / sej)), low = ci[, 1], high = ci[, 2], stringsAsFactors = FALSE)
    }
  }
  show_blocks <- if (isTRUE(options$all_models)) seq_len(nb) else nb
  ct <- do.call(rbind, lapply(show_blocks, function(b) coef_table(fits[[b]], b)))
  if (is.null(ct$threshold)) ct$threshold <- FALSE
  is_const <- ct$term %in% c("(Constante)", "(Intercept)") | ct$threshold
  ct$or_txt <- lapply(seq_len(nrow(ct)), function(i) if (is_const[i] || (type == "ordinal" && options$link == "probit")) NA else
    format_est_ci(exp(ct$B[i]), if (isTRUE(options$es_ci)) exp(ct$low[i]) else NA,
                  if (isTRUE(options$es_ci)) exp(ct$high[i]) else NA, s$decimals, lang))
  ct$ci <- Map(c, ct$low, ct$high)
  attr(ct, "values") <- ct
  shown <- ct
  shown$model[c(FALSE, shown$model[-1] == shown$model[-nrow(shown)])] <- NA
  cols <- c(if (length(show_blocks) > 1) list(res_col("model", T("Bloque", "Block"), "integer")),
            if (type == "multinomial") list(res_col("cat", dv, "text")),
            list(res_col("term", T("Predictor", "Predictor"), "text"), res_col("B", "*B*"), res_col("se", T("*ET*", "*SE*")),
                 res_col("ci", ci_title, "ci"), res_col("z", "*z*"), res_col("p", "*p*", "p")),
            if (isTRUE(options$or) && !(type == "ordinal" && options$link == "probit"))
              list(res_col("or_txt", if (isTRUE(options$es_ci)) paste0("OR [", ci_title, "]") else "OR", "number")))
  items[[length(items) + 1]] <- result_table(shown, cols, title = T("Coeficientes", "Coefficients"),
    notes = c(if (firth) T("Correcci\u00f3n de Firth: m\u00e1xima verosimilitud penalizada (Heinze y Schemper, 2002).",
                           "Firth's correction: penalized maximum likelihood (Heinze & Schemper, 2002)."),
              if (profile) T(paste0("*z* de Wald; IC por verosimilitud ", if (firth) "penalizada " else "", "perfilada."),
                             paste0("Wald *z*; profile ", if (firth) "penalized " else "", "likelihood CIs.")) else
                T("*z* de Wald; IC de Wald.", "Wald *z*; Wald CIs."),
              if (profile && prof_fallback) T("Alg\u00fan l\u00edmite por verosimilitud perfilada no se pudo calcular: en su lugar, el de Wald.",
                                              "Some profile likelihood limit could not be computed: the Wald one is used instead."),
              if (type == "multinomial") T(sprintf("Cada bloque de filas compara esa categor\u00eda de %s con %s.", dv, ref),
                                           sprintf("Each block of rows compares that category of %s with %s.", dv, ref)),
              if (type == "ordinal") T(paste0("Modelo ", options$link, "(*P*(*Y* \u2264 *j*)) = umbral~*j*~ \u2212 *XB*: un *B* positivo indica categor\u00edas m\u00e1s altas."),
                                       paste0("Model ", options$link, "(*P*(*Y* \u2264 *j*)) = threshold~*j*~ \u2212 *XB*: a positive *B* indicates higher categories.")),
              if (isTRUE(options$or) && !(type == "ordinal" && options$link == "probit")) T("OR = exp(*B*).", "OR = exp(*B*)."), ref_note))

  # Pruebas de razón de verosimilitudes de cada predictor (modelo final)
  if (isTRUE(options$lrt)) {
    terms <- unlist(terms_by_block)
    lr <- do.call(rbind, lapply(terms, function(t) {
      keep <- terms[terms != t]
      reduced <- fit_model(linreg_design(d, keep, options$reference, isTRUE(options$center))$X)
      if (is.null(reduced)) return(NULL)
      chi <- 2 * (final$ll - reduced$ll); df <- final$k - reduced$k
      data.frame(term = t, chi = chi, df = df, p = stats::pchisq(chi, df, lower.tail = FALSE), stringsAsFactors = FALSE)
    }))
    if (!is.null(lr)) items[[length(items) + 1]] <- result_table(lr, list(res_col("term", T("Predictor", "Predictor"), "text"),
      res_col("chi", "\u03c7\u00b2"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
      title = T("Pruebas de raz\u00f3n de verosimilitudes", "Likelihood ratio tests"),
      notes = T("Cada predictor frente al modelo final sin \u00e9l (manteniendo los dem\u00e1s t\u00e9rminos).",
                "Each predictor vs. the final model without it (keeping the other terms)."))
  }

  # Clasificación
  pred_class <- switch(type,
    binary = factor(ifelse(final$prob >= options$cutoff, event, ref), levels = lev),
    factor(lev[max.col(final$probs, ties.method = "first")], levels = lev))
  if (isTRUE(options$classification)) {
    tb <- table(y, pred_class)
    cl <- as.data.frame.matrix(tb)
    tab <- data.frame(obs = lev, stringsAsFactors = FALSE)
    for (j in seq_along(lev)) tab[[paste0("c", j)]] <- cl[[j]]
    tab$pct <- 100 * diag(tb) / rowSums(tb)
    tab <- rbind(tab, c(list(obs = T("Total", "Total")), as.list(stats::setNames(rep(NA, length(lev)), paste0("c", seq_along(lev)))),
                        list(pct = 100 * sum(diag(tb)) / sum(tb))))
    cols <- c(list(res_col("obs", T("Observada", "Observed"), "text")),
              lapply(seq_along(lev), function(j) res_col(paste0("c", j), paste0(T("Pron.: ", "Pred.: "), lev[j]), "integer")),
              list(res_col("pct", T("% correcto", "% correct"), "percent")))
    roc <- if (type == "binary") auc_delong(final$prob, as.numeric(y == event))
    attr(tab, "values") <- list(table = tb, auc = roc)
    items[[length(items) + 1]] <- result_table(tab, cols, title = T("Tabla de clasificaci\u00f3n", "Classification table"),
      notes = c(if (type == "binary") T(sprintf("Punto de corte: %s. AUC = %s, %s %s (DeLong).", format_number(options$cutoff, 2, lang, FALSE), format_number(roc[["auc"]], 3, lang, FALSE), ci_title,
                                                format_ci(max(0, roc[["auc"]] - zq * roc[["se"]]), min(1, roc[["auc"]] + zq * roc[["se"]]), 3, lang, leading_zero = FALSE)),
                                        sprintf("Cut-off: %s. AUC = %s, %s %s (DeLong).", format_number(options$cutoff, 2, lang, FALSE), format_number(roc[["auc"]], 3, lang, FALSE), ci_title,
                                                format_ci(max(0, roc[["auc"]] - zq * roc[["se"]]), min(1, roc[["auc"]] + zq * roc[["se"]]), 3, lang, leading_zero = FALSE)))
                else T("Categor\u00eda pronosticada: la de mayor probabilidad.", "Predicted category: the most probable one.")))
  }

  # Supuestos y diagnósticos
  arows <- list()
  if (isTRUE(options$hosmer) && type == "binary") {
    yy <- as.numeric(y == event); ph <- final$prob
    cuts <- unique(stats::quantile(ph, probs = seq(0, 1, 0.1)))
    g <- cut(ph, breaks = cuts, include.lowest = TRUE)
    obs <- stats::xtabs(cbind(1 - yy, yy) ~ g); ex <- stats::xtabs(cbind(1 - ph, ph) ~ g)
    hl <- sum((obs - ex)^2 / ex); dfh <- nlevels(g) - 2
    arows[[length(arows) + 1]] <- assumption_row(T("Ajuste (\u03c7\u00b2 de Hosmer-Lemeshow)", "Fit (Hosmer-Lemeshow \u03c7\u00b2)"),
      T("Modelo", "Model"), hl, stats::pchisq(hl, dfh, lower.tail = FALSE), df = format_number(dfh, 0, lang))
  }
  if (isTRUE(options$lecessie) && type == "binary") {
    lc <- lecessie_test(designs[[nb]]$X, as.numeric(y == event), final$prob)
    arows[[length(arows) + 1]] <- assumption_row(T("Ajuste (*z* de le Cessie-van Houwelingen)", "Fit (le Cessie-van Houwelingen *z*)"),
      T("Modelo", "Model"), lc[["z"]], lc[["p"]])
  }
  # Brant contrasta las odds proporcionales: solo tiene sentido con el enlace logit.
  use_brant <- isTRUE(options$brant) && type == "ordinal" && options$link == "logit"
  if (use_brant) {
    br <- tryCatch(brant_test(designs[[nb]]$X, factor(y, ordered = TRUE)), error = function(e) NULL)
    if (!is.null(br)) {
      chk <- T("Odds proporcionales (\u03c7\u00b2 de Brant)", "Proportional odds (Brant \u03c7\u00b2)")
      arows[[length(arows) + 1]] <- assumption_row(chk, T("\u00d3mnibus", "Omnibus"), br$omnibus,
        stats::pchisq(br$omnibus, br$df, lower.tail = FALSE), df = format_number(br$df, 0, lang))
      for (v in seq_along(br$per)) arows[[length(arows) + 1]] <- assumption_row(chk, br$names[v], br$per[v],
        stats::pchisq(br$per[v], br$df_per, lower.tail = FALSE), df = format_number(br$df_per, 0, lang))
    }
  }
  if (length(arows)) items[[length(items) + 1]] <- assumption_table(arows, lang,
    notes = c(if (type == "binary" && isTRUE(options$hosmer)) T("Hosmer-Lemeshow con deciles de probabilidad pronosticada.", "Hosmer-Lemeshow with deciles of predicted probability."),
              if (type == "binary" && isTRUE(options$lecessie)) T("le Cessie-van Houwelingen: suma de cuadrados de los residuos sin agrupar (Hosmer et al., 1997).",
                                                                  "le Cessie-van Houwelingen: unweighted sum of squared residuals (Hosmer et al., 1997)."),
              if (use_brant) T("Brant: compara las pendientes de los logits binarios acumulados.", "Brant: compares the slopes of the cumulative binary logits.")))
  if (isTRUE(options$collinearity) && ncol(designs[[nb]]$X) > 2) {
    Xp <- designs[[nb]]$X[, -1, drop = FALSE]
    # Ponderado: con las covarianzas de los coeficientes, como car::vif()
    # (Fox y Monette, 1992).
    vif <- NULL
    if (type != "multinomial" && !identical(options$vif_type, "unweighted")) {
      Vp <- unname(as.matrix(final$V)); sl <- if (type == "binary") seq_len(ncol(Xp)) + 1L else seq_len(ncol(Xp))
      vif <- tryCatch(diag(solve(stats::cov2cor(Vp[sl, sl, drop = FALSE]))), error = function(e) NULL)
    }
    weighted_vif <- !is.null(vif)
    if (!weighted_vif) vif <- vapply(seq_len(ncol(Xp)), function(j) 1 / (1 - linreg_fit(cbind(1, Xp[, -j, drop = FALSE]), Xp[, j])$r2), 0)
    vt <- data.frame(term = colnames(Xp), tol = 1 / vif, vif = vif, stringsAsFactors = FALSE)
    items[[length(items) + 1]] <- result_table(vt, list(res_col("term", T("Predictor", "Predictor"), "text"),
      res_col("tol", T("Tolerancia", "Tolerance"), "number_nolead"), res_col("vif", "VIF")), title = T("Colinealidad", "Collinearity"),
      notes = if (weighted_vif) T("VIF con las covarianzas estimadas de los coeficientes del modelo.", "VIF from the estimated covariances of the model coefficients.")
        else T("Calculada entre los predictores (no depende de la VD).", "Computed among predictors (does not depend on the DV)."))
  }

  # Informe APA
  last <- ms[nb, ]
  report <- paste0(T("Modelo", "Model"), ": \u03c7\u00b2(", last$df, ", *N* = ", n, ") = ", fnum(last$chi), ", *p* ", p_text(last$p, s),
                   if (isTRUE(options$pseudo)) paste0(", *R*\u00b2~Nagelkerke~ = ", format_number(last$nagelkerke, s$decimals, lang, leading_zero = FALSE)), ".")
  fin <- ct[ct$model == nb & !is_const, , drop = FALSE]
  for (i in seq_len(nrow(fin))) report <- c(report, paste0(fin$term[i],
    ": *B* = ", fnum(fin$B[i]), ", *z* = ", fnum(fin$z[i]), ", *p* ", p_text(fin$p[i], s),
    if (isTRUE(options$or) && !(type == "ordinal" && options$link == "probit")) paste0(", OR = ", fnum(exp(fin$B[i]))), "."))
  items[[length(items) + 1]] <- apa_report(report)

  # Curva ROC
  if (isTRUE(options$plot_roc) && type == "binary") {
    yy <- as.numeric(y == event)
    th <- sort(unique(c(-Inf, final$prob, Inf)), decreasing = TRUE)
    roc <- data.frame(fpr = vapply(th, function(t) mean(final$prob[yy == 0] >= t), 0),
                      tpr = vapply(th, function(t) mean(final$prob[yy == 1] >= t), 0))
    au <- auc_delong(final$prob, yy)
    p <- ggplot2::ggplot(roc, ggplot2::aes(x = .data$fpr, y = .data$tpr)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#9aa1aa") +
      ggplot2::geom_step(direction = "vh", linewidth = .7) +
      ggplot2::coord_equal() +
      ggplot2::scale_x_continuous(labels = axis_labels(lang)) + ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = T("1 \u2212 especificidad", "1 \u2212 specificity"), y = T("Sensibilidad", "Sensitivity")) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Curva ROC", "ROC curve"),
      note = paste0("AUC = ", format_number(au[["auc"]], 3, lang, FALSE), "."), width = 4.5, height = 4.5)
  }

  # Guardar
  save <- NULL
  full <- function(v) { out <- rep(NA, length(cc)); out[cc] <- v; out }
  if (isTRUE(options$save_prob)) {
    pv <- if (type == "binary") final$prob else final$probs[cbind(seq_len(n), match(as.character(pred_class), colnames(final$probs)))]
    save[[paste0("prob_", dv)]] <- list(values = full(pv), measure = "continuous", source = dv, prefix = "prob_",
      label = if (type == "binary") T(paste0("Probabilidad pronosticada de ", event), paste0("Predicted probability of ", event)) else
        T("Probabilidad de la categor\u00eda pronosticada", "Probability of the predicted category"))
  }
  if (isTRUE(options$save_class)) {
    save[[paste0("pred_", dv)]] <- list(values = full(as.character(pred_class)), measure = "nominal", source = dv, prefix = "pred_",
      label = T(paste("Categor\u00eda pronosticada de", dv), paste("Predicted category of", dv)))
  }
  res <- do.call(results, c(items, list(save = save)))
  # Paquetes usados según los datos (para el recuadro de los paquetes).
  if (type == "ordinal") res$pkgs <- "MASS"
  res
}
