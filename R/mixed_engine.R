# Modelos mixtos: estimación -----------------------------------------------------------
#
# Todos los modelos se estiman con la matriz de diseño propia (columnas
# numéricas x1, x2...), de modo que las pruebas globales, las medias marginales
# y las comparaciones son combinaciones lineales (filas L) de los mismos
# coeficientes. Motores: lme4/lmerTest (este archivo) y glmmTMB
# (R/mixed_glmmtmb.R), solo para lo que lme4 no estima.

# Tipo de VD: motor, distribución, enlace y textos.
mixed_family <- function(v, lang = "es") {
  T <- function(es, en) if (lang == "es") es else en
  type <- v$dv_type %||% "continuous"
  zi <- type == "count" && isTRUE(v$zero_inflated)
  link <- "identity"
  if (type == "count") { dist <- v$count_dist %||% "poisson"; link <- "log" }
  else if (type == "time") { dist <- v$time_dist %||% "gamma"; link <- if (dist == "gamma") "log" else "identity" }
  else if (type == "proportion") { dist <- if (isTRUE(v$ordbeta)) "ordbeta" else "beta"; link <- "logit" }
  else if (type %in% c("binary", "trials")) { dist <- "binomial"; link <- v$link %||% "logit" }
  else dist <- "gaussian"
  linear <- dist %in% c("gaussian", "lognormal")
  engine <- if (linear) "lmer" else if (dist == "binomial" || (dist == "poisson" && !zi)) "glmer" else "glmmTMB"
  list(type = type, dist = dist, link = link, zi = zi, engine = engine, linear = linear, resid = linear,
       inv = switch(link, identity = if (dist == "lognormal") exp else identity, log = exp, logit = stats::plogis, probit = stats::pnorm),
       fun = switch(link, identity = if (dist == "lognormal") log else identity, log = log, logit = stats::qlogis, probit = stats::qnorm),
       # Coeficientes exponenciados.
       ratio = if (link == "logit") "OR" else if (link == "log" && type == "count") T("RT", "RR") else if (link == "log" || dist == "lognormal") T("RM", "MR"),
       name = switch(dist, gaussian = "normal", lognormal = "lognormal",
                     binomial = "binomial", poisson = "Poisson", nbinom = T("binomial negativa", "negative binomial"),
                     gamma = "gamma", beta = "beta", ordbeta = T("beta ordenada", "ordered beta")),
       link_name = switch(link, identity = if (dist == "lognormal") T("identidad (sobre el logaritmo de la VD)", "identity (on the log of the DV)") else T("identidad", "identity"),
                          log = T("logaritmo", "log"), logit = "logit", probit = "probit"),
       lhs = function(dv) switch(link, identity = if (dist == "lognormal") sprintf("ln(%s)", dv) else dv,
         log = sprintf("ln(%s)", if (type == "count") T(paste("media de", dv), paste("mean of", dv)) else T(paste("media de", dv), paste("mean of", dv))),
         sprintf("%s(%s)", link, if (type == "proportion") T(paste("media de", dv), paste("mean of", dv)) else sprintf("P(%s)", dv))))
}

# Ajuste ---------------------------------------------------------------------------------

# Fórmula y datos con nombres internos. `re`: lista de list(g, int, blocks =
# list(matrices de columnas), cor).
mixed_frame <- function(sp, X, re) {
  df <- data.frame(.y = sp$y)
  p <- ncol(X)
  xn <- if (p > 1) paste0("x", seq_len(p - 1)) else character(0)
  for (j in seq_along(xn)) df[[xn[j]]] <- X[, j + 1]
  if (!is.null(sp$trials)) { df$.s <- sp$y; df$.f <- sp$trials - sp$y }
  if (!is.null(sp$offset)) df$.off <- sp$offset
  rt <- character(0); cols <- list()
  for (k in seq_along(re)) {
    r <- re[[k]]; g <- paste0("g", k, "_")
    df[[g]] <- r$f
    zn <- list()
    for (b in seq_along(r$blocks)) {
      M <- r$blocks[[b]]
      nm <- sprintf("z%d_%d_%d", k, b, seq_len(ncol(M)))
      for (j in seq_along(nm)) df[[nm[j]]] <- M[, j]
      zn[[b]] <- nm
    }
    cols[[k]] <- c(if (r$int) "(Intercept)", unlist(zn))
    if (r$cor || !length(zn)) rt <- c(rt, sprintf("(%s | %s)", paste(c(if (r$int) "1" else "0", unlist(zn)), collapse = " + "), g))
    else rt <- c(rt, if (r$int) sprintf("(1 | %s)", g), vapply(zn, function(z) sprintf("(0 + %s | %s)", paste(z, collapse = " + "), g), ""))
  }
  lhs <- if (!is.null(sp$trials)) "cbind(.s, .f)" else ".y"
  rhs <- c("1", xn, if (!is.null(sp$offset)) "offset(.off)", rt)
  list(formula = stats::as.formula(paste(lhs, "~", paste(rhs, collapse = " + ")), env = globalenv()), data = df, cols = cols)
}

catch_all <- function(expr) {
  w <- character(0)
  val <- tryCatch(withCallingHandlers(expr,
    warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") },
    message = function(e) invokeRestart("muffleMessage")), error = function(e) e)
  list(value = val, warnings = unique(w))
}

# Ajusta el modelo. Si no converge, prueba otros optimizadores con el mismo
# modelo. Devuelve los coeficientes, su matriz de covarianzas, las varianzas de
# los efectos aleatorios y el estado del ajuste.
mixed_fit <- function(sp, X = sp$X, re = sp$re, reml = sp$reml, optimizer = sp$optimizer %||% "auto") {
  fam <- sp$fam
  fr <- mixed_frame(sp, X, re)
  if (!length(re)) return(mixed_fit_fixed(sp, X, fr, reml))
  if (fam$engine == "glmmTMB") return(tmb_fit(sp, X, re, fr))
  start <- NULL
  run <- function(opt, agq = 1L) {
    lin <- fam$engine == "lmer"
    ctl <- (if (lin) lme4::lmerControl else lme4::glmerControl)(
      optimizer = switch(opt, bobyqa = "bobyqa", nelder = "Nelder_Mead", nlminb = "nlminbwrap", nloptwrap = "nloptwrap"),
      optCtrl = switch(opt, bobyqa = , nelder = list(maxfun = 2e5), nlminb = list(eval.max = 2e4, iter.max = 2e4), list(maxeval = 2e5, xtol_abs = 1e-8, ftol_abs = 1e-8)),
      calc.derivs = TRUE)
    if (lin) do.call(lmerTest::lmer, list(formula = fr$formula, data = fr$data, REML = isTRUE(reml), control = ctl))
    else do.call(lme4::glmer, c(if (!is.null(start)) list(start = start), list(formula = fr$formula, data = fr$data, control = ctl, nAGQ = agq,
                                   family = do.call(stats::binomial, list(link = fam$link)) |> (\(b) if (fam$dist == "poisson") stats::poisson() else b)())))
  }
  state <- function(m) {
    msg <- unlist(m@optinfo$conv$lme4$messages)
    msg <- msg[!grepl("singular", msg, ignore.case = TRUE)]
    list(ok = !length(msg) && all(m@optinfo$conv$opt == 0), ll = as.numeric(stats::logLik(m)))
  }
  opts <- if (optimizer == "auto") c("bobyqa", "nlminb", "nelder", "nloptwrap") else optimizer
  best <- NULL; tried <- 0L; lls <- numeric(0); err <- NULL
  for (o in opts) {
    r <- catch_all(run(o)); tried <- tried + 1L
    if (inherits(r$value, "error")) { err <- r$value; if (grepl("number of observations|number of levels|grouping factor", conditionMessage(err))) break; next }
    st <- state(r$value); lls <- c(lls, st$ll)
    if (is.null(best) || (st$ok && !best$ok) || (st$ok == best$ok && st$ll > best$ll + 1e-6)) best <- list(m = r$value, ok = st$ok, ll = st$ll, opt = o)
    if (best$ok) break
    # Avisos del gradiente con la misma solución en todos los optimizadores.
    if (length(lls) >= 3 && diff(range(lls)) < 1e-3) { best$ok <- TRUE; best$same <- TRUE; break }
  }
  # Si falla desde los valores iniciales habituales, se parte de una solución aproximada.
  if (is.null(best) && fam$engine == "glmer" && !grepl("number of", conditionMessage(err))) {
    r <- catch_all(run("bobyqa", 0L))
    if (!inherits(r$value, "error")) {
      start <- list(theta = lme4::getME(r$value, "theta"), fixef = lme4::fixef(r$value))
      for (o in opts) { r <- catch_all(run(o)); tried <- tried + 1L
        if (!inherits(r$value, "error")) { st <- state(r$value); best <- list(m = r$value, ok = st$ok, ll = st$ll, opt = o); break } }
    }
  }
  if (is.null(best) && optimizer != "auto") { f <- mixed_fit(sp, X, re, reml, "auto"); f$fallback <- TRUE; return(f) }
  if (is.null(best)) mixed_fail(err)
  m <- best$m
  vc <- mixed_vc(lme4::VarCorr(m), re, fr$cols)
  beta <- unname(lme4::fixef(m))
  if (length(beta) < ncol(X)) mixed_fail(simpleError("rank"))
  V <- as.matrix(suppressWarnings(stats::vcov(m)))
  if (!all(is.finite(V))) best$ok <- FALSE
  out <- list(model = m, engine = fam$engine, beta = beta, V = V, vc = vc, X = X, re = re, frame = fr,
       sigma2 = if (fam$linear) stats::sigma(m)^2 else NA_real_, disp = NA_real_, zi = 0,
       ll = best$ll, npar = attr(stats::logLik(m), "df"), ok = best$ok, same = isTRUE(best$same), tried = tried, opt = best$opt,
       singular = mixed_singular(vc, re, if (fam$linear) stats::sigma(m)^2), reml = fam$linear && isTRUE(reml), n = nrow(X))
  out
}

mixed_fail <- function(err) {
  txt <- if (is.null(err)) "" else conditionMessage(err)
  if (grepl("number of observations|unidentifiable", txt)) mixed_error(
    "Hay tantos efectos aleatorios como observaciones: cada grupo tiene muy pocos casos para estimar esas pendientes. Quita alguna pendiente aleatoria.",
    "There are as many random effects as observations: each group has too few cases to estimate those slopes. Remove a random slope.")
  if (grepl("number of levels", txt)) mixed_error(
    "Una variable de agrupaci\u00f3n tiene tantos grupos como observaciones: con un solo caso por grupo no se puede separar la varianza entre grupos de la residual.",
    "A grouping variable has as many groups as observations: with one case per group, between-group variance cannot be separated from residual variance.")
  if (txt == "rank") mixed_error(
    "Hay predictores redundantes (colinealidad perfecta) o categor\u00edas sin casos: el modelo no se puede estimar.",
    "There are redundant predictors (perfect collinearity) or empty categories: the model cannot be estimated.")
  mixed_error(paste0("El modelo no se ha podido estimar. Mensaje de R: ", txt), paste0("The model could not be estimated. R message: ", txt))
}

# Modelo sin efectos aleatorios (para contrastar el último que queda).
mixed_fit_fixed <- function(sp, X, fr, reml) {
  fam <- sp$fam
  if (fam$engine == "glmmTMB") return(tmb_fit(sp, X, list(), fr))
  m <- if (fam$linear) stats::lm(fr$formula, fr$data) else
    suppressWarnings(stats::glm(fr$formula, data = fr$data, family = if (fam$dist == "poisson") stats::poisson() else stats::binomial(link = fam$link)))
  ll <- if (fam$linear) stats::logLik(m, REML = isTRUE(reml)) else stats::logLik(m)
  list(ll = as.numeric(ll), npar = attr(ll, "df"), ok = TRUE)
}

# Matriz de covarianzas de los efectos aleatorios de cada agrupación.
mixed_vc <- function(vc, re, cols) {
  grp <- sub("\\.[0-9]+$", "", names(vc))
  lapply(seq_along(re), function(k) {
    cn <- cols[[k]]
    S <- matrix(0, length(cn), length(cn), dimnames = list(cn, cn)); known <- S > 0
    for (i in which(grp == paste0("g", k, "_"))) {
      V <- as.matrix(vc[[i]]); nm <- colnames(V)
      S[nm, nm] <- V[seq_along(nm), seq_along(nm)]; known[nm, nm] <- TRUE
    }
    attr(S, "known") <- known
    S
  })
}

# Efectos con varianza prácticamente 0 (en unidades de la VD, por el tamaño
# típico de la columna) o correlación de ±1.
mixed_singular <- function(vc, re, sigma2 = NULL) {
  unit <- if (!is.null(sigma2) && sigma2 > 0) sqrt(sigma2) else 1
  out <- list()
  for (k in seq_along(vc)) {
    S <- vc[[k]]; s <- sqrt(pmax(0, diag(S))); known <- attr(S, "known")
    size <- c(if (re[[k]]$int) 1, unlist(lapply(re[[k]]$blocks, function(M) sqrt(colMeans(M^2)))))
    zero <- s * size < 2e-3 * unit
    for (j in which(zero)) out[[length(out) + 1]] <- list(k = k, i = j, type = "zero")
    if (nrow(S) > 1) for (i in 2:nrow(S)) for (j in seq_len(i - 1)) if (known[i, j] && !zero[i] && !zero[j]) {
      r <- S[i, j] / (s[i] * s[j]); if (abs(r) > .9999) out[[length(out) + 1]] <- list(k = k, i = i, j = j, type = "cor", r = r)
    }
    # Tres o más efectos: dependencia lineal sin ninguna pareja perfecta.
    ok <- !zero
    if (!length(out) && sum(ok) > 2 && all(known[ok, ok])) {
      ev <- eigen(stats::cov2cor(S[ok, ok]), TRUE, TRUE)$values
      if (min(ev) < 1e-6) out[[length(out) + 1]] <- list(k = k, type = "rank")
    }
  }
  out
}

# Matriz de los efectos aleatorios de la agrupación k (intersección y pendientes).
mixed_Z <- function(re, n) lapply(re, function(r) do.call(cbind, c(if (r$int) list(matrix(1, n, 1)), r$blocks)))

# Inferencia ------------------------------------------------------------------------------

# Prepara los cálculos comunes de los grados de libertad.
mixed_inference <- function(fit, ddf = "satterthwaite") {
  fit$ddf <- if (fit$engine != "lmer") "z" else if (ddf == "kr" && fit$reml) "kr" else "satterthwaite"
  if (fit$ddf == "kr" && !requireNamespace("pbkrtest", quietly = TRUE)) mixed_error(
    "Los grados de libertad de Kenward-Roger necesitan el paquete de R pbkrtest: inst\u00e1lalo con install.packages(\"pbkrtest\") o usa los de Satterthwaite.",
    "Kenward-Roger degrees of freedom need the R package pbkrtest: install it with install.packages(\"pbkrtest\") or use Satterthwaite.")
  if (fit$ddf == "kr") { fit$V0 <- stats::vcov(fit$model); fit$Vkr <- pbkrtest::vcovAdj(fit$model) }
  fit
}

# Combinaciones lineales de los coeficientes (una por fila de L).
mixed_est <- function(fit, L) {
  L <- if (is.matrix(L)) L else matrix(L, 1)
  # Combinaciones que valen siempre 0 (el modelo no incluye ese efecto).
  nul <- rowSums(abs(L)) < 1e-10
  if (any(nul)) {
    out <- data.frame(est = rep(0, nrow(L)), se = NA_real_, df = NA_real_, t = NA_real_, p = NA_real_)
    if (!all(nul)) out[!nul, ] <- mixed_est(fit, L[!nul, , drop = FALSE])
    return(out)
  }
  est <- drop(L %*% fit$beta)
  if (fit$ddf == "satterthwaite") {
    r <- do.call(rbind, lapply(seq_len(nrow(L)), function(i) suppressMessages(lmerTest::contest1D(fit$model, L[i, ]))))
    return(data.frame(est = est, se = r[["Std. Error"]], df = r[["df"]], t = r[["t value"]], p = r[["Pr(>|t|)"]]))
  }
  V <- if (fit$ddf == "kr") as.matrix(fit$Vkr) else fit$V
  se <- sqrt(pmax(0, rowSums((L %*% V) * L)))
  df <- if (fit$ddf == "kr") vapply(seq_len(nrow(L)), function(i) as.numeric(pbkrtest::Lb_ddf(L[i, ], fit$V0, fit$Vkr)), 0) else rep(Inf, nrow(L))
  se[!is.finite(se)] <- NA
  t <- est / se
  data.frame(est = est, se = se, df = df, t = t, p = 2 * stats::pt(-abs(t), df))
}

# Prueba conjunta de las filas de L: F (modelos lineales) o χ² de Wald.
mixed_joint <- function(fit, L) {
  L <- if (is.matrix(L)) L else matrix(L, 1)
  if (fit$ddf != "z") {
    r <- suppressMessages(lmerTest::contestMD(fit$model, L, ddf = if (fit$ddf == "kr") "Kenward-Roger" else "Satterthwaite"))
    return(data.frame(stat = r[["F value"]], df1 = r[["NumDF"]], df2 = r[["DenDF"]], p = r[["Pr(>F)"]]))
  }
  e <- L %*% fit$beta; V <- L %*% fit$V %*% t(L)
  if (!all(is.finite(V))) return(data.frame(stat = NA_real_, df1 = nrow(L), df2 = NA_real_, p = NA_real_))
  q <- qr(V)$rank
  chi <- drop(t(e) %*% MASS_ginv(V) %*% e)
  data.frame(stat = chi, df1 = q, df2 = NA_real_, p = stats::pchisq(chi, q, lower.tail = FALSE))
}

# Filas L de las pruebas de tipo III: los coeficientes con codificación de
# desviación, expresados en los del modelo estimado.
mixed_type3 <- function(X, Xs) {
  K <- qr.solve(Xs, X)
  K[abs(K) < 1e-10] <- 0
  a <- attr(Xs, "assign")
  lapply(seq_len(max(0, a)), function(t) K[a == t, , drop = FALSE])
}

# Varianzas y tamaños del efecto ---------------------------------------------------------

# Varianza de la distribución en la escala del enlace (Nakagawa et al., 2017).
# `mu`: media en el modelo nulo, en la escala de la VD.
mixed_dist_var <- function(fam, fit, mu) switch(fam$dist,
  gaussian = , lognormal = fit$sigma2,
  binomial = if (fam$link == "logit") pi^2 / 3 else 1,
  poisson = log1p(1 / mu),
  nbinom = log1p(1 / mu + 1 / fit$disp),
  gamma = log1p(fit$disp^2),
  beta = , ordbeta = 1 / ((1 + fit$disp) * mu * (1 - mu)))

# Varianza media de los efectos aleatorios de cada agrupación (con pendientes,
# la media de z'Σz en los casos; Johnson, 2014).
mixed_re_var <- function(fit) {
  Z <- mixed_Z(fit$re, fit$n)
  vapply(seq_along(Z), function(k) { S <- fit$vc[[k]]; mean(rowSums((Z[[k]] %*% unclass(S)[, , drop = FALSE]) * Z[[k]])) }, 0)
}

mixed_null_mean <- function(fam, null) {
  if (fam$linear) return(NA_real_)
  v <- sum(mixed_re_var(null)); eta <- null$beta[1]
  if (fam$link == "log") exp(eta + v / 2) else stats::plogis(eta)
}

mixed_r2 <- function(fam, fit, mu) {
  vf <- stats::var(drop(fit$X %*% fit$beta)); vr <- sum(mixed_re_var(fit)); vd <- mixed_dist_var(fam, fit, mu)
  c(marginal = vf / (vf + vr + vd), conditional = (vf + vr) / (vf + vr + vd))
}

# Modelos anidados -------------------------------------------------------------------------

aic_of <- function(f, k = 2) -2 * f$ll + k * f$npar
mixed_ic <- function(f, n) c(aic = aic_of(f), bic = aic_of(f, log(n)))

# p de la razón de verosimilitudes al quitar un efecto aleatorio: con una sola
# varianza, mezcla al 50 % de χ² con df - 1 y df (la varianza está en el límite).
mixed_lrt_p <- function(chi, df, single) {
  chi <- max(0, chi)
  up <- stats::pchisq(chi, df, lower.tail = FALSE)
  if (!single) return(up)
  low <- if (df == 1) as.numeric(chi <= 0) else stats::pchisq(chi, df - 1, lower.tail = FALSE)
  if (chi <= 0) return(1)
  .5 * low + .5 * up
}

# Pruebas de cada efecto aleatorio: sin cada pendiente y, si la intersección no
# está correlacionada con pendientes, sin ella.
mixed_ranova <- function(sp, fit) {
  rows <- list()
  for (k in seq_along(fit$re)) {
    r <- fit$re[[k]]
    drop_one <- list()
    if (r$int && (!length(r$blocks) || !r$cor)) drop_one <- c(drop_one, list(list(i = 0L, k = 1L)))
    for (b in seq_along(r$blocks)) drop_one <- c(drop_one, list(list(i = b, k = ncol(r$blocks[[b]]))))
    for (o in drop_one) {
      re <- fit$re
      if (o$i == 0) re[[k]]$int <- FALSE else { re[[k]]$blocks <- re[[k]]$blocks[-o$i]; re[[k]]$slopes <- re[[k]]$slopes[-o$i] }
      if (!re[[k]]$int && !length(re[[k]]$blocks)) re <- re[-k]
      f0 <- tryCatch(mixed_fit(sp, re = re), comet_mixed_error = function(e) NULL)
      df <- if (is.null(f0)) NA else fit$npar - f0$npar
      chi <- if (is.null(f0)) NA else max(0, 2 * (fit$ll - f0$ll))
      rows[[length(rows) + 1]] <- list(k = k, i = o$i, chi = chi, df = df, exact = o$k == 1,
        p = if (is.na(chi)) NA else mixed_lrt_p(chi, df, o$k == 1), aic = if (is.null(f0)) NA else aic_of(f0))
    }
  }
  rows
}

# Bootstrap paramétrico de los coeficientes y de las varianzas.
mixed_boot_stat <- function(f) {
  c(f$beta, unlist(lapply(f$vc, function(S) { s <- sqrt(pmax(0, diag(S))); R <- S / outer(s, s); c(s, R[lower.tri(R)]) })), if (is.finite(f$sigma2)) sqrt(f$sigma2))
}
mixed_boot <- function(sp, fit, n_boot, seed, level, T) {
  progress <- getOption("comet.progress")
  with_local_seed(seed, {
    sims <- stats::simulate(fit$model, nsim = n_boot)
    out <- vector("list", n_boot)
    for (b in seq_len(n_boot)) {
      if (is.function(progress) && (b %% max(1, n_boot %/% 50) == 0)) progress(T(sprintf("bootstrap, %d de %d", b, n_boot), sprintf("bootstrap, %d of %d", b, n_boot)))
      r <- catch_all(if (fit$engine == "glmmTMB") { s2 <- sp; s2$y <- sims[[b]]; mixed_boot_stat(tmb_quick(s2, fit)) } else {
        m <- lme4::refit(fit$model, sims[[b]])
        mixed_boot_stat(list(beta = unname(lme4::fixef(m)), vc = mixed_vc(lme4::VarCorr(m), fit$re, fit$frame$cols),
                             sigma2 = if (is.finite(fit$sigma2)) stats::sigma(m)^2 else NA_real_))
      })
      if (!inherits(r$value, "error")) out[[b]] <- r$value
    }
    out <- do.call(rbind, out)
    q <- apply(out, 2, stats::quantile, probs = c((1 - level) / 2, (1 + level) / 2), na.rm = TRUE)
    list(ci = t(q), n = nrow(out))
  })
}

# Ejecuta con una semilla sin alterar la del usuario.
with_local_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv(), inherits = FALSE)
  on.exit(if (is.null(old)) suppressWarnings(rm(list = ".Random.seed", envir = globalenv())) else assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  expr
}

# IC de las DT y correlaciones de los efectos aleatorios. Con lme4, perfil de
# verosimilitud; con glmmTMB, Wald en escala logarítmica.
mixed_vc_ci <- function(fit, level) {
  if (fit$engine == "glmmTMB") return(tmb_vc_ci(fit, level))
  r <- catch_all(stats::confint(fit$model, parm = "theta_", method = "profile", oldNames = FALSE, level = level, quiet = TRUE))$value
  if (inherits(r, "error")) return(NULL)
  rn <- rownames(r)
  find <- function(k, i, j = NULL) {
    g <- paste0("g", k, "_"); cn <- fit$frame$cols[[k]]
    nm <- if (is.null(j)) sprintf("sd_%s|%s", cn[i], g) else c(sprintf("cor_%s.%s|%s", cn[i], cn[j], g), sprintf("cor_%s.%s|%s", cn[j], cn[i], g))
    h <- which(rn %in% nm)
    if (length(h)) r[h[1], ] else c(NA_real_, NA_real_)
  }
  list(find = find, sigma = if ("sigma" %in% rn) r["sigma", ] else c(NA_real_, NA_real_), method = "profile")
}

# Efectos aleatorios de cada grupo, con su error típico.
mixed_ranef <- function(fit) {
  r <- if (fit$engine == "glmmTMB") tmb_ranef(fit$model) else as.data.frame(lme4::ranef(fit$model, condVar = TRUE))
  r$k <- as.integer(sub("^g([0-9]+)_$", "\\1", as.character(r$grpvar)))
  lapply(seq_along(fit$re), function(k) {
    x <- r[r$k == k, ]; cn <- fit$frame$cols[[k]]; lv <- levels(fit$re[[k]]$f)
    M <- matrix(0, length(lv), length(cn), dimnames = list(lv, cn)); S <- M
    ij <- cbind(match(as.character(x$grp), lv), match(as.character(x$term), cn))
    M[ij] <- x$condval; S[ij] <- x$condsd
    list(value = M, se = S)
  })
}

# Residuos de cuantiles aleatorizados (Dunn y Smyth, 1996): uniformes si la
# distribución es adecuada. Condicionados a los efectos aleatorios.
mixed_uniform <- function(sp, fit, mu) {
  fam <- sp$fam; y <- sp$y
  d <- fit$disp; zi <- fit$zi
  n <- length(y)
  cdf <- switch(fam$dist,
    poisson = function(q) stats::ppois(q, mu), nbinom = function(q) stats::pnbinom(q, size = d, mu = mu),
    binomial = function(q) stats::pbinom(q, sp$trials %||% rep(1, n), mu),
    gamma = function(q) stats::pgamma(q, shape = 1 / d^2, scale = mu * d^2),
    beta = function(q) stats::pbeta(q, mu * d, (1 - mu) * d), ordbeta = NULL)
  if (fam$dist %in% c("gamma", "beta")) return(cdf(y))
  if (fam$dist == "ordbeta") return(tmb_ordbeta_uniform(fit, y))
  hi <- cdf(y); lo <- ifelse(y > 0, cdf(y - 1), 0)
  if (fam$zi) { hi <- zi + (1 - zi) * hi; lo <- ifelse(y > 0, zi + (1 - zi) * lo, 0) }
  with_local_seed(1, lo + stats::runif(n) * (hi - lo))
}

# Predictor lineal de cada caso, con los efectos aleatorios.
mixed_eta <- function(fit) unname(stats::predict(fit$model, type = "link"))
