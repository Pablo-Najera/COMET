# Modelos mixtos: lo que se estima con glmmTMB -------------------------------------------
#
# Solo se usa para lo que lme4 no estima: binomial negativa, exceso de ceros,
# gamma, beta y beta ordenada. Está aislado en este archivo: glmmTMB es AGPL-3,
# pero depende de TMB (solo GPL-2).

tmb_family <- function(fam) switch(fam$dist, poisson = stats::poisson(), nbinom = glmmTMB::nbinom2(), gamma = stats::Gamma(link = "log"),
                                    beta = glmmTMB::beta_family(), ordbeta = glmmTMB::ordbeta())

# Ajuste rápido (sin errores típicos y desde la solución del modelo elegido),
# para el bootstrap y para quitar grupos uno a uno.
tmb_quick <- function(sp, fit) {
  fr <- mixed_frame(sp, sp$X, sp$re)
  pf <- fit$model$fit$par
  start <- lapply(split(unname(pf), factor(names(pf), unique(names(pf)))), identity)
  m <- do.call(glmmTMB::glmmTMB, list(formula = fr$formula, data = fr$data, family = tmb_family(sp$fam), ziformula = if (sp$fam$zi) ~1 else ~0,
                                      se = FALSE, start = start))
  list(beta = tmb_beta(m), vc = tmb_vc(m, sp$re, fr$cols), sigma2 = NA_real_)
}

tmb_fit <- function(sp, X, re, fr) {
  fam <- sp$fam
  family <- tmb_family(fam)
  zf <- if (fam$zi) ~1 else ~0
  run <- function(ctl, start = NULL, map = NULL) do.call(glmmTMB::glmmTMB, c(list(formula = fr$formula, data = fr$data, family = family, ziformula = zf,
                                                                  control = ctl), if (!is.null(start)) list(start = start, map = map)))
  ctls <- list(glmmTMB::glmmTMBControl(), glmmTMB::glmmTMBControl(optimizer = stats::optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 2000)),
               glmmTMB::glmmTMBControl(optCtrl = list(iter.max = 5000, eval.max = 5000)))
  best <- NULL; tried <- 0L; err <- NULL
  for (ct in ctls) {
    r <- catch_all(run(ct)); tried <- tried + 1L
    if (inherits(r$value, "error")) { err <- r$value; next }
    m <- r$value
    # glmmTMB no da la log-verosimilitud si la hessiana no es definida positiva.
    ll <- -m$fit$objective
    ok <- m$fit$convergence == 0 && isTRUE(m$sdr$pdHess)
    if (is.finite(ll) && (is.null(best) || (ok && !best$ok) || (ok == best$ok && ll > best$ll + 1e-6))) best <- list(m = m, ok = ok, ll = ll)
    # Con una varianza en el límite, otros optimizadores no cambian nada.
    if (!is.null(best) && (best$ok || (length(re) && m$fit$convergence == 0 && length(mixed_singular(tmb_vc(m, re, fr$cols), re))))) break
  }
  if (is.null(best)) mixed_fail(err)
  m <- best$m
  vc <- tmb_vc(m, re, fr$cols)
  sing <- mixed_singular(vc, re)
  V <- unname(as.matrix(stats::vcov(m)$cond))
  # Con una varianza en el límite, la hessiana no es invertible: los errores
  # típicos se calculan con las varianzas fijadas en su estimación.
  if (length(re) && !best$ok && length(sing)) {
    th <- m$fit$parfull[names(m$fit$parfull) == "theta"]
    th <- pmax(th, -12)
    r <- catch_all(run(ctls[[1]], start = list(theta = unname(th)), map = list(theta = factor(rep(NA, length(th))))))
    if (!inherits(r$value, "error") && isTRUE(r$value$sdr$pdHess) && abs(-r$value$fit$objective - best$ll) < .01) {
      V <- unname(as.matrix(stats::vcov(r$value)$cond)); best$ok <- TRUE
    }
  }
  list(model = m, engine = "glmmTMB", beta = tmb_beta(m), V = V, vc = vc, X = X, re = re, frame = fr, sigma2 = NA_real_,
       disp = if (fam$dist == "poisson") NA_real_ else stats::sigma(m), zi = if (fam$zi) stats::plogis(unname(glmmTMB::fixef(m)$zi[1])) else 0,
       ll = best$ll, npar = length(m$fit$par), ok = best$ok && all(is.finite(V)), same = FALSE, tried = tried, singular = sing, reml = FALSE, n = nrow(X))
}

tmb_beta <- function(m) unname(glmmTMB::fixef(m)$cond)
tmb_vc <- function(m, re, cols) if (length(re)) mixed_vc(glmmTMB::VarCorr(m)$cond, re, cols) else list()
tmb_ranef <- function(m) { r <- suppressWarnings(as.data.frame(glmmTMB::ranef(m, condVar = TRUE))); r$condsd[!is.finite(r$condsd)] <- NA; r[r$component == "cond", ] }

tmb_vc_ci <- function(fit, level) {
  r <- catch_all(stats::confint(fit$model, parm = "theta_", level = level))$value
  if (inherits(r, "error")) return(NULL)
  rn <- rownames(r)
  find <- function(k, i, j = NULL) {
    g <- paste0("g", k, "_"); cn <- fit$frame$cols[[k]]
    has <- function(x) grepl(x, rn, fixed = TRUE)
    h <- if (is.null(j)) which(startsWith(rn, "Std.Dev.") & has(cn[i]) & grepl(paste0("\\|", g, "(\\.[0-9]+)?$"), rn))
         else which(startsWith(rn, "Cor.") & has(cn[i]) & has(cn[j]) & grepl(paste0("\\|", g), rn))
    if (length(h)) as.numeric(r[h[1], 1:2]) else c(NA_real_, NA_real_)
  }
  list(find = find, sigma = c(NA_real_, NA_real_), method = "wald")
}

# Beta ordenada: puntos de corte del 0 y del 1, media y cuantiles.
tmb_ordbeta_cuts <- function(fit) unname(fit$model$fit$par[names(fit$model$fit$par) == "psi"])
tmb_ordbeta_mean <- function(fit, eta) {
  k <- tmb_ordbeta_cuts(fit); p0 <- 1 - stats::plogis(eta - k[1]); p1 <- stats::plogis(eta - k[2])
  p1 + (1 - p0 - p1) * stats::plogis(eta)
}
tmb_ordbeta_uniform <- function(fit, y) {
  eta <- mixed_eta(fit); k <- tmb_ordbeta_cuts(fit); mu <- stats::plogis(eta)
  p0 <- 1 - stats::plogis(eta - k[1]); p1 <- stats::plogis(eta - k[2]); u <- with_local_seed(1, stats::runif(length(y)))
  ifelse(y <= 0, u * p0, ifelse(y >= 1, 1 - u * p1, p0 + (1 - p0 - p1) * stats::pbeta(y, mu * fit$disp, (1 - mu) * fit$disp)))
}
