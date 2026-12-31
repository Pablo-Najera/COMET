# Modelos mixtos: tablas y gráficos opcionales ---------------------------------------------
#
# Cada función recibe el contexto común (`cx`, de run_mixed_model()) y devuelve
# una lista de elementos de resultados.

# Comparación por pasos -------------------------------------------------------------------

mixed_out_steps <- function(cx) {
  if (!isTRUE(cx$o$steps)) return(list())
  T <- cx$T; sp <- cx$sp; fam <- cx$fam; spec <- cx$pr$spec
  if (is.null(cx$null_ml)) return(list(note(T("La comparaci\u00f3n por pasos necesita intersecciones aleatorias.", "The step-by-step comparison needs random intercepts."))))
  stage <- vapply(spec$fixed, `[[`, 1L, "stage")
  a <- attr(sp$X, "assign")
  vi_lev <- function(p) if (p %in% names(cx$pr$layout$vi)) cx$pr$layout$vi[[p]]$level else "x"
  low_slope <- function(p) all(vapply(p, vi_lev, "") == "")
  re_at <- function(which) {
    r <- lapply(sp$re, function(r) { k <- vapply(r$slopes, function(p) if (low_slope(p)) which >= 2 else which >= 3, TRUE)
      r$blocks <- r$blocks[k]; r$slopes <- r$slopes[k]; r })
    Filter(function(r) r$int || length(r$blocks) > 0, r)
  }
  steps <- list(list(name = T("+ VI de la observaci\u00f3n", "+ observation-level IVs"), fix = 1L, re = 1L),
                list(name = T("+ Pendientes aleatorias", "+ random slopes"), fix = 1L, re = 2L),
                list(name = T("+ VI de niveles superiores", "+ higher-level IVs"), fix = 2L, re = 3L),
                list(name = T("+ Interacciones entre niveles", "+ cross-level interactions"), fix = 3L, re = 3L))
  grp <- vapply(cx$re0, `[[`, "", "group")
  row <- function(name, f, prev, single = FALSE, random = FALSE) {
    r <- mixed_r2(fam, f, cx$mu0)
    chi <- if (is.null(prev)) NA else max(0, 2 * (f$ll - prev$ll)); df <- if (is.null(prev)) NA else f$npar - prev$npar
    gn <- vapply(f$re, `[[`, "", "group")
    vars <- stats::setNames(lapply(grp, function(g) { k <- match(g, gn); if (is.na(k) || !f$re[[k]]$int) NA_real_ else f$vc[[k]][1, 1] }), paste0("v_", seq_along(grp)))
    cbind(data.frame(name = name, aic = aic_of(f) - 2 * cx$jac, bic = aic_of(f, log(cx$n)) - 2 * cx$jac, chi = chi, df = df,
                     p = if (is.na(chi)) NA else if (random) mixed_lrt_p(chi, df, single) else stats::pchisq(chi, df, lower.tail = FALSE),
                     r2m = r[[1]], r2c = r[[2]], stringsAsFactors = FALSE), as.data.frame(vars), data.frame(v_res = if (fam$linear) f$sigma2 else NA_real_))
  }
  prev <- cx$null_ml; rows <- list(row(T("Nulo", "Null"), prev, NULL)); last <- c(1L, 1L); bad <- !prev$ok; rnd <- FALSE; naive <- FALSE
  ncols <- function(re) sum(vapply(re, function(r) r$int + sum(vapply(r$blocks, ncol, 0L)), 0))
  n_prev <- 1L; re_prev <- cx$re0
  for (st in steps) {
    keep <- a == 0 | a %in% which(stage <= st$fix)
    re <- re_at(st$re)
    if (sum(keep) == n_prev && ncols(re) == ncols(re_prev)) next
    cx$step_msg(paste("comparaci\u00f3n por pasos:", st$name), paste("step-by-step comparison:", st$name))
    f <- mixed_fit(sp, X = sp$X[, keep, drop = FALSE], re = re, reml = FALSE)
    only_random <- sum(keep) == n_prev
    single <- ncols(re) - ncols(re_prev) == 1
    if (only_random) { if (single) rnd <- TRUE else naive <- TRUE }
    rows[[length(rows) + 1]] <- row(st$name, f, prev, single, only_random)
    prev <- f; n_prev <- sum(keep); re_prev <- re; bad <- bad || !f$ok
  }
  tab <- do.call(rbind, rows); attr(tab, "values") <- tab
  list(result_table(tab, c(list(res_col("name", T("Modelo", "Model"), "text"), res_col("aic", "AIC"), res_col("bic", "BIC"), res_col("chi", "\u03c7\u00b2"),
      res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"), res_col("r2m", T("*R*\u00b2 marg.", "Marg. *R*\u00b2"), "number_nolead"),
      res_col("r2c", T("*R*\u00b2 cond.", "Cond. *R*\u00b2"), "number_nolead")),
      lapply(seq_along(grp), function(k) res_col(paste0("v_", k), paste0("*Var*(", grp[k], ")"))), if (fam$linear) list(res_col("v_res", T("*Var*(residual)", "*Var*(residual)")))),
    title = T("Comparaci\u00f3n de modelos por pasos", "Step-by-step model comparison"),
    notes = c(T("\u03c7\u00b2: raz\u00f3n de verosimilitudes frente a la fila anterior. Todos los modelos se estiman con ML y con los mismos casos.",
                "\u03c7\u00b2: likelihood ratio against the previous row. All models are estimated with ML and with the same cases."),
              T("*Var*: varianza de las intersecciones de cada agrupaci\u00f3n.", "*Var*: variance of the intercepts of each grouping."),
              if (rnd) T("En el paso de las pendientes aleatorias, *p* corregido (mezcla de \u03c7\u00b2), porque una varianza no puede ser negativa.",
                         "In the random slopes step, corrected *p* (\u03c7\u00b2 mixture), because a variance cannot be negative."),
              if (naive) T("En el paso de las pendientes aleatorias se a\u00f1aden varias varianzas: el *p* no est\u00e1 corregido y es conservador.",
                           "Several variances are added in the random slopes step: *p* is not corrected and is conservative."),
              if (bad) T("Alguno de los modelos no ha convergido.", "Some of the models have not converged."))))
}

mixed_out_ranova <- function(cx) {
  if (!isTRUE(cx$o$ranova)) return(list())
  T <- cx$T
  cx$step_msg("pruebas de los efectos aleatorios", "tests of the random effects")
  r <- mixed_ranova(cx$sp, cx$fit)
  tab <- do.call(rbind, lapply(r, function(x) {
    re <- cx$sp$re[[x$k]]
    data.frame(group = cx$gname[x$k], term = if (x$i == 0) T("Intersecciones", "Intercepts") else paste(re$slopes[[x$i]], collapse = mixed_times),
               aic = x$aic - 2 * cx$jac, chi = x$chi, df = x$df, p = x$p, stringsAsFactors = FALSE)
  }))
  attr(tab, "values") <- tab
  skip <- cx$gname[vapply(cx$sp$re, function(r) r$int && r$cor && length(r$blocks) > 0, TRUE)]
  list(result_table(tab, list(res_col("group", T("Agrupaci\u00f3n", "Grouping"), "text"), res_col("term", T("Efecto que se quita", "Effect removed"), "text"),
      res_col("aic", T("AIC sin \u00e9l", "AIC without it")), res_col("chi", "\u03c7\u00b2"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
    title = T("Pruebas de los efectos aleatorios", "Tests of the random effects"),
    notes = c(T(paste0("Raz\u00f3n de verosimilitudes entre el modelo elegido y el mismo sin cada efecto (y sus correlaciones)", if (cx$fit$reml) ", con REML." else "."),
                paste0("Likelihood ratio between the chosen model and the same model without each effect (and its correlations)", if (cx$fit$reml) ", with REML." else ".")),
      if (any(vapply(r, `[[`, TRUE, "exact"))) T("*p* corregido con una mezcla de \u03c7\u00b2 (Stram y Lee, 1994), porque una varianza no puede ser negativa.",
                                                 "*p* corrected with a \u03c7\u00b2 mixture (Stram & Lee, 1994), because a variance cannot be negative."),
      if (!all(vapply(r, `[[`, TRUE, "exact"))) T("Las pendientes de factores con tres o m\u00e1s categor\u00edas tienen varias varianzas: su *p* no est\u00e1 corregido y es conservador.",
                                                  "Slopes of factors with three or more categories have several variances: their *p* is not corrected and is conservative."),
      if (length(skip)) T(sprintf("Las intersecciones de %s no se contrastan porque est\u00e1n correlacionadas con pendientes.", paste(skip, collapse = ", ")),
                          sprintf("The intercepts of %s are not tested because they are correlated with slopes.", paste(skip, collapse = ", "))))))
}

mixed_out_boot <- function(cx) {
  if (!isTRUE(cx$o$boot)) return(list())
  T <- cx$T
  b <- mixed_boot(cx$sp, cx$fit, as.integer(cx$o$n_boot), as.integer(cx$o$seed), cx$level, T)
  est <- mixed_boot_stat(cx$fit)
  lab <- c(vapply(colnames(cx$sp$X), mixed_label, "", T = T),
    unlist(lapply(seq_along(cx$fit$vc), function(k) { nm <- cx$rl[[k]]; g <- cx$gname[k]; m <- outer(nm, nm, function(a, c) paste0("*r*(", c, ", ", a, "), ", g))
      c(paste0(T("*DT*(", "*SD*("), nm, "), ", g), m[lower.tri(m)]) })), if (cx$fam$linear) T("*DT*(residual)", "*SD*(residual)"))
  ok <- !(is.nan(est))
  tab <- data.frame(term = lab, est = est, low = b$ci[, 1], high = b$ci[, 2], stringsAsFactors = FALSE)
  # Correlaciones que no se estiman (0 exacto por construcción).
  tab <- tab[ok & !(tab$est == 0 & tab$low == 0 & tab$high == 0 & grepl("^\\*r\\*", tab$term)), ]
  attr(tab, "values") <- tab
  list(result_table(tab, list(res_col("term", T("Par\u00e1metro", "Parameter"), "text", markup = TRUE), res_col("est", T("Estimaci\u00f3n", "Estimate")), res_col("ci", cx$ci_title, "ci")),
    title = T("IC con bootstrap param\u00e9trico", "Parametric bootstrap CIs"),
    notes = T(sprintf("IC percentil con %d muestras v\u00e1lidas de %d; semilla: %d.", b$n, as.integer(cx$o$n_boot), as.integer(cx$o$seed)),
              sprintf("Percentile CI with %d valid samples out of %d; seed: %d.", b$n, as.integer(cx$o$n_boot), as.integer(cx$o$seed)))))
}

# Supuestos ------------------------------------------------------------------------------------

mixed_mu <- function(cx) { # media condicionada, en la escala de la distribución (sin la parte de ceros)
  if (cx$fam$linear) unname(stats::fitted(cx$fit$model)) else cx$fam$inv(mixed_eta(cx$fit))
}

mixed_out_assumptions <- function(cx) {
  T <- cx$T; o <- cx$o; fam <- cx$fam; fit <- cx$fit; sp <- cx$sp; out <- list(); rows <- list(); notes <- character(0)
  add <- function(...) rows[[length(rows) + 1]] <<- assumption_row(...)
  int <- function(x) format_number(x, 0, cx$lang)
  mu <- mixed_mu(cx)
  if (fam$linear) {
    e <- sp$y - mu
    if (isTRUE(o$normality)) { w <- shapiro_safe(e); add(T("Normalidad de los residuos (*W* de Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk *W*)"), T("Residuos", "Residuals"), w[["W"]], w[["p"]]) }
    if (isTRUE(o$homosced)) {
      if (stats::sd(mu) > 1e-8) {
        r2 <- stats::cor(e^2, mu)^2
        add(T("Homocedasticidad (\u03c7\u00b2 de Breusch-Pagan)", "Homoscedasticity (Breusch-Pagan \u03c7\u00b2)"), T("Frente a los pronosticados", "Against predicted values"), cx$n * r2, stats::pchisq(cx$n * r2, 1, lower.tail = FALSE), df = "1")
      }
      g <- utils::tail(cx$pr$layout$chain, 1); f <- cx$pr$layout$eff[[g]]
      k <- f %in% names(which(table(f) >= 3))
      if (length(unique(f[k])) > 1) {
        lv <- levene_test(e[k], f[k], "median")
        add(T("Homocedasticidad (*F* de Levene)", "Homoscedasticity (Levene's *F*)"), T(paste("Entre grupos de", g), paste("Between groups of", g)), lv$F, lv$p, df = paste0(int(lv$df1), ", ", int(lv$df2)))
        notes <- c(notes, T("Levene con las medianas, en los grupos con al menos tres observaciones.", "Levene's test with medians, in groups with at least three observations."))
      }
    }
  } else {
    if (isTRUE(o$dist_check) && fam$type != "binary") {
      u <- mixed_uniform(sp, fit, mu)
      ks <- suppressWarnings(stats::ks.test(u, "punif"))
      add(T("Distribuci\u00f3n (*D* de Kolmogorov-Smirnov)", "Distribution (Kolmogorov-Smirnov *D*)"), T("Residuos de cuantiles", "Quantile residuals"), unname(ks$statistic), ks$p.value)
      notes <- c(notes, T("Residuos de cuantiles aleatorizados (Dunn y Smyth, 1996): uniformes si la distribuci\u00f3n es adecuada.", "Randomized quantile residuals (Dunn & Smyth, 1996): uniform if the distribution is adequate."))
    }
    if (isTRUE(o$overdispersion) && (fam$type == "count" || fam$type == "trials")) {
      m <- (1 - fit$zi) * mu
      v <- switch(fam$dist, poisson = mu, nbinom = mu + mu^2 / fit$disp, binomial = sp$trials * mu * (1 - mu))
      if (fam$dist == "binomial") m <- sp$trials * mu
      if (fam$zi) v <- (1 - fit$zi) * (v + fit$zi * mu^2)
      chi <- sum((sp$y - m)^2 / v); df <- cx$n - fit$npar
      add(T("Sobredispersi\u00f3n (\u03c7\u00b2 de Pearson)", "Overdispersion (Pearson \u03c7\u00b2)"), T(sprintf("Raz\u00f3n = %s", cx$fnum(chi / df)), sprintf("Ratio = %s", cx$fnum(chi / df))), chi, stats::pchisq(chi, df, lower.tail = FALSE), df = int(df))
      if (chi / df > 1.2 && stats::pchisq(chi, df, lower.tail = FALSE) < .05) notes <- c(notes, if (fam$dist == "poisson")
        T("**Hay m\u00e1s dispersi\u00f3n de la que admite la Poisson**: prueba con la binomial negativa.", "**There is more dispersion than the Poisson allows**: try the negative binomial.") else if (fam$dist == "binomial")
        T("**Hay m\u00e1s dispersi\u00f3n de la que admite la binomial**: los errores t\u00edpicos pueden ser demasiado peque\u00f1os.", "**There is more dispersion than the binomial allows**: the standard errors may be too small."))
    }
    if (isTRUE(o$zero_check) && fam$type == "count") {
      p0 <- if (fam$dist == "poisson") stats::dpois(0, mu) else stats::dnbinom(0, size = fit$disp, mu = mu)
      p0 <- fit$zi + (1 - fit$zi) * p0
      ob <- sum(sp$y == 0); ex <- sum(p0); z <- (ob - ex) / sqrt(sum(p0 * (1 - p0))); p <- stats::pnorm(z, lower.tail = FALSE)
      add(T("Exceso de ceros (*z*)", "Excess zeros (*z*)"), T(sprintf("Observados: %s; esperados: %s", int(ob), int(ex)), sprintf("Observed: %s; expected: %s", int(ob), int(ex))), z, p)
      if (p < .05 && !fam$zi && ob > 1.05 * ex) notes <- c(notes, T("**Hay m\u00e1s ceros de los esperados**: prueba a marcar \u00abExceso de ceros\u00bb (o la binomial negativa).", "**There are more zeros than expected**: try selecting \u201cExcess zeros\u201d (or the negative binomial)."))
    }
  }
  if (isTRUE(o$ranef_normality)) {
    re <- mixed_ranef(fit)
    for (k in seq_along(re)) for (i in seq_len(ncol(re[[k]]$value))) {
      w <- shapiro_safe(re[[k]]$value[, i])
      if (is.finite(w[["W"]])) add(T("Normalidad de los efectos aleatorios (*W* de Shapiro-Wilk)", "Normality of random effects (Shapiro-Wilk *W*)"), paste0(cx$gname[k], ": ", cx$rl[[k]][i]), w[["W"]], w[["p"]])
    }
  }
  if (length(rows)) out[[1]] <- assumption_table(rows, cx$lang, notes = notes)
  # Colinealidad (GVIF de Fox y Monette con la matriz de covarianzas de los coeficientes).
  terms <- names(cx$pr$spec$fixed)
  if (isTRUE(o$collinearity) && length(terms) > 1 && all(is.finite(fit$V)) && all(diag(fit$V) > 0)) {
    a <- attr(sp$X, "assign")[-1]; R <- tryCatch(stats::cov2cor(fit$V[-1, -1, drop = FALSE]), error = function(e) NULL)
    if (!is.null(R) && all(is.finite(R))) {
      g <- vapply(seq_along(terms), function(t) { j <- a == t; det(R[j, j, drop = FALSE]) * det(R[!j, !j, drop = FALSE]) / det(R) }, 0)
      df <- as.integer(table(factor(a, seq_along(terms))))
      vt <- data.frame(term = terms, tol = 1 / g, vif = g, df = df, adj = g^(1 / (2 * df)), stringsAsFactors = FALSE); attr(vt, "values") <- vt
      multi <- any(df > 1)
      out[[length(out) + 1]] <- result_table(vt, c(list(res_col("term", T("Efecto", "Effect"), "text"), res_col("tol", T("Tolerancia", "Tolerance"), "number_nolead"), res_col("vif", if (multi) "GVIF" else "VIF")),
          if (multi) list(res_col("df", T("*gl*", "*df*"), "integer"), res_col("adj", "GVIF^1/(2*gl*)^"))), title = T("Colinealidad", "Collinearity"),
        notes = c(if (multi) T("GVIF: VIF generalizado de Fox y Monette (1992), para efectos con varias columnas.", "GVIF: generalized VIF of Fox and Monette (1992), for effects with several columns."),
                  if (any(grepl(mixed_times, terms, fixed = TRUE))) T("Con interacciones sin centrar, los VIF de sus componentes suelen ser altos.", "With uncentered interactions, their components' VIFs are usually high.")))
    }
  }
  out
}

mixed_out_influence <- function(cx) {
  if (!isTRUE(cx$o$influence)) return(list())
  T <- cx$T; sp <- cx$sp; fit <- cx$fit; out <- list()
  for (k in seq_along(sp$re)) {
    g <- cx$gname[k]; f <- sp$re[[k]]$f; lv <- levels(f)
    if (length(lv) > 300) { out[[length(out) + 1]] <- note(T(sprintf("%s tiene m\u00e1s de 300 grupos: no se calcula la influencia de cada uno.", g), sprintf("%s has more than 300 groups: the influence of each one is not computed.", g))); next }
    if (!all(is.finite(fit$V))) next
    Vi <- MASS_ginv(fit$V)
    cook <- vapply(seq_along(lv), function(i) {
      if (i %% 5 == 1) cx$step_msg(sprintf("influencia de %s, %d de %d", g, i, length(lv)), sprintf("influence of %s, %d of %d", g, i, length(lv)))
      keep <- f != lv[i]; s2 <- sp
      s2$y <- sp$y[keep]; s2$trials <- sp$trials[keep]; s2$offset <- sp$offset[keep]
      s2$X <- sp$X[keep, , drop = FALSE]
      s2$re <- lapply(sp$re, function(r) { r$f <- droplevels(r$f[keep]); r$blocks <- lapply(r$blocks, function(M) M[keep, , drop = FALSE]); r })
      if (qr(s2$X)$rank < ncol(s2$X)) return(NA_real_)
      f2 <- if (fit$engine == "glmmTMB") catch_all(tmb_quick(s2, fit))$value else tryCatch(mixed_fit(s2), comet_mixed_error = function(e) NULL)
      if (is.null(f2) || inherits(f2, "error")) return(NA_real_)
      d <- fit$beta - f2$beta
      drop(t(d) %*% Vi %*% d) / length(d)
    }, 0)
    cut <- 4 / length(lv)
    tab <- data.frame(g = lv, n = as.integer(table(f)), cook = cook, stringsAsFactors = FALSE); all <- tab
    tab <- tab[order(-tab$cook), ]; tab <- utils::head(tab, max(5, min(20, sum(tab$cook > cut, na.rm = TRUE)))); attr(tab, "values") <- all
    out[[length(out) + 1]] <- result_table(tab, list(res_col("g", g, "text"), res_col("n", "*n*", "integer"), res_col("cook", T("Distancia de Cook", "Cook's distance"))),
      title = paste0(T("Grupos influyentes: ", "Influential groups: "), g),
      notes = c(T(sprintf("Cambio de los coeficientes fijos al quitar cada grupo. Conviene revisar los que superan 4 / n.\u00ba de grupos (%s): %d.", cx$fnum(cut), sum(cook > cut, na.rm = TRUE)),
                  sprintf("Change in the fixed coefficients when each group is removed. Those above 4 / number of groups (%s) should be examined: %d.", cx$fnum(cut), sum(cook > cut, na.rm = TRUE))),
        if (anyNA(cook)) T("En alg\u00fan caso, el modelo sin el grupo no se puede estimar.", "In some cases, the model without the group cannot be estimated.")))
  }
  out
}

# Medias y comparaciones -------------------------------------------------------------------------

mixed_grid <- function(mm, fs) {
  g <- expand.grid(mm$xlev[fs], KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  list(combos = g, L = mixed_rows(mm, as.list(g)))
}

mixed_out_means <- function(cx) {
  T <- cx$T; o <- cx$o; fam <- cx$fam; fit <- cx$fit; mm <- cx$mm; out <- list(); level <- cx$level
  used <- intersect(names(mm$xlev), unique(unlist(mm$terms)))
  if (!length(used)) return(out)
  lin <- fam$linear; tn <- if (lin) "*t*" else "*z*"
  rat <- if (isTRUE(o$ratios)) fam$ratio     # diferencias como razones
  q_of <- function(df, l = level) stats::qt((1 + l) / 2, df)
  sd_tot <- if (fam$type == "continuous") sqrt(sum(mixed_re_var(fit)) + fit$sigma2)
  df_col <- if (lin) list(res_col("df", T("*gl*", "*df*")))
  adj_name <- function(a) adjust_name(a, cx$lang)
  scale_note <- if (!is.null(rat)) T(sprintf("Comparaciones en la escala del enlace, presentadas como razones (%s).", rat), sprintf("Comparisons on the link scale, presented as ratios (%s).", rat)) else if (!lin) T("Diferencias en la escala del enlace.", "Differences on the link scale.")
  d_note <- if (!is.null(sd_tot)) T("*d* = diferencia / ra\u00edz de la suma de todas las varianzas, incluidas las de los efectos aleatorios (Westfall et al., 2014).",
                                    "*d* = difference / square root of the sum of all variances, including those of the random effects (Westfall et al., 2014).")
  est_cols <- function() if (is.null(rat)) list(res_col("est", T("Diferencia", "Difference")), res_col("se", T("*ET*", "*SE*"))) else list(res_col("est", rat))
  tr <- function(x) if (is.null(rat)) x else exp(x)
  blank <- function(tab, cols) { for (cl in cols) { k <- tab[[cl]]; tab[[cl]][c(FALSE, k[-1] == k[-length(k)])] <- "" }; tab }
  if (isTRUE(o$emm)) for (f in used) {
    g <- mixed_grid(mm, f); r <- mixed_est(fit, g$L); q <- q_of(r$df)
    tab <- data.frame(f = g$combos[[f]], m = mixed_mean(fam, fit, r$est), se = r$se, low = mixed_mean(fam, fit, r$est - q * r$se), high = mixed_mean(fam, fit, r$est + q * r$se), stringsAsFactors = FALSE)
    attr(tab, "values") <- tab
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("f", f, "text"), res_col("m", if (fam$type %in% c("binary", "trials")) T("Probabilidad", "Probability") else if (fam$dist == "lognormal") T("Media geom\u00e9trica", "Geometric mean") else T("Media", "Mean"))),
        if (fam$type == "continuous") list(res_col("se", T("*ET*", "*SE*"))), list(res_col("ci", cx$ci_title, "ci"))), title = paste0(T("Medias marginales estimadas: ", "Estimated marginal means: "), f),
      notes = c(T("Con las VI continuas en su media y promediando las categor\u00edas de los dem\u00e1s factores.", "With continuous IVs at their mean and averaging over the categories of the other factors."),
                if (!lin) T("Para un grupo medio (efectos aleatorios iguales a 0), en la escala de la VD.", "For an average group (random effects equal to 0), on the DV scale.")))
  }
  cf <- intersect(o$contrast_factors, used)
  if (length(cf)) {
    tab <- do.call(rbind, lapply(cf, function(f) {
      g <- mixed_grid(mm, f); cw <- contrast_weights(o$contrast_type, g$combos[[f]], cx$lang); r <- mixed_est(fit, cw$C %*% g$L); q <- q_of(r$df)
      data.frame(factor = c(f, rep("", nrow(r) - 1)), contrast = cw$label, est = tr(r$est), se = r$se, low = tr(r$est - q * r$se), high = tr(r$est + q * r$se), t = r$t, df = r$df, p = r$p, stringsAsFactors = FALSE) }))
    attr(tab, "values") <- tab
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("factor", T("Factor", "Factor"), "text"), res_col("contrast", T("Contraste", "Contrast"), "text")), est_cols(), list(res_col("ci", cx$ci_title, "ci"), res_col("t", tn)), df_col, list(res_col("p", "*p*", "p"))),
      title = T("Contrastes planificados", "Planned contrasts"), notes = c(if (o$contrast_type == "polynomial") T("Coeficientes polin\u00f3micos ortonormales.", "Orthonormal polynomial coefficients."),
        T("Sobre las medias marginales estimadas; *p* sin corregir.", "On estimated marginal means; uncorrected *p*."), scale_note))
  }
  ph <- intersect(o$posthoc_terms, used)
  methods <- Filter(function(m) isTRUE(o[[paste0("ph_", m)]]), c("tukey", "bonferroni", "holm", "scheffe", "bh", "by", "none"))
  if (length(ph) && length(methods)) {
    tab <- do.call(rbind, lapply(ph, function(f) {
      g <- mixed_grid(mm, f); lv <- g$combos[[f]]; pw <- pairwise_matrix(lv); r <- mixed_est(fit, pw$C %*% g$L)
      crit <- adjust_crit(level, r$df, length(lv), nrow(pw$C), methods[1])
      row <- data.frame(factor = c(f, rep("", nrow(r) - 1)), comparison = pw$label, est = tr(r$est), se = r$se, low = tr(r$est - crit * r$se), high = tr(r$est + crit * r$se), t = r$t, df = r$df, d = if (is.null(sd_tot)) NA else r$est / sd_tot, stringsAsFactors = FALSE)
      for (mt in methods) row[[paste0("p_", mt)]] <- adjust_p(r$t, r$df, r$p, length(lv), mt)
      row }))
    attr(tab, "values") <- tab
    short <- vapply(methods, function(m) switch(m, bh = "BH", by = "BY", adj_name(m)), "")
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("factor", T("Factor", "Factor"), "text"), res_col("comparison", T("Comparaci\u00f3n", "Comparison"), "text")), est_cols(),
        if (isTRUE(o$ph_ci)) list(res_col("ci", cx$ci_title, "ci")), list(res_col("t", tn)), df_col, if (isTRUE(o$ph_d) && !is.null(sd_tot)) list(res_col("d", "*d*")),
        lapply(seq_along(methods), function(i) res_col(paste0("p_", methods[i]), paste0("*p*~", short[i], "~"), "p"))), title = T("Comparaciones post hoc", "Post hoc comparisons"),
      notes = c(T("Entre medias marginales estimadas.", "Between estimated marginal means."),
        if (isTRUE(o$ph_ci)) (if (fdr_method(methods[1]) || methods[1] == "none") T("IC sin ajustar.", "Unadjusted CIs.") else T(sprintf("IC ajustados por %s.", short[1]), sprintf("CIs adjusted by %s.", short[1]))),
        if (any(fdr_method(methods))) T("BH = Benjamini-Hochberg y BY = Benjamini-Yekutieli.", "BH = Benjamini-Hochberg and BY = Benjamini-Yekutieli."), scale_note, if (isTRUE(o$ph_d)) d_note))
  }
  sf <- intersect(o$se_factors, used)
  if (length(sf) >= 2) {
    g <- mixed_grid(mm, sf); cb <- g$combos; adj <- o$se_adjust
    if (isTRUE(o$se_evaluate)) {
      ft <- list(); pt <- list()
      for (f in sf) { oth <- setdiff(sf, f); key <- do.call(paste, c(cb[oth], sep = "\r"))
        for (k in unique(key)) {
          idx <- which(key == k); lab <- paste(vapply(oth, function(x) paste(x, "=", cb[[x]][idx[1]]), ""), collapse = ", ")
          pw <- pairwise_matrix(cb[[f]][idx]); L <- pw$C %*% g$L[idx, , drop = FALSE]
          j <- mixed_joint(fit, (diag(length(idx))[-length(idx), , drop = FALSE] - diag(length(idx))[-1, , drop = FALSE]) %*% g$L[idx, , drop = FALSE])
          ft[[length(ft) + 1]] <- cbind(data.frame(effect = f, at = lab, stringsAsFactors = FALSE), j)
          r <- mixed_est(fit, L); crit <- adjust_crit(level, r$df, length(idx), nrow(L), adj)
          pt[[length(pt) + 1]] <- data.frame(effect = f, at = lab, comparison = pw$label, est = tr(r$est), se = r$se, low = tr(r$est - crit * r$se), high = tr(r$est + crit * r$se), t = r$t, df = r$df,
            p = adjust_p(r$t, r$df, r$p, length(idx), adj), d = if (is.null(sd_tot)) NA else r$est / sd_tot, stringsAsFactors = FALSE)
        } }
      vals <- do.call(rbind, ft); tab <- blank(vals, "effect"); attr(tab, "values") <- vals
      out[[length(out) + 1]] <- result_table(tab, c(list(res_col("effect", T("Efecto de", "Effect of"), "text"), res_col("at", T("En", "At"), "text"), res_col("stat", if (lin) "*F*" else "\u03c7\u00b2")),
          if (lin) list(res_col("df1", T("*gl*~1~", "*df*~1~"), "integer"), res_col("df2", T("*gl*~2~", "*df*~2~"))) else list(res_col("df1", T("*gl*", "*df*"), "integer")), list(res_col("p", "*p*", "p"))),
        title = T("Efectos simples (omnibus)", "Simple effects (omnibus)"), notes = T("Prueba conjunta de las diferencias entre las categor\u00edas de cada factor en cada categor\u00eda del otro.", "Joint test of the differences between the categories of each factor at each category of the other."))
      vals <- do.call(rbind, pt); tab <- blank(vals, c("effect", "at")); attr(tab, "values") <- vals
      out[[length(out) + 1]] <- result_table(tab, c(list(res_col("effect", T("Efecto de", "Effect of"), "text"), res_col("at", T("En", "At"), "text"), res_col("comparison", T("Comparaci\u00f3n", "Comparison"), "text")), est_cols(),
          list(res_col("ci", cx$ci_title, "ci"), res_col("t", tn)), df_col, list(res_col("p", "*p*", "p")), if (!is.null(sd_tot)) list(res_col("d", "*d*"))), title = T("Efectos simples (por parejas)", "Simple effects (pairwise)"),
        notes = c(if (fdr_method(adj) || adj == "none") T(sprintf("Correcci\u00f3n de *p* dentro de cada efecto simple: %s; IC sin corregir.", adj_name(adj)), sprintf("Correction of *p* within each simple effect: %s; uncorrected CIs.", adj_name(adj))) else
          T(sprintf("*p* e IC corregidos por %s dentro de cada efecto simple.", adj_name(adj)), sprintf("*p* and CIs corrected by %s within each simple effect.", adj_name(adj))), scale_note, d_note))
    }
    has_int <- any(vapply(mm$terms, function(p) all(sf[1:2] %in% p), TRUE))
    if (isTRUE(o$se_compare) && !has_int) out[[length(out) + 1]] <- note(T(
      sprintf("Los efectos simples no se comparan entre s\u00ed porque el modelo no incluye la interacci\u00f3n %s \u00d7 %s.", sf[1], sf[2]),
      sprintf("The simple effects are not compared with each other because the model does not include the %s \u00d7 %s interaction.", sf[1], sf[2])))
    if (isTRUE(o$se_compare) && has_int) {
      A <- sf[1]; B <- sf[2]; C3 <- if (length(sf) > 2) sf[3]; ca <- o$se_compare_adjust
      pa <- pairwise_matrix(mm$xlev[[A]]); pb <- pairwise_matrix(mm$xlev[[B]]); rows <- list()
      for (ck in if (is.null(C3)) "" else mm$xlev[[C3]]) {
        W <- list(); lab <- list()
        for (jb in seq_along(pb$i)) for (ja in seq_along(pa$i)) {
          w <- pa$C[ja, match(cb[[A]], mm$xlev[[A]])] * pb$C[jb, match(cb[[B]], mm$xlev[[B]])] * (if (is.null(C3)) 1 else as.numeric(cb[[C3]] == ck))
          W[[length(W) + 1]] <- w; lab[[length(lab) + 1]] <- data.frame(a = pa$label[ja], b = pb$label[jb], stringsAsFactors = FALSE) }
        W <- do.call(rbind, W); r <- mixed_est(fit, W %*% g$L)
        p <- stats::p.adjust(r$p, padj_method(ca)); crit <- if (ca == "none" || fdr_method(ca)) q_of(r$df) else stats::qt(1 - (1 - level) / (2 * nrow(W)), r$df)
        rows[[length(rows) + 1]] <- cbind(data.frame(c3 = ck, stringsAsFactors = FALSE), do.call(rbind, lab), data.frame(est = tr(r$est), se = r$se, low = tr(r$est - crit * r$se), high = tr(r$est + crit * r$se), t = r$t, df = r$df, p = p))
      }
      vals <- do.call(rbind, rows); tab <- blank(vals, "c3"); attr(tab, "values") <- vals
      out[[length(out) + 1]] <- result_table(tab, c(if (!is.null(C3)) list(res_col("c3", C3, "text")), list(res_col("a", A, "text"), res_col("b", B, "text")), est_cols(), list(res_col("ci", cx$ci_title, "ci"), res_col("t", tn)), df_col, list(res_col("p", "*p*", "p"))),
        title = T("Comparaci\u00f3n entre efectos simples", "Comparison between simple effects"),
        notes = c(if (is.null(rat)) T(sprintf("Diferencia de diferencias. Correcci\u00f3n: %s.", adj_name(ca)), sprintf("Difference of differences. Correction: %s.", adj_name(ca))) else
          T(sprintf("Raz\u00f3n de razones (%s). Correcci\u00f3n: %s.", rat, adj_name(ca)), sprintf("Ratio of ratios (%s). Correction: %s.", rat, adj_name(ca)))))
    }
  }
  out
}

# Pendientes simples: interacciones de dos VI con al menos una continua.
mixed_out_slopes <- function(cx) {
  if (!isTRUE(cx$o$simple_slopes)) return(list())
  T <- cx$T; mm <- cx$mm; fam <- cx$fam
  num <- function(x) is.numeric(mm$z[[x]])
  ints <- Filter(function(p) length(p) == 2 && any(vapply(p, num, TRUE)), mm$terms)
  if (!length(ints)) return(list(note(T("Las pendientes simples necesitan una interacci\u00f3n de dos VI con al menos una continua.", "Simple slopes need an interaction of two IVs with at least one continuous."))))
  rows <- list()
  for (p in ints) {
    x <- if (num(p[1])) p[1] else p[2]; w <- setdiff(p, x)
    if (num(w)) { m <- mean(mm$z[[w]]); s <- stats::sd(mm$z[[w]]); at <- m + c(-1, 0, 1) * s; lab <- paste0(c(T("\u22121 *DT* (", "\u22121 *SD* ("), T("Media (", "Mean ("), T("+1 *DT* (", "+1 *SD* (")), vapply(at, cx$fnum, ""), ")") }
    else { at <- mm$xlev[[w]]; lab <- at }
    L <- mixed_rows(mm, stats::setNames(list(rep(1, length(at)), at), c(x, w))) - mixed_rows(mm, stats::setNames(list(rep(0, length(at)), at), c(x, w)))
    r <- mixed_est(cx$fit, L); q <- stats::qt((1 + cx$level) / 2, r$df)
    rows[[length(rows) + 1]] <- data.frame(x = c(x, rep("", length(at) - 1)), w = c(w, rep("", length(at) - 1)), at = lab, r, low = r$est - q * r$se, high = r$est + q * r$se, stringsAsFactors = FALSE)
  }
  tab <- do.call(rbind, rows); tab$ratio <- exp(tab$est); attr(tab, "values") <- tab
  list(result_table(tab, c(list(res_col("x", T("Pendiente de", "Slope of"), "text"), res_col("w", T("Seg\u00fan", "By"), "text"), res_col("at", T("En", "At"), "text", markup = TRUE), res_col("est", "*B*"), res_col("se", T("*ET*", "*SE*")),
      res_col("ci", cx$ci_title, "ci"), res_col("t", if (fam$linear) "*t*" else "*z*")), if (fam$linear) list(res_col("df", T("*gl*", "*df*"))), list(res_col("p", "*p*", "p")),
      if (isTRUE(cx$o$ratios) && !is.null(fam$ratio)) list(res_col("ratio", fam$ratio))),
    title = T("Pendientes simples", "Simple slopes"), notes = T("Con las dem\u00e1s VI continuas en su media y promediando los dem\u00e1s factores. *p* sin corregir.", "With the other continuous IVs at their mean and averaging over the other factors. Uncorrected *p*.")))
}

# Gráficos ----------------------------------------------------------------------------------------

mixed_out_plots <- function(cx) {
  T <- cx$T; o <- cx$o; fam <- cx$fam; fit <- cx$fit; sp <- cx$sp; mm <- cx$mm; out <- list(); lang <- cx$lang
  lab <- ggplot2::scale_y_continuous(labels = axis_labels(lang))
  add <- function(p, ...) out[[length(out) + 1]] <<- result_plot(p, ...)
  used <- unique(unlist(mm$terms))
  if (isTRUE(o$plot_effect) && length(used)) {
    x <- if (length(o$plot_x) && o$plot_x %in% used) o$plot_x else intersect(names(cx$pr$layout$vi), used)[1]
    w <- setdiff(intersect(o$plot_lines, used), x)
    numx <- is.numeric(mm$z[[x]]); xv <- if (numx) seq(min(mm$z[[x]]), max(mm$z[[x]]), length.out = 60) else mm$xlev[[x]]
    set <- list(xv); names(set) <- x; wl <- NULL
    if (length(w)) {
      if (is.numeric(mm$z[[w]])) { m <- mean(mm$z[[w]]); s <- stats::sd(mm$z[[w]]); wv <- m + c(-1, 0, 1) * s; wl <- paste0(c(T("\u22121 DT (", "\u22121 SD ("), T("Media (", "Mean ("), T("+1 DT (", "+1 SD (")), vapply(wv, cx$fnum, ""), ")") } else { wv <- mm$xlev[[w]]; wl <- wv }
      set <- stats::setNames(list(rep(xv, length(wv)), rep(wv, each = length(xv))), c(x, w))
    }
    r <- mixed_est(fit, mixed_rows(mm, set)); q <- stats::qt((1 + cx$level) / 2, r$df); m <- function(e) mixed_mean(fam, fit, e)
    df <- data.frame(x = if (numx) set[[x]] else factor(set[[x]], mm$xlev[[x]]), y = m(r$est), low = m(r$est - q * r$se), high = m(r$est + q * r$se))
    if (length(w)) df$w <- factor(rep(wl, each = length(xv)), wl)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)); note_txt <- NULL
    if (isTRUE(o$plot_data)) {
      yy <- if (fam$dist == "lognormal") exp(sp$y) else if (!is.null(sp$trials)) sp$y / sp$trials else sp$y
      p <- p + ggplot2::geom_point(data = data.frame(x = mm$z[[x]], y = yy), colour = "#9aa1aa", alpha = .4, size = .9, position = if (numx) "identity" else ggplot2::position_jitter(width = .15, height = 0, seed = 1))
    }
    # Una línea por grupo: la recta media más los efectos aleatorios de la
    # agrupación de nivel más bajo en la que cambia la VI.
    g <- intersect(rev(c(cx$pr$layout$chain, cx$pr$layout$crossed)), intersect(cx$gname, cx$pr$layout$vi[[x]]$slopes %||% cx$gname))
    if (isTRUE(o$plot_groups) && length(g) && numx) {
      g <- g[1]; k <- match(g, cx$gname); re <- mixed_ranef(fit)[[k]]$value; lv <- rownames(re); many <- length(lv) > 100; if (many) lv <- with_local_seed(1, sample(lv, 100))
      base <- drop(mixed_rows(mm, stats::setNames(list(xv), x)) %*% fit$beta)
      zz <- lapply(sp$re[[k]]$slopes, function(sl) if (identical(sl, x)) matrix(xv) else NULL)
      cn <- colnames(re); jx <- match(x, cx$pr$re_names[[k]]); j0 <- match("(Intercept)", cx$pr$re_names[[k]])
      gd <- do.call(rbind, lapply(lv, function(v) data.frame(x = xv, y = m(base + (if (is.na(j0)) 0 else re[v, j0]) + (if (is.na(jx)) 0 else re[v, jx] * xv)), g = v)))
      p <- p + ggplot2::geom_line(data = gd, ggplot2::aes(group = .data$g), colour = "#9aa1aa", linewidth = .35, alpha = .7)
      note_txt <- c(note_txt, T(sprintf("L\u00edneas finas: grupos de %s%s.", g, if (many) " (muestra de 100)" else ""), sprintf("Thin lines: groups of %s%s.", g, if (many) " (sample of 100)" else "")))
    }
    lines <- length(w) > 0
    if (numx) {
      p <- p + (if (lines) ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$low, ymax = .data$high, fill = .data$w), alpha = .15) else ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$low, ymax = .data$high), fill = style_accent(), alpha = .15)) +
        (if (lines) ggplot2::geom_line(ggplot2::aes(colour = .data$w, linetype = .data$w), linewidth = .8) else ggplot2::geom_line(colour = style_accent(), linewidth = .9)) + ggplot2::scale_x_continuous(labels = axis_labels(lang))
    } else {
      ps <- ggplot2::position_dodge(width = if (lines) .25 else 0)
      p <- p + (if (lines) ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high, group = .data$w, colour = .data$w), width = .12, position = ps) else ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high), width = .12)) +
        (if (lines) ggplot2::geom_line(ggplot2::aes(group = .data$w, colour = .data$w, linetype = .data$w), position = ps) else ggplot2::geom_line(ggplot2::aes(group = 1))) +
        (if (lines) ggplot2::geom_point(ggplot2::aes(group = .data$w, colour = .data$w), position = ps, size = 2.4) else ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .8))
    }
    p <- p + lab + ggplot2::labs(x = x, y = if (fam$type %in% c("binary", "trials")) T(paste("Probabilidad de", cx$dv), paste("Probability of", cx$dv)) else cx$dv, colour = if (lines) w, linetype = if (lines) w) + (if (lines && numx) ggplot2::labs(fill = w)) + theme_apa()
    cen <- cx$pr$layout$vi[[x]]$center
    add(p, title = T(paste("Efecto de", x), paste("Effect of", x)), note = paste(c(T(sprintf("Valores pronosticados e %s.", cx$ci_title), sprintf("Predicted values and %s.", cx$ci_title)), note_txt,
      if (numx && !identical(cen, "none") && !is.null(cen)) T("Eje horizontal: VI centrada.", "Horizontal axis: centered IV.")), collapse = " "), width = 5.5)
  }
  if (isTRUE(o$plot_ranef)) {
    re <- mixed_ranef(fit); q <- stats::qnorm((1 + cx$level) / 2)
    for (k in seq_along(re)) {
      v <- re[[k]]$value; lv <- rownames(v)
      if (length(lv) > 150) { out[[length(out) + 1]] <- note(T(sprintf("%s tiene m\u00e1s de 150 grupos: no se dibuja el gr\u00e1fico de sus efectos aleatorios.", cx$gname[k]), sprintf("%s has more than 150 groups: the plot of its random effects is not drawn.", cx$gname[k]))); next }
      or <- lv[order(v[, 1])]
      df <- do.call(rbind, lapply(seq_len(ncol(v)), function(i) data.frame(g = factor(lv, or), term = factor(cx$rl[[k]][i], cx$rl[[k]]), v = v[, i], se = re[[k]]$se[, i])))
      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$v, y = .data$g)) + ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#9aa1aa") +
        ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$v - q * .data$se, xmax = .data$v + q * .data$se), width = 0, orientation = "y", colour = "#5f6670") + ggplot2::geom_point(shape = 21, fill = "white", size = 1.8) +
        ggplot2::scale_x_continuous(labels = axis_labels(lang)) + ggplot2::labs(x = T("Efecto aleatorio", "Random effect"), y = cx$gname[k]) + theme_apa()
      if (ncol(v) > 1) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$term), scales = "free_x")
      if (length(lv) > 40) p <- p + ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
      add(p, title = paste0(T("Efectos aleatorios: ", "Random effects: "), cx$gname[k]), note = T(sprintf("Desviaci\u00f3n de cada grupo respecto al efecto fijo, con su %s, ordenados por la primera columna.", cx$ci_title), sprintf("Deviation of each group from the fixed effect, with its %s, ordered by the first column.", cx$ci_title)),
          width = if (ncol(v) > 1) 6.5 else 5, height = min(8, max(3, .16 * length(lv) + 1)))
    }
  }
  if (isTRUE(o$plot_resid) || isTRUE(o$plot_qq)) {
    mu <- mixed_mu(cx)
    r <- if (fam$linear) (sp$y - mu) / sqrt(fit$sigma2) else { u <- mixed_uniform(sp, fit, mu); stats::qnorm(pmin(1 - 1e-10, pmax(1e-10, u))) }
    rl <- if (fam$linear) T("Residuos tipificados", "Standardized residuals") else T("Residuos de cuantiles", "Quantile residuals")
    if (isTRUE(o$plot_resid)) add(ggplot2::ggplot(data.frame(x = mu, y = r), ggplot2::aes(x = .data$x, y = .data$y)) + ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#9aa1aa") +
      ggplot2::geom_point(shape = 21, fill = "white", colour = "black", size = 1.4) + (if (length(unique(mu)) > 10) ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = style_accent(), linewidth = .7)) +
      ggplot2::scale_x_continuous(labels = axis_labels(lang)) + lab + ggplot2::labs(x = T("Valores pronosticados", "Predicted values"), y = rl) + theme_apa(),
      title = T("Residuos frente a pronosticados", "Residuals vs. predicted"), note = T("Con los efectos aleatorios. Curva de suavizado (loess).", "Including the random effects. Smoothing curve (loess)."), width = 5)
    if (isTRUE(o$plot_qq)) add(mixed_qq(data.frame(r = r), rl, T, lang), title = T("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), width = 4.5)
  }
  if (isTRUE(o$plot_qq_ranef)) {
    re <- mixed_ranef(fit)
    df <- do.call(rbind, lapply(seq_along(re), function(k) do.call(rbind, lapply(seq_len(ncol(re[[k]]$value)), function(i) data.frame(r = re[[k]]$value[, i], f = paste0(cx$gname[k], ": ", cx$rl[[k]][i]))))))
    df$f <- factor(df$f, unique(df$f))
    p <- mixed_qq(df, T("Efectos aleatorios", "Random effects"), T, lang)
    if (nlevels(df$f) > 1) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$f), scales = "free")
    add(p, title = T("Gr\u00e1fico Q-Q de los efectos aleatorios", "Q-Q plot of random effects"), width = if (nlevels(df$f) > 1) 6.5 else 4.5)
  }
  out
}

mixed_qq <- function(df, ylab, T, lang) ggplot2::ggplot(df, ggplot2::aes(sample = .data$r)) + ggplot2::stat_qq_line(colour = style_accent(), linewidth = .7) +
  ggplot2::stat_qq(shape = 21, fill = "white", colour = "black", size = 1.6) + ggplot2::scale_x_continuous(labels = axis_labels(lang)) + ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
  ggplot2::labs(x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"), y = ylab) + theme_apa()

# Guardar -------------------------------------------------------------------------------------------

mixed_out_save <- function(cx) {
  T <- cx$T; o <- cx$o; fam <- cx$fam; fit <- cx$fit; cc <- cx$pr$cc; dv <- cx$dv; save <- NULL
  full <- function(v) { out <- rep(NA_real_, length(cc)); out[cc] <- v; out }
  put <- function(prefix, source, v, es, en) save[[paste0(prefix, source)]] <<- list(values = full(v), measure = "continuous", source = source, prefix = prefix, label = T(es, en))
  off <- cx$sp$offset %||% 0
  if (isTRUE(o$save_pred)) put("pred_", dv, mixed_mean(fam, fit, if (fam$linear) mixed_mu(cx) else mixed_eta(fit)), paste("Pronosticado de", dv, "(con los efectos aleatorios)"), paste("Predicted", dv, "(with random effects)"))
  if (isTRUE(o$save_fixed)) put("predf_", dv, mixed_mean(fam, fit, drop(cx$sp$X %*% fit$beta) + off), paste("Pronosticado de", dv, "(solo efectos fijos)"), paste("Predicted", dv, "(fixed effects only)"))
  if (isTRUE(o$save_resid)) { mu <- mixed_mu(cx)
    put("res_", dv, if (fam$linear) cx$sp$y - mu else stats::qnorm(pmin(1 - 1e-10, pmax(1e-10, mixed_uniform(cx$sp, fit, mu)))), paste(if (fam$linear) "Residuo de" else "Residuo de cuantiles de", dv), paste(if (fam$linear) "Residual of" else "Quantile residual of", dv)) }
  if (isTRUE(o$save_ranef)) { re <- mixed_ranef(fit)
    for (k in seq_along(re)) for (i in seq_len(ncol(re[[k]]$value))) { g <- cx$gname[k]; nm <- cx$pr$re_names[[k]][i]
      put(if (i == 1) "u0_" else paste0("u", i - 1, "_"), g, re[[k]]$value[as.integer(cx$sp$re[[k]]$f), i], paste0("Efecto aleatorio de ", g, ": ", mixed_label(nm, T)), paste0("Random effect of ", g, ": ", mixed_label(nm, T))) } }
  if (isTRUE(o$save_center)) {
    for (x in names(cx$pr$layout$vi)) if (cx$pr$layout$vi[[x]]$center != "none") put("c_", x, cx$mm$z[[x]], paste(x, "centrada"), paste(x, "centered"))
    for (m in cx$pr$spec$means) put("m_", m$x, stats::ave(cx$pr$d[[m$x]], cx$pr$layout$eff[[m$g]]), paste("Media de", m$x, "en", m$g), paste("Mean of", m$x, "in", m$g))
  }
  save
}
