# Regresión lineal ------------------------------------------------------------------------
#
# Mínimos cuadrados ordinarios con predictores cuantitativos y categóricos
# (codificación ficticia), interacciones y bloques (regresión jerárquica).
#
# Fórmulas y referencias:
# - Coeficientes, ET, t, p, R², R² corregido, ET de la estimación y F: como
#   stats::lm. Cambio en R² entre bloques: F de comparación de modelos, como
#   stats::anova(m1, m2). AIC y BIC, como stats::AIC y stats::BIC.
# - Beta: B · DT(x) / DT(y) para cada columna del diseño (como SPSS y
#   parameters::standardize_parameters(method = "basic")), salvo en las
#   columnas binarias (0/1), con β parcialmente tipificado: B / DT(y).
# - Correlación parcial: t / sqrt(t² + gl); semiparcial: t · sqrt((1 - R²) / gl).
# - f² de Cohen de cada bloque: ΔR² / (1 - R²).
# - IC de R² por la distribución F no centrada.
# - ET robustos HC3 (MacKinnon y White, 1985): (X'X)⁻¹ X' diag(e² / (1 - h)²) X (X'X)⁻¹.
# - Breusch-Pagan de Koenker (studentizado): n R² de la regresión de e² sobre
#   los predictores. Durbin-Watson: Σ(e_t - e_{t-1})² / Σe².
# - VIF = 1 / (1 - R²_j) de cada columna del diseño frente a las demás.

analysis_linreg <- function() {
  L <- function(es, en) list(es = es, en = en)
  inter_choices <- function(values) {
    p <- unique(c(values$block1, values$block2, values$block3))
    if (length(p) < 2) return(character(0))
    out <- unlist(lapply(2:min(3, length(p)), function(k) apply(utils::combn(p, k), 2, paste, collapse = " \u00d7 ")))
    unname(out)
  }
  comet_analysis(
    id = "linreg", menu = "regression", order = 2,
    title = L("Regresi\u00f3n lineal", "Linear regression"),
    keywords = kw(c("regresion multiple", "prediccion", "coeficientes", "r cuadrado", "beta estandarizado", "multicolinealidad", "vif",
                    "residuos", "jerarquica", "bloques", "interaccion", "moderacion", "errores robustos", "hc3", "durbin-watson",
                    "breusch-pagan", "heterocedasticidad", "distancia de cook", "correlacion parcial", "semiparcial", "aic", "bic"),
                  c("multiple regression", "prediction", "coefficients", "r squared", "standardized beta", "multicollinearity", "vif",
                    "residuals", "hierarchical", "blocks", "interaction", "moderation", "robust errors", "hc3", "durbin-watson",
                    "breusch-pagan", "heteroscedasticity", "cook's distance", "partial correlation", "semipartial", "aic", "bic")),
    options = list(
      opt_section("variables",
        opt_variables("dv", L("Variable dependiente", "Dependent variable"), measures = "continuous", multiple = FALSE),
        opt_variables("block1", L("Predictores", "Predictors"), measures = c("continuous", "nominal", "ordinal"),
                      help = L("Los categ\u00f3ricos (nominales u ordinales) entran con codificaci\u00f3n ficticia.",
                               "Categorical predictors (nominal or ordinal) enter with dummy coding.")),
        opt_variables("block2", L("Predictores a\u00f1adidos en el bloque 2", "Predictors added in block 2"),
                      measures = c("continuous", "nominal", "ordinal"), required = FALSE,
                      help = L("Regresi\u00f3n jer\u00e1rquica: cada bloque a\u00f1ade predictores al anterior.",
                               "Hierarchical regression: each block adds predictors to the previous one.")),
        opt_variables("block3", L("Predictores a\u00f1adidos en el bloque 3", "Predictors added in block 3"),
                      measures = c("continuous", "nominal", "ordinal"), required = FALSE),
        opt_pick("interactions", L("Interacciones", "Interactions"), of = c("block1", "block2", "block3"),
                 choices = inter_choices,
                 help = L("Cada interacci\u00f3n entra en el bloque de su \u00faltimo componente.",
                          "Each interaction enters in the block of its last component."))
      ),
      opt_section("initial",
        opt_choice("reference", L("Categor\u00eda de referencia", "Reference category"),
                   list(first = L("Primera", "First"), last = L("\u00daltima", "Last"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_checkbox("center", L("Centrar los predictores cuantitativos", "Center quantitative predictors"), FALSE,
                     help = L("Recomendable con interacciones.", "Recommended with interactions.")),
        opt_report()
      ),
      opt_section("assumptions",
        opt_group(L("Comprobaci\u00f3n", "Checks"),
          opt_checkbox("normality", L("Normalidad de los residuos (Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk)"), TRUE),
          opt_checkbox("homosced", L("Homocedasticidad (Breusch-Pagan)", "Homoscedasticity (Breusch-Pagan)"), TRUE),
          opt_checkbox("dw", L("Independencia (Durbin-Watson; solo con datos ordenados en el tiempo)", "Independence (Durbin-Watson; only with time-ordered data)"), TRUE),
          opt_checkbox("collinearity", L("Colinealidad (tolerancia y VIF)", "Collinearity (tolerance and VIF)"), TRUE)
        ),
        opt_group(L("Alternativas", "Alternatives"),
          opt_checkbox("hc3", L("Errores t\u00edpicos robustos (HC3)", "Robust standard errors (HC3)"), FALSE)
        )
      ),
      opt_section("effect",
        opt_checkbox("beta", L("Coeficientes estandarizados (\u03b2)", "Standardized coefficients (\u03b2)"), TRUE),
        opt_checkbox("partial", L("Correlaciones parcial y semiparcial", "Partial and semipartial correlations"), FALSE),
        opt_checkbox("f2", L("*f*\u00b2 de Cohen de cada bloque", "Cohen's *f*\u00b2 of each block"), FALSE),
        opt_checkbox("es_ci", L("Intervalos de confianza (*R*\u00b2 y \u03b2)", "Confidence intervals (*R*\u00b2 and \u03b2)"), TRUE)
      ),
      opt_section("advanced",
        opt_checkbox("anova", L("Tabla ANOVA del modelo", "Model ANOVA table"), TRUE),
        opt_checkbox("b_ci", L("IC de los coeficientes (*B*)", "CIs of the coefficients (*B*)"), TRUE),
        opt_checkbox("ic", L("AIC y BIC", "AIC and BIC"), FALSE),
        opt_checkbox("influence", L("Casos at\u00edpicos e influyentes", "Outlying and influential cases"), FALSE),
        opt_checkbox("all_models", L("Coeficientes de todos los bloques", "Coefficients of all blocks"), FALSE)
      ),
      opt_section("plots",
        opt_checkbox("plot_resid", L("Residuos frente a pronosticados", "Residuals vs. predicted"), FALSE),
        opt_checkbox("plot_qq", L("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), FALSE),
        opt_checkbox("plot_cook", L("Distancia de Cook", "Cook's distance"), FALSE)
      ),
      opt_section("save",
        opt_checkbox("save_pred", L("Valores pronosticados", "Predicted values"), FALSE),
        opt_checkbox("save_resid", L("Residuos", "Residuals"), FALSE),
        opt_checkbox("save_zresid", L("Residuos estudentizados", "Studentized residuals"), FALSE),
        opt_checkbox("save_cook", L("Distancia de Cook", "Cook's distance"), FALSE)
      )
    ),
    run = run_linreg,
    conditions = list(
      block3 = function(v) length(v$block2) > 0 || length(v$block3) > 0,
      all_models = function(v) length(v$block2) > 0)
  )
}

# Diseño ----------------------------------------------------------------------------------

# Columnas del diseño de un predictor: cuantitativo (una columna) o categórico
# (una columna ficticia por categoría salvo la de referencia).
linreg_columns <- function(x, name, reference, center) {
  if (is.factor(x) || is.character(x)) {
    x <- droplevels(as.factor(x))
    lv <- levels(x)
    ref <- if (reference == "last") lv[length(lv)] else lv[1]
    others <- setdiff(lv, ref)
    M <- sapply(others, function(l) as.numeric(x == l))
    M <- matrix(M, ncol = length(others))
    colnames(M) <- paste0(name, ": ", others)
    attr(M, "ref") <- ref
    M
  } else {
    v <- if (center) x - mean(x) else x
    M <- matrix(v, ncol = 1, dimnames = list(NULL, name))
    M
  }
}

linreg_design <- function(d, terms, reference, center) {
  cols <- list(); assign <- integer(0); refs <- list()
  base <- list()
  for (t in terms) {
    parts <- strsplit(t, " \u00d7 ", fixed = TRUE)[[1]]
    for (p in parts) if (is.null(base[[p]])) {
      base[[p]] <- linreg_columns(d[[p]], p, reference, center)
      if (!is.null(attr(base[[p]], "ref"))) refs[[p]] <- attr(base[[p]], "ref")
    }
  }
  X <- matrix(1, nrow(d), 1, dimnames = list(NULL, "(Intercept)"))
  for (i in seq_along(terms)) {
    parts <- strsplit(terms[i], " \u00d7 ", fixed = TRUE)[[1]]
    M <- base[[parts[1]]]
    for (p in parts[-1]) {
      B <- base[[p]]
      M <- do.call(cbind, lapply(seq_len(ncol(M)), function(a) {
        out <- M[, a] * B
        colnames(out) <- paste(colnames(M)[a], colnames(B), sep = " \u00d7 ")
        out
      }))
    }
    X <- cbind(X, M)
    assign <- c(assign, rep(i, ncol(M)))
  }
  list(X = X, assign = c(0L, assign), refs = refs)
}

linreg_fit <- function(X, y) {
  qx <- qr(X)
  if (qx$rank < ncol(X)) return(NULL)
  n <- nrow(X); p <- ncol(X)
  XtXi <- chol2inv(qr.R(qx))
  B <- drop(XtXi %*% crossprod(X, y))
  fitted <- drop(X %*% B)
  e <- y - fitted
  rss <- sum(e^2); tss <- sum((y - mean(y))^2)
  df <- n - p
  sigma <- sqrt(rss / df)
  se <- sqrt(diag(XtXi)) * sigma
  h <- rowSums((X %*% XtXi) * X)
  r2 <- 1 - rss / tss
  k <- p - 1
  Fst <- if (k > 0) ((tss - rss) / k) / (rss / df) else NA
  ll <- -n / 2 * (log(2 * pi) + log(rss / n) + 1)
  list(B = B, se = se, e = e, fitted = fitted, rss = rss, tss = tss, df = df, sigma = sigma, n = n, p = p, k = k,
       r2 = r2, adj = 1 - (1 - r2) * (n - 1) / df, F = Fst, pF = if (k > 0) stats::pf(Fst, k, df, lower.tail = FALSE) else NA,
       XtXi = XtXi, h = h, aic = -2 * ll + 2 * (p + 1), bic = -2 * ll + log(n) * (p + 1), X = X)
}

hc3_se <- function(f) {
  w <- f$e^2 / (1 - f$h)^2
  V <- f$XtXi %*% crossprod(f$X * w, f$X) %*% f$XtXi
  sqrt(diag(V))
}

# Ejecución -----------------------------------------------------------------------------

run_linreg <- function(data, options, ctx) {
  lang <- ctx$lang
  s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  ci_title <- T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt))
  dv <- options$dv
  blocks <- Filter(length, list(options$block1, setdiff(options$block2, options$block1),
                                setdiff(options$block3, c(options$block1, options$block2))))
  preds <- unique(unlist(blocks))
  if (dv %in% preds) return(results(error_message(T("La variable dependiente no puede ser tambi\u00e9n predictor.",
                                                    "The dependent variable cannot also be a predictor."))))
  # Interacciones: al bloque de su último componente.
  inter <- options$interactions
  block_of <- function(t) max(vapply(strsplit(t, " \u00d7 ", fixed = TRUE)[[1]], function(p)
    which(vapply(blocks, function(b) p %in% b, TRUE))[1], 0))
  terms_by_block <- lapply(seq_along(blocks), function(b) c(blocks[[b]], inter[vapply(inter, block_of, 0) == b]))
  d <- data[c(dv, preds)]
  cc <- stats::complete.cases(d)
  d <- d[cc, , drop = FALSE]
  notes_pre <- if (any(!cc)) T(sprintf("Se excluyen %d casos con valores perdidos (exclusi\u00f3n por casos).", sum(!cc)),
                               sprintf("%d cases with missing values are excluded (listwise).", sum(!cc)))
  y <- d[[dv]]
  if (length(y) < 2) return(results(error_message(T("No hay casos suficientes para estimar el modelo.",
                                                    "Not enough cases to estimate the model."))))
  if (stats::var(y) == 0) return(results(error_message(T(
    sprintf("La variable dependiente %s no var\u00eda (todos los casos tienen el mismo valor).", dv),
    sprintf("The dependent variable %s does not vary (all cases have the same value).", dv)))))
  # Un predictor categórico necesita al menos dos categorías con datos.
  for (p in preds) if (!is.numeric(d[[p]]) && length(unique(stats::na.omit(as.character(d[[p]])))) < 2)
    return(results(error_message(T(sprintf("El predictor %s tiene menos de dos categor\u00edas con datos.", p),
                                   sprintf("The predictor %s has fewer than two categories with data.", p)))))
  fits <- list(); designs <- list()
  for (b in seq_along(blocks)) {
    terms <- unlist(terms_by_block[seq_len(b)])
    designs[[b]] <- linreg_design(d, terms, options$reference, isTRUE(options$center))
    # (Con fits[[b]] <- NULL el elemento no se crea: se comprueba antes.)
    fb <- linreg_fit(designs[[b]]$X, y)
    if (is.null(fb)) return(results(error_message(T(
      "Hay predictores redundantes (colinealidad perfecta) o categor\u00edas sin casos: el modelo no se puede estimar.",
      "There are redundant predictors (perfect collinearity) or empty categories: the model cannot be estimated."))))
    if (fb$df < 1) return(results(error_message(T("No hay casos suficientes para estimar el modelo.",
                                                  "Not enough cases to estimate the model."))))
    fits[[b]] <- fb
  }
  nb <- length(fits)
  final <- fits[[nb]]
  items <- list()
  refs <- designs[[nb]]$refs
  ref_note <- if (length(refs)) paste0(T("Categor\u00edas de referencia: ", "Reference categories: "),
                                       paste(sprintf("%s = %s", names(refs), unlist(refs)), collapse = "; "), ".")
  center_note <- if (isTRUE(options$center) && any(vapply(preds, function(p) is.numeric(d[[p]]), TRUE)))
    T("Predictores cuantitativos centrados en su media.", "Quantitative predictors centered at their mean.")

  # Resumen del modelo -----------------------------------------------------------------
  ms <- do.call(rbind, lapply(seq_len(nb), function(b) {
    f <- fits[[b]]
    prev <- if (b > 1) fits[[b - 1]] else NULL
    dr2 <- if (is.null(prev)) f$r2 else f$r2 - prev$r2
    ddf <- if (is.null(prev)) f$k else f$p - prev$p
    Fc <- (dr2 / ddf) / ((1 - f$r2) / f$df)
    ci <- if (isTRUE(options$es_ci)) es_ci(f$r2, f$k, f$df, level) else c(NA, NA)
    data.frame(model = b, R = sqrt(f$r2), r2 = f$r2, r2_ci = I(list(ci)), adj = f$adj, sigma = f$sigma,
               dr2 = dr2, Fc = Fc, df1 = ddf, df2 = f$df, pc = stats::pf(Fc, ddf, f$df, lower.tail = FALSE),
               f2 = dr2 / (1 - f$r2), aic = f$aic, bic = f$bic)
  }))
  ms$r2_txt <- lapply(seq_len(nb), function(b) format_est_ci(ms$r2[b], ms$r2_ci[[b]][1], ms$r2_ci[[b]][2], s$decimals, lang,
                                                             leading_zero = FALSE))
  cols <- c(if (nb > 1) list(res_col("model", T("Bloque", "Block"), "integer")),
            list(res_col("R", "*R*", "number_nolead"),
                 res_col("r2_txt", if (isTRUE(options$es_ci)) paste0("*R*\u00b2 [", ci_title, "]") else "*R*\u00b2", "number"),
                 res_col("adj", T("*R*\u00b2 corregido", "Adjusted *R*\u00b2"), "number_nolead"),
                 res_col("sigma", T("*ET* de la estimaci\u00f3n", "*SE* of estimate"))),
            if (nb > 1) list(res_col("dr2", "\u0394*R*\u00b2", "number_nolead"), res_col("Fc", "*F* \u0394", "number"),
                             res_col("df1", T("*gl*~1~", "*df*~1~"), "integer"), res_col("df2", T("*gl*~2~", "*df*~2~"), "integer"),
                             res_col("pc", "*p* \u0394", "p")),
            if (isTRUE(options$f2)) list(res_col("f2", "*f*\u00b2")),
            if (isTRUE(options$ic)) list(res_col("aic", "AIC"), res_col("bic", "BIC")))
  ms_notes <- c(notes_pre, if (nb > 1) paste0(T("Bloques: ", "Blocks: "), paste(vapply(seq_len(nb), function(b)
    sprintf("%d = %s", b, paste(terms_by_block[[b]], collapse = ", ")), ""), collapse = "; "), "."),
    if (isTRUE(options$es_ci)) T("IC de *R*\u00b2 por la distribuci\u00f3n *F* no centrada.", "CI of *R*\u00b2 from the noncentral *F* distribution."),
    if (isTRUE(options$f2)) T("*f*\u00b2 = \u0394*R*\u00b2 / (1 \u2212 *R*\u00b2) de cada bloque.", "*f*\u00b2 = \u0394*R*\u00b2 / (1 \u2212 *R*\u00b2) of each block."))
  attr(ms, "values") <- fits
  items[[length(items) + 1]] <- result_table(ms, cols, title = T("Resumen del modelo", "Model summary"), notes = ms_notes)

  # ANOVA del modelo
  if (isTRUE(options$anova)) {
    at <- do.call(rbind, lapply(seq_len(nb), function(b) {
      f <- fits[[b]]
      data.frame(model = c(b, NA, NA), source = c(T("Regresi\u00f3n", "Regression"), T("Residuos", "Residuals"), "Total"),
                 ss = c(f$tss - f$rss, f$rss, f$tss), df = c(f$k, f$df, f$n - 1),
                 ms = c((f$tss - f$rss) / f$k, f$rss / f$df, NA), F = c(f$F, NA, NA), p = c(f$pF, NA, NA))
    }))
    cols <- c(if (nb > 1) list(res_col("model", T("Bloque", "Block"), "integer")),
              list(res_col("source", T("Fuente", "Source"), "text"), res_col("ss", T("*SC*", "*SS*")),
                   res_col("df", T("*gl*", "*df*"), "integer"), res_col("ms", T("*MC*", "*MS*")),
                   res_col("F", "*F*"), res_col("p", "*p*", "p")))
    items[[length(items) + 1]] <- result_table(at, cols, title = T("ANOVA del modelo", "Model ANOVA"))
  }

  # Coeficientes ----------------------------------------------------------------------
  show_blocks <- if (isTRUE(options$all_models)) seq_len(nb) else nb
  sy <- stats::sd(y)
  coef_rows <- list()
  for (b in show_blocks) {
    f <- fits[[b]]
    se <- if (isTRUE(options$hc3)) hc3_se(f) else f$se
    t <- f$B / se
    p <- 2 * stats::pt(-abs(t), f$df)
    q <- stats::qt((1 + level) / 2, f$df)
    # Columnas binarias (0/1: variables ficticias y sus interacciones): β
    # parcialmente tipificado (solo la VD); el resto, B · DT(x) / DT(y).
    sx <- apply(f$X, 2, function(x) if (all(x %in% c(0, 1))) 1 else stats::sd(x))
    beta <- f$B * sx / sy
    tt <- f$B / f$se   # parcial y semiparcial con los ET clásicos
    coef_rows[[length(coef_rows) + 1]] <- data.frame(
      model = c(b, rep(NA, length(f$B) - 1)), term = c(T("(Constante)", "(Intercept)"), colnames(f$X)[-1]),
      B = f$B, se = se, low = f$B - q * se, high = f$B + q * se,
      beta = c(NA, beta[-1]), beta_low = c(NA, ((f$B - q * se) * sx / sy)[-1]), beta_high = c(NA, ((f$B + q * se) * sx / sy)[-1]),
      t = t, df = f$df, p = p,
      partial = c(NA, (tt / sqrt(tt^2 + f$df))[-1]), semipartial = c(NA, (tt * sqrt((1 - f$r2) / f$df))[-1]),
      stringsAsFactors = FALSE)
  }
  ct <- do.call(rbind, coef_rows)
  ct$beta_txt <- lapply(seq_len(nrow(ct)), function(i) if (is.na(ct$beta[i])) NA else
    format_est_ci(ct$beta[i], if (isTRUE(options$es_ci)) ct$beta_low[i] else NA, if (isTRUE(options$es_ci)) ct$beta_high[i] else NA,
                  s$decimals, lang, leading_zero = FALSE))
  cols <- c(if (length(show_blocks) > 1) list(res_col("model", T("Bloque", "Block"), "integer")),
            list(res_col("term", T("Predictor", "Predictor"), "text"), res_col("B", "*B*"), res_col("se", T("*ET*", "*SE*"))),
            if (isTRUE(options$b_ci)) list(res_col("ci", ci_title, "ci")),
            if (isTRUE(options$beta)) list(res_col("beta_txt", if (isTRUE(options$es_ci)) paste0("\u03b2 [", ci_title, "]") else "\u03b2", "number")),
            list(res_col("t", "*t*"), res_col("p", "*p*", "p")),
            if (isTRUE(options$partial)) list(res_col("partial", T("*r* parcial", "Partial *r*"), "number_nolead"),
                                              res_col("semipartial", T("*r* semiparcial", "Semipartial *r*"), "number_nolead")))
  attr(ct, "values") <- ct
  items[[length(items) + 1]] <- result_table(ct, cols, title = T("Coeficientes", "Coefficients"),
    notes = c(paste0(T("*gl* = ", "*df* = "), final$df, "."),
              if (isTRUE(options$hc3)) T("Errores t\u00edpicos robustos HC3 (y sus *t*, *p* e IC).", "HC3 robust standard errors (and their *t*, *p* and CIs)."),
              if (isTRUE(options$beta)) T(paste("\u03b2 = *B* \u00b7 *DT*(*x*) / *DT*(*y*); en las variables ficticias (0/1), *B* / *DT*(*y*)",
                                                "(parcialmente tipificado: diferencia entre las categor\u00edas en unidades de *DT* de la VD)."),
                                          paste("\u03b2 = *B* \u00b7 *SD*(*x*) / *SD*(*y*); for dummy (0/1) variables, *B* / *SD*(*y*)",
                                                "(partially standardized: difference between categories in DV *SD* units).")),
              ref_note, center_note))

  # Informe APA
  report <- paste0(T("Modelo", "Model"), if (nb > 1) paste0(" (", T("bloque ", "block "), nb, ")"), ": *R*\u00b2 = ",
                   format_number(final$r2, s$decimals, lang, leading_zero = FALSE), ", *F*(", final$k, ", ", final$df, ") = ",
                   fnum(final$F), ", *p* ", p_text(final$pF, s), ".")
  if (nb > 1) for (b in 2:nb) report <- c(report, paste0(T("Bloque ", "Block "), b, ": \u0394*R*\u00b2 = ",
    format_number(ms$dr2[b], s$decimals, lang, leading_zero = FALSE), ", *F*(", ms$df1[b], ", ", ms$df2[b], ") = ", fnum(ms$Fc[b]),
    ", *p* ", p_text(ms$pc[b], s), "."))
  fin <- utils::tail(ct, length(final$B))[-1, , drop = FALSE]
  for (i in seq_len(nrow(fin))) report <- c(report, paste0(fin$term[i], ": *B* = ", fnum(fin$B[i]),
    if (isTRUE(options$beta)) paste0(", \u03b2 = ", format_number(fin$beta[i], s$decimals, lang, leading_zero = FALSE)),
    ", *t*(", fin$df[i], ") = ", fnum(fin$t[i]), ", *p* ", p_text(fin$p[i], s), "."))
  items[[length(items) + 1]] <- apa_report(report)

  # Supuestos ---------------------------------------------------------------------------
  e <- final$e
  arows <- list()
  if (isTRUE(options$normality)) {
    w <- shapiro_safe(e)
    arows[[length(arows) + 1]] <- assumption_row(T("Normalidad de los residuos (*W* de Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk *W*)"),
                                                 T("Residuos", "Residuals"), w[["W"]], w[["p"]])
  }
  if (isTRUE(options$homosced) && final$k > 0) {
    u <- e^2
    aux <- linreg_fit(final$X, u)
    bp <- final$n * aux$r2
    arows[[length(arows) + 1]] <- assumption_row(T("Homocedasticidad (\u03c7\u00b2 de Breusch-Pagan)", "Homoscedasticity (Breusch-Pagan \u03c7\u00b2)"),
      T("Residuos", "Residuals"), bp, stats::pchisq(bp, final$k, lower.tail = FALSE), df = format_number(final$k, 0, lang))
  }
  if (length(arows)) items[[length(items) + 1]] <- assumption_table(arows, lang,
    notes = if (isTRUE(options$homosced)) T("Breusch-Pagan estudentizado (Koenker).", "Studentized Breusch-Pagan (Koenker)."))
  if (isTRUE(options$dw)) {
    dw <- sum(diff(e)^2) / sum(e^2)
    items[[length(items) + 1]] <- note(T(
      sprintf("Independencia de los residuos: Durbin-Watson = %s (valores cercanos a 2 indican ausencia de autocorrelaci\u00f3n; solo tiene sentido si los casos siguen un orden, p. ej., temporal).", fnum(dw)),
      sprintf("Independence of residuals: Durbin-Watson = %s (values near 2 indicate no autocorrelation; only meaningful if cases follow an order, e.g., in time).", fnum(dw))))
  }
  if (isTRUE(options$collinearity) && ncol(final$X) > 2) {
    Xp <- final$X[, -1, drop = FALSE]
    vif <- vapply(seq_len(ncol(Xp)), function(j) 1 / (1 - linreg_fit(cbind(1, Xp[, -j, drop = FALSE]), Xp[, j])$r2), 0)
    vt <- data.frame(term = colnames(Xp), tol = 1 / vif, vif = vif, stringsAsFactors = FALSE)
    attr(vt, "values") <- vt
    items[[length(items) + 1]] <- result_table(vt, list(res_col("term", T("Predictor", "Predictor"), "text"),
      res_col("tol", T("Tolerancia", "Tolerance"), "number_nolead"), res_col("vif", "VIF")),
      title = T("Colinealidad", "Collinearity"),
      notes = T("VIF de cada columna del dise\u00f1o; con interacciones sin centrar, los VIF de sus componentes suelen ser altos.",
                "VIF of each design column; with uncentred interactions, their components' VIFs are usually high."))
  }

  # Casos atípicos e influyentes
  zres <- e / (final$sigma * sqrt(1 - final$h))
  cook <- zres^2 / final$p * final$h / (1 - final$h)
  if (isTRUE(options$influence)) {
    case_id <- case_number(ctx, which(cc))
    flag <- abs(zres) > 3 | cook > 4 / final$n
    if (any(flag)) {
      it <- data.frame(case = case_id[flag], zres = zres[flag], cook = cook[flag], lev = final$h[flag])
      it <- it[!duplicated(it$case), , drop = FALSE]
      items[[length(items) + 1]] <- result_table(it, list(res_col("case", T("Caso", "Case"), "integer"),
        res_col("zres", T("Residuo estudentizado", "Studentized residual")), res_col("cook", T("Distancia de Cook", "Cook's distance")),
        res_col("lev", T("Influencia (*h*)", "Leverage (*h*)"), "number_nolead")),
        title = T("Casos at\u00edpicos e influyentes", "Outlying and influential cases"),
        notes = T(sprintf("Casos con |residuo estudentizado| > 3 o distancia de Cook > 4/*n* (%s).", fnum(4 / final$n, 3)),
                  sprintf("Cases with |studentized residual| > 3 or Cook's distance > 4/*n* (%s).", fnum(4 / final$n, 3))))
    } else items[[length(items) + 1]] <- note(T("No hay casos con |residuo estudentizado| > 3 ni distancia de Cook > 4/*n*.",
                                                "No cases with |studentized residual| > 3 or Cook's distance > 4/*n*."))
  }

  # Gráficos
  if (isTRUE(options$plot_resid)) {
    p <- ggplot2::ggplot(data.frame(x = final$fitted, y = zres), ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#9aa1aa") +
      ggplot2::geom_point(shape = 21, fill = "white", colour = "black", size = 1.6) +
      ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = style_accent(), linewidth = .7) +
      ggplot2::scale_x_continuous(labels = axis_labels(lang)) + ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = T("Valores pronosticados", "Predicted values"), y = T("Residuos estudentizados", "Studentized residuals")) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Residuos frente a pronosticados", "Residuals vs. predicted"),
      note = T("Con una curva de suavizado (loess).", "With a smoothing curve (loess)."), width = 5)
  }
  if (isTRUE(options$plot_qq)) {
    p <- ggplot2::ggplot(data.frame(r = zres), ggplot2::aes(sample = .data$r)) +
      ggplot2::stat_qq_line(colour = style_accent(), linewidth = .7) +
      ggplot2::stat_qq(shape = 21, fill = "white", colour = "black", size = 1.6) +
      ggplot2::scale_x_continuous(labels = axis_labels(lang)) + ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"),
                    y = T("Residuos estudentizados", "Studentized residuals")) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), width = 4.5)
  }
  if (isTRUE(options$plot_cook)) {
    df <- data.frame(case = case_number(ctx, which(cc)), cook = cook)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$case, y = .data$cook)) +
      ggplot2::geom_segment(ggplot2::aes(xend = .data$case, yend = 0), colour = "#5f6670") +
      ggplot2::geom_hline(yintercept = 4 / final$n, linetype = "dashed", colour = style_accent()) +
      ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = T("Caso", "Case"), y = T("Distancia de Cook", "Cook's distance")) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Distancia de Cook", "Cook's distance"),
      note = T("La l\u00ednea discontinua marca 4/*n*.", "The dashed line marks 4/*n*."), width = 5.5)
  }

  # Guardar (en todos los casos; perdidos donde no se estima el modelo)
  save <- NULL
  full <- function(v) { out <- rep(NA_real_, length(cc)); out[cc] <- v; out }
  mk <- function(prefix, v, es, en) list(values = full(v), measure = "continuous", source = dv, prefix = prefix,
                                         label = T(paste(es, dv), paste(en, dv)))
  if (isTRUE(options$save_pred)) save[[paste0("pred_", dv)]] <- mk("pred_", final$fitted, "Pronosticado de", "Predicted")
  if (isTRUE(options$save_resid)) save[[paste0("res_", dv)]] <- mk("res_", e, "Residuo de", "Residual of")
  if (isTRUE(options$save_zresid)) save[[paste0("zres_", dv)]] <- mk("zres_", zres, "Residuo estudentizado de", "Studentized residual of")
  if (isTRUE(options$save_cook)) save[[paste0("cook_", dv)]] <- mk("cook_", cook, "Distancia de Cook de", "Cook's distance of")
  do.call(results, c(items, list(save = save)))
}
