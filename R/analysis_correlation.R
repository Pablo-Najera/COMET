# Correlación ---------------------------------------------------------------------------
#
# Matriz de correlaciones (o lista de pares) con Pearson, Spearman, tau-b de
# Kendall y policórica/tetracórica; correlaciones parciales ("Controlar por").
#
# Fórmulas y referencias:
# - Pearson, Spearman y Kendall: stats::cor y stats::cor.test (p exacto en
#   Spearman y Kendall con n pequeño y sin empates; si no, aproximación).
# - IC por la transformación de Fisher: ET = 1 / sqrt(n - 3 - k) en Pearson
#   (k = variables controladas); sqrt(1,06 / (n - 3 - k)) en Spearman y
#   sqrt(0,437 / (n - 4 - k)) en Kendall (Fieller, Hartley y Pearson, 1957).
# - Parciales: correlación de los residuos de cada variable sobre las de
#   control (en Spearman, sobre los rangos); p con t de gl = n - 2 - k
#   (igual que la t del coeficiente en la regresión).
# - Policórica/tetracórica: psych::polychoric (estimación en dos pasos):
#   umbrales (τ) a partir de las proporciones marginales y ρ por máxima
#   verosimilitud dados los umbrales.
# - Covarianzas: stats::cov (n − 1), con los mismos casos que las
#   correlaciones.
# - Normalidad multivariante de Mardia (asimetría chi-cuadrado y curtosis z),
#   como psych::mardia.

analysis_correlation <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "correlation", menu = "regression", order = 1,
    title = L("Correlaci\u00f3n", "Correlation"),
    keywords = kw(c("pearson", "spearman", "rho", "tau de kendall", "matriz de correlaciones", "correlacion parcial",
                    "policorica", "tetracorica", "asociacion entre variables", "relacion lineal", "mardia",
                    "normalidad multivariante", "mapa de calor", "matriz de dispersion"),
                  c("pearson", "spearman", "rho", "kendall's tau", "correlation matrix", "partial correlation",
                    "polychoric", "tetrachoric", "association between variables", "linear relationship", "mardia",
                    "multivariate normality", "heatmap", "scatterplot matrix")),
    options = list(
      opt_section("variables",
        opt_variables("vars", L("Variables", "Variables"), measures = c("continuous", "ordinal", "nominal"),
                      help = L("Las nominales solo pueden ser dicot\u00f3micas (dos categor\u00edas).",
                               "Nominal variables must be dichotomous (two categories).")),
        opt_variables("partial", L("Controlar por (correlaciones parciales)", "Control for (partial correlations)"),
                      measures = c("continuous", "ordinal"), required = FALSE)
      ),
      opt_section("initial",
        opt_choice("layout", L("Presentaci\u00f3n", "Layout"),
                   list(matrix = L("Matriz de correlaciones", "Correlation matrix"), pairs = L("Lista de pares", "List of pairs"))),
        opt_choice("missing", L("Valores perdidos", "Missing values"),
                   list(pairwise = L("Excluir casos pareja a pareja", "Exclude cases pair by pair"),
                        listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()
      ),
      opt_section("hypothesis",
        opt_choice("alternative", L("Hip\u00f3tesis alternativa", "Alternative hypothesis"),
                   list(two.sided = L("Correlaci\u00f3n distinta de 0", "Correlation different from 0"),
                        greater = L("Correlaci\u00f3n positiva", "Positive correlation"),
                        less = L("Correlaci\u00f3n negativa", "Negative correlation")))
      ),
      opt_section("assumptions",
        opt_group(L("Comprobaci\u00f3n", "Checks"),
          opt_checkbox("normality", L("Normalidad univariante (Shapiro-Wilk)", "Univariate normality (Shapiro-Wilk)"), TRUE),
          opt_checkbox("mardia", L("Normalidad multivariante (Mardia)", "Multivariate normality (Mardia)"), TRUE)
        ),
        opt_group(L("Coeficientes", "Coefficients"),
          opt_checkbox("pearson", "Pearson", TRUE),
          opt_checkbox("spearman", "Spearman", FALSE),
          opt_checkbox("kendall", L("Tau-b de Kendall", "Kendall's tau-b"), FALSE),
          opt_checkbox("polychoric", L("Polic\u00f3rica / tetrac\u00f3rica (ordinales y dicot\u00f3micas)",
                                       "Polychoric / tetrachoric (ordinal and dichotomous)"), FALSE)
        )
      ),
      opt_section("advanced",
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE),
        opt_checkbox("r2", L("Coeficiente de determinaci\u00f3n (*r*\u00b2)", "Coefficient of determination (*r*\u00b2)"), FALSE),
        opt_checkbox("show_p", L("Mostrar los valores *p*", "Show *p* values"), TRUE),
        opt_checkbox("show_n", L("Mostrar *n*", "Show *n*"), FALSE),
        opt_checkbox("flag", L("Marcar las correlaciones significativas (*)", "Flag significant correlations (*)"), FALSE),
        opt_checkbox("covariance", L("Matriz de covarianzas", "Covariance matrix"), FALSE)
      ),
      opt_section("plots",
        opt_checkbox("plot_scatter", L("Matriz de diagramas de dispersi\u00f3n", "Scatterplot matrix"), FALSE),
        opt_checkbox("plot_heatmap", L("Mapa de calor", "Heatmap"), FALSE)
      )
    ),
    run = run_correlation
  )
}

# Cálculos ----------------------------------------------------------------------------

# Correlación de un par (con k variables controladas en Z). Devuelve r, n, p,
# IC y gl.
cor_pair <- function(x, y, Z = NULL, method = "pearson", alternative = "two.sided", level = 0.95) {
  ok <- !is.na(x) & !is.na(y)
  if (!is.null(Z)) ok <- ok & stats::complete.cases(Z)
  x <- x[ok]; y <- y[ok]
  n <- length(x)
  k <- if (is.null(Z)) 0 else ncol(Z)
  out <- c(r = NA_real_, n = n, p = NA_real_, low = NA_real_, high = NA_real_, df = n - 2 - k)
  if (n - k < 4 || stats::sd(x) == 0 || stats::sd(y) == 0) return(out)
  if (k == 0) {
    ct <- suppressWarnings(stats::cor.test(x, y, method = method, alternative = alternative))
    r <- unname(ct$estimate); p <- ct$p.value
  } else {
    Zm <- as.matrix(Z[ok, , drop = FALSE])
    if (method == "spearman") { x <- rank(x); y <- rank(y); Zm <- apply(Zm, 2, rank) }
    X1 <- cbind(1, Zm)
    rx <- qr.resid(qr(X1), x); ry <- qr.resid(qr(X1), y)
    r <- sum(rx * ry) / sqrt(sum(rx^2) * sum(ry^2))
    df <- n - 2 - k
    t <- r * sqrt(df / (1 - r^2))
    p <- switch(alternative, two.sided = 2 * stats::pt(-abs(t), df), greater = stats::pt(t, df, lower.tail = FALSE),
                less = stats::pt(t, df))
  }
  se <- switch(method, pearson = 1 / sqrt(n - 3 - k), spearman = sqrt(1.06 / (n - 3 - k)), kendall = sqrt(0.437 / (n - 4 - k)))
  lv <- ci_adjust(level, alternative)
  ci <- tanh(atanh(r) + c(-1, 1) * stats::qnorm((1 + lv) / 2) * se)
  ci <- limit_ci(ci, alternative, -1, 1)
  c(r = r, n = n, p = p, low = ci[1], high = ci[2], df = n - 2 - k)
}

mardia_test <- function(X) {
  X <- scale(stats::na.omit(as.matrix(X)), scale = FALSE)
  n <- nrow(X); p <- ncol(X)
  D <- X %*% solve(stats::cov(X)) %*% t(X)
  b1p <- sum(D^3) / n^2
  b2p <- sum(diag(D^2)) / n
  skew <- n * b1p / 6
  df <- p * (p + 1) * (p + 2) / 6
  kurt <- (b2p - p * (p + 2)) * sqrt(n / (8 * p * (p + 2)))
  list(skew = skew, df = df, p_skew = stats::pchisq(skew, df, lower.tail = FALSE),
       kurt = kurt, p_kurt = 2 * stats::pnorm(-abs(kurt)), n = n)
}

# Ejecución --------------------------------------------------------------------------

run_correlation <- function(data, options, ctx) {
  lang <- ctx$lang
  s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  vars <- options$vars
  partial <- setdiff(options$partial, vars)
  if (length(vars) < 2) return(results(error_message(T("Elige al menos dos variables.", "Choose at least two variables."))))
  level <- options$ci_level / 100
  lvl_txt <- fnum(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1)
  alt <- options$alternative
  ds <- ctx$dataset
  # Las nominales solo se admiten si son dicotómicas.
  nominal <- vars[vapply(vars, function(v) is.factor(data[[v]]) && !is.ordered(data[[v]]), TRUE)]
  bad <- nominal[vapply(nominal, function(v) length(levels(droplevels(data[[v]]))) != 2, TRUE)]
  if (length(bad)) return(results(error_message(T(
    paste0("Las variables nominales deben ser dicot\u00f3micas (dos categor\u00edas): ", paste(bad, collapse = ", "), "."),
    paste0("Nominal variables must be dichotomous (two categories): ", paste(bad, collapse = ", "), ".")))))
  # Ordinales con sus códigos de orden (1, 2, ...).
  num <- as.data.frame(lapply(data[c(vars, partial)], function(x) if (is.factor(x)) as.numeric(x) else x))
  names(num) <- c(vars, partial)
  notes_pre <- character(0)
  if (options$missing == "listwise") {
    cc <- stats::complete.cases(num)
    if (any(!cc)) notes_pre <- c(notes_pre, T(sprintf("Se excluyen %d casos con alg\u00fan valor perdido.", sum(!cc)),
                                              sprintf("%d cases with any missing value are excluded.", sum(!cc))))
    num <- num[cc, , drop = FALSE]
  }
  Z <- if (length(partial)) num[partial] else NULL
  methods <- c(pearson = isTRUE(options$pearson), spearman = isTRUE(options$spearman), kendall = isTRUE(options$kendall))
  methods <- names(methods)[methods]
  if (length(partial) && "kendall" %in% methods) {
    methods <- setdiff(methods, "kendall")
    notes_pre <- c(notes_pre, T("La tau-b de Kendall no se calcula como correlaci\u00f3n parcial.",
                                "Kendall's tau-b is not computed as a partial correlation."))
  }
  mname <- c(pearson = "Pearson", spearman = "Spearman", kendall = T("Kendall (\u03c4~b~)", "Kendall (\u03c4~b~)"),
             polychoric = T("polic\u00f3ricas", "polychoric"))
  msym <- c(pearson = "*r*", spearman = "*r*~s~", kendall = "\u03c4~b~", polychoric = "\u03c1")
  items <- list()
  if (length(notes_pre)) items[[1]] <- note(paste(notes_pre, collapse = " "))

  # Supuestos
  arows <- list()
  if (isTRUE(options$normality)) {
    chk <- T("Normalidad (*W* de Shapiro-Wilk)", "Normality (Shapiro-Wilk *W*)")
    for (v in vars) { w <- shapiro_safe(stats::na.omit(num[[v]])); arows[[length(arows) + 1]] <- assumption_row(chk, v, w[["W"]], w[["p"]]) }
  }
  if (isTRUE(options$mardia)) {
    X <- stats::na.omit(num[vars])
    if (nrow(X) > length(vars) + 1) {
      md <- mardia_test(X)
      arows[[length(arows) + 1]] <- assumption_row(T("Normalidad multivariante: asimetr\u00eda de Mardia (\u03c7\u00b2)", "Multivariate normality: Mardia's skewness (\u03c7\u00b2)"),
                                                   T("Todas", "All"), md$skew, md$p_skew, df = format_number(md$df, 0, lang))
      arows[[length(arows) + 1]] <- assumption_row(T("Normalidad multivariante: curtosis de Mardia (*z*)", "Multivariate normality: Mardia's kurtosis (*z*)"),
                                                   T("Todas", "All"), md$kurt, md$p_kurt)
    }
  }
  if (length(arows)) items[[length(items) + 1]] <- assumption_table(arows, lang,
    notes = if (isTRUE(options$mardia)) T("Mardia, con los casos completos en todas las variables.", "Mardia, with complete cases in all variables."))

  # Coeficientes
  pairs <- utils::combn(length(vars), 2)
  report <- character(0)
  control_txt <- if (length(partial)) paste0(T(" (controlando ", " (controlling for "), paste(partial, collapse = ", "), ")") else ""
  res <- list()
  for (mt in methods) {
    res[[mt]] <- lapply(seq_len(ncol(pairs)), function(j) cor_pair(num[[vars[pairs[1, j]]]], num[[vars[pairs[2, j]]]], Z, mt, alt, level))
    if (!length(report)) for (j in seq_len(ncol(pairs))) {
      v <- res[[mt]][[j]]
      if (is.na(v[["r"]])) next
      report <- c(report, paste0(vars[pairs[1, j]], " y ", vars[pairs[2, j]], ": ", msym[[mt]], "(", format_number(v[["df"]], 0, lang), ") = ",
        format_number(v[["r"]], s$decimals, lang, leading_zero = FALSE), ", *p* ", p_text(v[["p"]], s),
        if (isTRUE(options$es_ci)) paste0(", ", T(paste0("IC ", lvl_txt, " % "), paste0(lvl_txt, "% CI ")),
                                          format_ci(v[["low"]], v[["high"]], s$decimals, lang, leading_zero = FALSE)), "."))
    }
    if (lang == "en") report <- sub(" y ", " and ", report, fixed = TRUE)
  }
  stars <- function(p) if (is.na(p)) "" else if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
  rfmt <- function(v) {
    x <- format_number(v[["r"]], s$decimals, lang, leading_zero = FALSE)
    if (isTRUE(options$flag) && !is.na(v[["r"]])) x <- paste0(x, stars(v[["p"]]))
    x
  }
  flag_note <- if (isTRUE(options$flag)) "\\* *p* < ,05. \\*\\* *p* < ,01. \\*\\*\\* *p* < ,001."
  if (lang == "en" && !is.null(flag_note)) flag_note <- "\\* *p* < .05. \\*\\* *p* < .01. \\*\\*\\* *p* < .001."
  ci_note <- if (isTRUE(options$es_ci)) T(sprintf("IC %s %% por la transformaci\u00f3n de Fisher.", lvl_txt),
                                          sprintf("%s%% CIs via Fisher's transformation.", lvl_txt))
  alt_note <- if (alt != "two.sided") T(sprintf("Hip\u00f3tesis alternativa: correlaci\u00f3n %s; *p* e IC unilaterales.", if (alt == "greater") "positiva" else "negativa"),
                                        sprintf("Alternative hypothesis: %s correlation; one-sided *p* and CIs.", if (alt == "greater") "positive" else "negative"))
  miss_note <- if (options$missing == "pairwise") T("Casos excluidos pareja a pareja.", "Cases excluded pair by pair.")

  if (options$layout == "matrix") {
    k <- length(vars)
    for (mt in methods) {
      stat_rows <- c("r", if (isTRUE(options$show_p)) "p", if (isTRUE(options$es_ci)) "ci", if (isTRUE(options$r2)) "r2",
                     if (isTRUE(options$show_n)) "n")
      stat_lab <- c(r = msym[[mt]], p = "*p*", ci = T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)),
                    r2 = paste0(msym[[mt]], "\u00b2"), n = "*n*")
      rows <- list()
      for (i in seq_len(k)) for (st in if (i == 1) "r" else stat_rows) {
        row <- list(variable = if (st == stat_rows[1]) paste0(i, ". ", vars[i]) else "", stat = stat_lab[[st]])
        for (j in seq_len(k)) {
          row[[paste0("c", j)]] <- if (j == i) { if (st == "r") "\u2014" else "" } else if (j > i) "" else {
            pj <- which(pairs[1, ] == j & pairs[2, ] == i)
            v <- res[[mt]][[pj]]
            switch(st, r = rfmt(v), p = format_p(v[["p"]], s$p_decimals, lang),
                   ci = format_ci(v[["low"]], v[["high"]], s$decimals, lang, leading_zero = FALSE),
                   r2 = format_number(v[["r"]]^2, s$decimals, lang, leading_zero = FALSE), n = format_number(v[["n"]], 0, lang))
          }
        }
        rows[[length(rows) + 1]] <- as.data.frame(row, stringsAsFactors = FALSE)
      }
      tab <- do.call(rbind, rows)
      tab <- tab[, c("variable", "stat", paste0("c", seq_len(k - 1))), drop = FALSE]
      for (j in seq_len(k - 1)) tab[[paste0("c", j)]] <- as.list(tab[[paste0("c", j)]])
      cols <- c(list(res_col("variable", T("Variable", "Variable"), "text"), res_col("stat", "", "text")),
                lapply(seq_len(k - 1), function(j) res_col(paste0("c", j), as.character(j), "number")))
      if (length(stat_rows) == 1) cols <- cols[-2]
      attr(tab, "values") <- res[[mt]]
      items[[length(items) + 1]] <- result_table(tab, cols,
        title = paste0(T(if (length(partial)) "Correlaciones parciales de " else "Correlaciones de ",
                         if (length(partial)) "Partial " else ""), mname[[mt]], if (lang == "en") " correlations" else "", control_txt),
        notes = c(miss_note, ci_note, alt_note, flag_note))
    }
  } else if (length(methods)) {
    tab <- data.frame(v1 = vars[pairs[1, ]], v2 = vars[pairs[2, ]], stringsAsFactors = FALSE)
    tab$n <- vapply(res[[methods[1]]], `[[`, 0, "n")
    cols <- list(res_col("v1", T("Variable 1", "Variable 1"), "text"), res_col("v2", T("Variable 2", "Variable 2"), "text"),
                 res_col("n", "*n*", "integer"))
    for (mt in methods) {
      tab[[paste0(mt, "_r")]] <- lapply(res[[mt]], function(v) {
        if (isTRUE(options$es_ci)) paste0(rfmt(v), " ", format_ci(v[["low"]], v[["high"]], s$decimals, lang, leading_zero = FALSE)) else rfmt(v)
      })
      tab[[paste0(mt, "_p")]] <- vapply(res[[mt]], `[[`, 0, "p")
      tab[[paste0(mt, "_r2")]] <- vapply(res[[mt]], function(v) v[["r"]]^2, 0)
      cols <- c(cols, list(res_col(paste0(mt, "_r"), msym[[mt]], "number")),
                if (isTRUE(options$r2)) list(res_col(paste0(mt, "_r2"), paste0(msym[[mt]], "\u00b2"), "number_nolead")),
                if (isTRUE(options$show_p)) list(res_col(paste0(mt, "_p"), paste0("*p*", if (length(methods) > 1) paste0(" (", mname[[mt]], ")") else ""), "p")))
    }
    tab$v1[c(FALSE, tab$v1[-1] == tab$v1[-nrow(tab)])] <- ""
    attr(tab, "values") <- res
    items[[length(items) + 1]] <- result_table(tab, cols,
      title = paste0(if (length(partial)) T("Correlaciones parciales", "Partial correlations") else T("Correlaciones", "Correlations"), control_txt),
      notes = c(miss_note, if (isTRUE(options$es_ci)) T("Entre corchetes, IC.", "In brackets, CI."), ci_note, alt_note, flag_note))
  }

  # Policóricas
  if (isTRUE(options$polychoric)) {
    ord <- vars[vapply(vars, function(v) is.factor(data[[v]]), TRUE)]
    skipped <- setdiff(vars, ord)
    if (length(ord) < 2) {
      items[[length(items) + 1]] <- note(T("Las correlaciones polic\u00f3ricas necesitan al menos dos variables ordinales o dicot\u00f3micas.",
                                          "Polychoric correlations need at least two ordinal or dichotomous variables."))
    } else {
      X <- stats::na.omit(num[ord])
      pcl <- tryCatch(suppressWarnings(suppressMessages(psych::polychoric(X, correct = 0, progress = FALSE))),
                      error = function(e) NULL)
      pc <- if (!is.null(pcl)) pcl$rho
      if (is.null(pc)) {
        items[[length(items) + 1]] <- error_message(T("No se pudieron estimar las correlaciones polic\u00f3ricas.",
                                                      "Polychoric correlations could not be estimated."))
      } else {
        k <- length(ord)
        tab <- data.frame(variable = paste0(seq_len(k), ". ", ord), stringsAsFactors = FALSE)
        for (j in seq_len(k - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(k), function(i)
          if (i == j) "\u2014" else if (j > i) "" else format_number(pc[i, j], s$decimals, lang, leading_zero = FALSE))
        attr(tab, "values") <- pc
        items[[length(items) + 1]] <- result_table(tab,
          c(list(res_col("variable", T("Variable", "Variable"), "text")),
            lapply(seq_len(k - 1), function(j) res_col(paste0("c", j), as.character(j), "number"))),
          title = T("Correlaciones polic\u00f3ricas (\u03c1)", "Polychoric correlations (\u03c1)"),
          notes = c(T(sprintf("Estimaci\u00f3n en dos pasos (psych::polychoric), con los %d casos completos; entre dos variables dicot\u00f3micas, tetrac\u00f3rica.", nrow(X)),
                      sprintf("Two-step estimation (psych::polychoric), with the %d complete cases; between two dichotomous variables, tetrachoric.", nrow(X))),
                    if (length(skipped)) T(paste0("No se incluyen las variables cuantitativas (", paste(skipped, collapse = ", "), ")."),
                                           paste0("Quantitative variables are not included (", paste(skipped, collapse = ", "), ").")),
                    if (length(partial)) T("Sin controlar por otras variables.", "Not controlling for other variables.")))
        # Umbrales (τ): un valor por punto de corte entre categorías consecutivas.
        tau <- pcl$tau
        if (is.null(dim(tau))) tau <- matrix(tau, nrow = k, dimnames = list(ord, NULL))
        tau[!is.finite(tau)] <- NA
        nt <- max(1, max(rowSums(!is.na(tau))))
        tt <- data.frame(variable = ord, stringsAsFactors = FALSE)
        for (j in seq_len(nt)) tt[[paste0("t", j)]] <- tau[, j]
        tt <- tt[, c("variable", paste0("t", seq_len(nt))), drop = FALSE]
        attr(tt, "values") <- tau
        items[[length(items) + 1]] <- result_table(tt,
          c(list(res_col("variable", T("Variable", "Variable"), "text")),
            lapply(seq_len(nt), function(j) res_col(paste0("t", j), paste0("\u03c4~", j, "~"), "number"))),
          title = T("Umbrales (\u03c4)", "Thresholds (\u03c4)"),
          notes = T("\u03c4~*j*~: valor de la normal tipificada que deja por debajo la proporci\u00f3n acumulada hasta la categor\u00eda *j*.",
                    "\u03c4~*j*~: standard normal value below which lies the cumulative proportion up to category *j*."))
      }
    }
  }
  # Covarianzas (con los mismos casos que las correlaciones)
  if (isTRUE(options$covariance)) {
    k <- length(vars)
    C <- stats::cov(num[vars], use = "pairwise.complete.obs")
    tab <- data.frame(variable = paste0(seq_len(k), ". ", vars), stringsAsFactors = FALSE)
    for (j in seq_len(k)) tab[[paste0("c", j)]] <- lapply(seq_len(k), function(i) if (j > i) "" else C[i, j])
    attr(tab, "values") <- C
    items[[length(items) + 1]] <- result_table(tab,
      c(list(res_col("variable", T("Variable", "Variable"), "text")),
        lapply(seq_len(k), function(j) res_col(paste0("c", j), as.character(j), "number"))),
      title = T("Matriz de covarianzas", "Covariance matrix"),
      notes = c(T("En la diagonal, las varianzas (con *n* \u2212 1).", "Variances on the diagonal (with *n* \u2212 1)."),
                miss_note, if (length(partial)) T("Sin controlar por otras variables.", "Not controlling for other variables.")))
  }
  if (!length(methods) && !isTRUE(options$polychoric))
    items[[length(items) + 1]] <- note(T("Elige alg\u00fan coeficiente en Supuestos.", "Choose a coefficient under Assumptions."))
  if (length(report)) items[[length(items) + 1]] <- apa_report(report)

  items <- c(items, correlation_plots(num, vars, Z, methods, res, pairs, options, T))
  do.call(results, items)
}

correlation_plots <- function(num, vars, Z, methods, res, pairs, options, T) {
  items <- list()
  if (isTRUE(options$plot_scatter)) {
    long <- do.call(rbind, lapply(seq_len(ncol(pairs)), function(j) {
      a <- vars[pairs[1, j]]; b <- vars[pairs[2, j]]
      ok <- !is.na(num[[a]]) & !is.na(num[[b]])
      data.frame(x = num[[a]][ok], y = num[[b]][ok], xv = a, yv = b)
    }))
    long$xv <- factor(long$xv, levels = vars); long$yv <- factor(long$yv, levels = vars)
    p <- ggplot2::ggplot(long, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_point(shape = 21, fill = "white", colour = "black", size = 1.3, alpha = .8) +
      ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#b37a00", linewidth = .7) +
      ggplot2::facet_grid(ggplot2::vars(.data$yv), ggplot2::vars(.data$xv), scales = "free", switch = "both") +
      ggplot2::scale_x_continuous(labels = axis_labels(T("es", "en"))) +
      ggplot2::scale_y_continuous(labels = axis_labels(T("es", "en"))) +
      ggplot2::labs(x = NULL, y = NULL) + theme_apa() +
      ggplot2::theme(strip.placement = "outside", strip.background = ggplot2::element_blank())
    size <- min(9, 2 + 1.6 * (length(vars) - 1))
    items[[length(items) + 1]] <- result_plot(p, title = T("Matriz de diagramas de dispersi\u00f3n", "Scatterplot matrix"),
                                              note = T("Con la recta de regresi\u00f3n de m\u00ednimos cuadrados.", "With the least-squares regression line."),
                                              width = size, height = size)
  }
  if (isTRUE(options$plot_heatmap) && length(methods)) {
    mt <- methods[1]
    k <- length(vars)
    M <- diag(k)
    for (j in seq_len(ncol(pairs))) M[pairs[1, j], pairs[2, j]] <- M[pairs[2, j], pairs[1, j]] <- res[[mt]][[j]][["r"]]
    df <- expand.grid(x = vars, y = vars, stringsAsFactors = FALSE)
    df$r <- c(M)
    df$x <- factor(df$x, levels = vars); df$y <- factor(df$y, levels = rev(vars))
    lang <- T("es", "en")
    df$label <- ifelse(df$x == df$y, "", format_number(df$r, 2, lang, leading_zero = FALSE))
    df$r[df$x == df$y] <- NA
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$r)) +
      ggplot2::geom_tile(colour = "white", linewidth = .6) +
      ggplot2::geom_text(ggplot2::aes(label = .data$label), size = 3.4) +
      ggplot2::scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0, limits = c(-1, 1),
                                    na.value = "#eceef1", labels = axis_labels(lang),
                                    name = c(pearson = "r", spearman = "rs", kendall = "\u03c4b")[[mt]]) +
      ggplot2::labs(x = NULL, y = NULL) + theme_apa() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), axis.line = ggplot2::element_blank())
    size <- min(8, 2.5 + 0.6 * k)
    items[[length(items) + 1]] <- result_plot(p, title = T("Mapa de calor de las correlaciones", "Correlation heatmap"),
                                              width = size + 1, height = size)
  }
  items
}
