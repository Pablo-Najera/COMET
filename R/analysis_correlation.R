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
#   verosimilitud dados los umbrales. Poliserial (cuantitativa con ordinal)
#   y biserial (con dicotómica): estimador de Olsson, Drasgow y Dorans
#   (1982), r · DT(y) / Σ φ(τ), como psych::polyserial; con dos categorías
#   es la biserial clásica.
# - Comparación de correlaciones (Pearson): entre grupos independientes, z
#   de Fisher (dos grupos) o χ² de homogeneidad Σ (n − 3)(z − z̄)² con
#   gl = grupos − 1; en la misma muestra, t de Williams si comparten una
#   variable y Z de Steiger (1980) si no (como psych::r.test).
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
                    "policorica", "tetracorica", "poliserial", "biserial", "comparar correlaciones", "steiger", "williams", "asociacion entre variables", "relacion lineal", "mardia",
                    "normalidad multivariante", "mapa de calor", "matriz de dispersion"),
                  c("pearson", "spearman", "rho", "kendall's tau", "correlation matrix", "partial correlation",
                    "polychoric", "tetrachoric", "polyserial", "biserial", "compare correlations", "steiger", "williams", "association between variables", "linear relationship", "mardia",
                    "multivariate normality", "heatmap", "scatterplot matrix")),
    options = list(
      opt_section("variables",
        opt_variables("vars", L("Variables", "Variables"), measures = c("continuous", "ordinal", "nominal"),
                      help = L("Las nominales solo pueden ser dicot\u00f3micas (dos categor\u00edas).",
                               "Nominal variables must be dichotomous (two categories).")),
        opt_variables("partial", L("Controlar por (correlaciones parciales)", "Control for (partial correlations)"),
                      measures = c("continuous", "ordinal"), required = FALSE),
        opt_variables("compare_group", L("Comparar las correlaciones entre los grupos de", "Compare correlations across the groups of"),
                      measures = c("nominal", "ordinal"), multiple = FALSE, required = FALSE,
                      help = L("Contrasta si cada correlaci\u00f3n de Pearson es igual en todos los grupos (muestras independientes).",
                               "Tests whether each Pearson correlation is equal in all groups (independent samples)."))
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
          opt_checkbox("polychoric", L("Polic\u00f3rica, tetrac\u00f3rica, poliserial y biserial",
                                       "Polychoric, tetrachoric, polyserial and biserial"), FALSE,
                       help = L(paste("Correlaciones entre las variables latentes normales que se suponen detr\u00e1s de las ordinales y",
                                      "dicot\u00f3micas: polic\u00f3rica (ordinal con ordinal), tetrac\u00f3rica (dicot\u00f3mica con dicot\u00f3mica),",
                                      "poliserial (cuantitativa con ordinal) y biserial (cuantitativa con dicot\u00f3mica)."),
                                paste("Correlations between the normal latent variables assumed to underlie ordinal and dichotomous",
                                      "variables: polychoric (ordinal with ordinal), tetrachoric (dichotomous with dichotomous),",
                                      "polyserial (quantitative with ordinal) and biserial (quantitative with dichotomous).")))
        )
      ),
      opt_section("advanced",
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE),
        opt_checkbox("r2", L("Coeficiente de determinaci\u00f3n (*r*\u00b2)", "Coefficient of determination (*r*\u00b2)"), FALSE),
        opt_checkbox("show_p", L("Mostrar los valores *p*", "Show *p* values"), TRUE),
        opt_checkbox("show_n", L("Mostrar *n*", "Show *n*"), FALSE),
        opt_checkbox("flag", L("Marcar las correlaciones significativas (*)", "Flag significant correlations (*)"), FALSE),
        opt_choice("p_adjust", L("Correcci\u00f3n de los *p* por comparaciones m\u00faltiples", "Multiple comparison correction of *p*"),
                   list(none = L("Sin correcci\u00f3n", "No correction"), bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
                        holm = "Holm", bonferroni = "Bonferroni"),
                   help = L(paste("Se aplica a todas las correlaciones de la matriz de cada coeficiente. Con muchas correlaciones",
                                  "exploratorias, Benjamini-Hochberg controla la proporci\u00f3n esperada de falsos positivos;",
                                  "Holm y Bonferroni, la probabilidad de cometer alguno. Los IC no se corrigen."),
                            paste("Applied to all correlations of the matrix of each coefficient. With many exploratory correlations,",
                                  "Benjamini-Hochberg controls the expected proportion of false positives; Holm and Bonferroni,",
                                  "the probability of making any. CIs are not corrected."))),
        opt_checkbox("covariance", L("Matriz de covarianzas", "Covariance matrix"), FALSE)
      ),
      opt_section("custom", label = L("Comparaci\u00f3n de correlaciones", "Comparing correlations"),
        opt_pick("compare_pairs", L("Comparar entre s\u00ed estas correlaciones (misma muestra)", "Compare these correlations with each other (same sample)"),
                 of = "vars", choices = function(values) {
                   v <- as.character(values$vars)
                   if (length(v) < 3) return(character(0))
                   cb <- utils::combn(v, 2)
                   paste(cb[1, ], cb[2, ], sep = " \u2013 ")
                 },
                 placeholder = L("Elige dos o m\u00e1s correlaciones\u2026", "Choose two or more correlations\u2026"),
                 help = L(paste("Se compara cada pareja de las correlaciones de Pearson elegidas: t de Williams si comparten una variable;",
                                "Z de Steiger si no. Se necesitan al menos tres variables."),
                          paste("Each pair of the chosen Pearson correlations is compared: Williams' t if they share a variable;",
                                "Steiger's Z otherwise. At least three variables are needed.")))),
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

# Poliserial (biserial con dos categorías): estimador de Olsson, Drasgow y
# Dorans (1982), como psych::polyserial.
polyserial_adhoc <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  n <- length(y)
  y <- as.numeric(factor(y))
  tau <- stats::qnorm(cumsum(table(y)) / n)
  tau <- tau[-length(tau)]
  stats::cor(x, y) * sqrt(stats::var(y) * (n - 1) / n) / sum(stats::dnorm(tau))
}

# χ² de homogeneidad de correlaciones independientes (Fisher).
cor_homogeneity <- function(r, n) {
  z <- atanh(r); w <- n - 3
  chi <- sum(w * (z - sum(w * z) / sum(w))^2)
  c(chisq = chi, df = length(r) - 1, p = stats::pchisq(chi, length(r) - 1, lower.tail = FALSE))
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
    if (!is.null(options$p_adjust) && options$p_adjust != "none" && length(res[[mt]]) > 1) {
      praw <- vapply(res[[mt]], function(v) v[["p"]], 0)
      padj <- stats::p.adjust(praw, padj_method(options$p_adjust))
      res[[mt]] <- lapply(seq_along(res[[mt]]), function(j) { v <- res[[mt]][[j]]; v[["p"]] <- padj[j]; c(v, p_raw = praw[j]) })
    }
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
  if (!is.null(options$p_adjust) && options$p_adjust != "none" && ncol(pairs) > 1) miss_note <- c(miss_note, T(
    sprintf("*p* corregidos por %s (%d correlaciones de cada coeficiente); IC sin corregir.", adjust_name(options$p_adjust, lang), ncol(pairs)),
    sprintf("*p* corrected by %s (%d correlations per coefficient); uncorrected CIs.", adjust_name(options$p_adjust, lang), ncol(pairs))))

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

  # Policóricas, tetracóricas, poliseriales y biseriales
  if (isTRUE(options$polychoric)) {
    ord <- vars[vapply(vars, function(v) is.factor(data[[v]]), TRUE)]
    cont <- setdiff(vars, ord)
    if (!length(ord)) {
      items[[length(items) + 1]] <- note(T("Las correlaciones polic\u00f3ricas y poliseriales necesitan alguna variable ordinal o dicot\u00f3mica.",
                                          "Polychoric and polyserial correlations need some ordinal or dichotomous variable."))
    } else {
      X <- stats::na.omit(num[vars])
      pcl <- if (length(ord) >= 2) cached("polychoric", X[ord], tryCatch(suppressWarnings(suppressMessages(psych::polychoric(X[ord], correct = 0, progress = FALSE))),
                                            error = function(e) NULL))
      if (length(ord) >= 2 && is.null(pcl)) {
        items[[length(items) + 1]] <- error_message(T("No se pudieron estimar las correlaciones polic\u00f3ricas.",
                                                      "Polychoric correlations could not be estimated."))
      } else {
        k <- length(vars)
        pc <- diag(k); dimnames(pc) <- list(vars, vars)
        ncat <- vapply(vars, function(v) length(unique(X[[v]])), 0)
        for (i in 2:k) for (j in seq_len(i - 1)) {
          a <- vars[i]; b <- vars[j]
          pc[i, j] <- pc[j, i] <- if (a %in% ord && b %in% ord) pcl$rho[a, b]
            else if (a %in% cont && b %in% cont) stats::cor(X[[a]], X[[b]])
            else if (a %in% cont) polyserial_adhoc(X[[a]], X[[b]]) else polyserial_adhoc(X[[b]], X[[a]])
        }
        tab <- data.frame(variable = paste0(seq_len(k), ". ", vars), stringsAsFactors = FALSE)
        for (j in seq_len(k - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(k), function(i)
          if (i == j) "\u2014" else if (j > i) "" else format_number(pc[i, j], s$decimals, lang, leading_zero = FALSE))
        attr(tab, "values") <- pc
        dich <- ord[ncat[ord] == 2]
        kinds <- character(0)
        for (i in 2:k) for (j in seq_len(i - 1)) {
          a <- vars[i]; b <- vars[j]
          kinds <- c(kinds, if (a %in% cont && b %in% cont) "pearson" else if (a %in% cont || b %in% cont) {
            if (any(c(a, b) %in% dich)) "biserial" else "polyserial" } else if (all(c(a, b) %in% dich)) "tetrachoric" else "polychoric")
        }
        kinds <- unique(kinds)
        kind_txt <- list(polychoric = T("polic\u00f3rica entre ordinales", "polychoric between ordinal variables"),
                         tetrachoric = T("tetrac\u00f3rica entre dicot\u00f3micas", "tetrachoric between dichotomous variables"),
                         polyserial = T("poliserial entre cuantitativa y ordinal", "polyserial between quantitative and ordinal"),
                         biserial = T("biserial entre cuantitativa y dicot\u00f3mica", "biserial between quantitative and dichotomous"),
                         pearson = T("Pearson entre cuantitativas", "Pearson between quantitative variables"))
        title_parts <- c(if (any(c("polychoric", "tetrachoric") %in% kinds)) T("polic\u00f3ricas", "polychoric"),
                         if (any(c("polyserial", "biserial") %in% kinds)) T("poliseriales", "polyserial"))
        items[[length(items) + 1]] <- result_table(tab,
          c(list(res_col("variable", T("Variable", "Variable"), "text")),
            lapply(seq_len(k - 1), function(j) res_col(paste0("c", j), as.character(j), "number"))),
          title = paste0(T("Correlaciones ", ""), paste(title_parts, collapse = T(" y ", " and ")), T("", " correlations"), " (\u03c1)"),
          notes = c(T(paste0("Con los ", nrow(X), " casos completos: ", paste(unlist(kind_txt[kinds]), collapse = "; "), "."),
                      paste0("With the ", nrow(X), " complete cases: ", paste(unlist(kind_txt[kinds]), collapse = "; "), ".")),
                    if (any(c("polychoric", "tetrachoric") %in% kinds))
                      T("Polic\u00f3ricas: estimaci\u00f3n en dos pasos (psych::polychoric).", "Polychoric: two-step estimation (psych::polychoric)."),
                    if (any(c("polyserial", "biserial") %in% kinds))
                      T("Poliseriales y biseriales: estimador de Olsson, Drasgow y Dorans (1982).", "Polyserial and biserial: Olsson, Drasgow and Dorans (1982) estimator."),
                    if (length(partial)) T("Sin controlar por otras variables.", "Not controlling for other variables.")))
        # Umbrales (τ): un valor por punto de corte entre categorías consecutivas.
        nt <- max(ncat[ord]) - 1
        tau <- t(vapply(ord, function(v) {
          y <- as.numeric(factor(X[[v]]))
          tt <- stats::qnorm(cumsum(table(y)) / length(y))
          tt <- tt[-length(tt)]
          c(tt, rep(NA, nt - length(tt)))
        }, numeric(nt)))
        if (nt == 1) tau <- matrix(tau, ncol = 1, dimnames = list(ord, NULL))
        tt <- data.frame(variable = ord, stringsAsFactors = FALSE)
        for (j in seq_len(nt)) tt[[paste0("t", j)]] <- tau[, j]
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
  # Comparación de correlaciones (Pearson)
  if (length(options$compare_group)) {
    g <- droplevels(as.factor(data[[options$compare_group]]))
    if (options$missing == "listwise") g <- g[stats::complete.cases(as.data.frame(lapply(data[c(vars, partial)], as.numeric)))]
    gl <- levels(droplevels(g[!is.na(g)]))
    if (length(gl) < 2) {
      items[[length(items) + 1]] <- note(T("Para comparar correlaciones entre grupos hacen falta al menos dos grupos.",
                                          "At least two groups are needed to compare correlations across groups."))
    } else {
      rows <- lapply(seq_len(ncol(pairs)), function(j) {
        a <- vars[pairs[1, j]]; b <- vars[pairs[2, j]]
        rr <- vapply(gl, function(l) { sel <- !is.na(g) & g == l; x <- num[[a]][sel]; y <- num[[b]][sel]; ok <- !is.na(x) & !is.na(y)
          c(r = if (sum(ok) > 3) stats::cor(x[ok], y[ok]) else NA, n = sum(ok)) }, c(r = 0, n = 0))
        row <- data.frame(pair = paste(a, b, sep = " \u2013 "), stringsAsFactors = FALSE)
        for (l in seq_along(gl)) row[[paste0("g", l)]] <- paste0(format_number(rr["r", l], s$decimals, lang, leading_zero = FALSE),
                                                                 " (", rr["n", l], ")")
        if (length(gl) == 2) {
          z <- (atanh(rr["r", 1]) - atanh(rr["r", 2])) / sqrt(1 / (rr["n", 1] - 3) + 1 / (rr["n", 2] - 3))
          row$stat <- paste0("*z* = ", format_number(z, s$decimals, lang)); row$p <- 2 * stats::pnorm(-abs(z))
        } else {
          h <- cor_homogeneity(rr["r", ], rr["n", ])
          row$stat <- paste0("\u03c7\u00b2(", h[["df"]], ") = ", format_number(h[["chisq"]], s$decimals, lang)); row$p <- h[["p"]]
        }
        row
      })
      ct <- do.call(rbind, rows)
      attr(ct, "values") <- ct
      items[[length(items) + 1]] <- result_table(ct,
        c(list(res_col("pair", T("Correlaci\u00f3n", "Correlation"), "text")),
          lapply(seq_along(gl), function(l) res_col(paste0("g", l), paste0(gl[l], " *r* (*n*)"), "text")),
          list(res_col("stat", T("Estad\u00edstico", "Statistic"), "text"), res_col("p", "*p*", "p"))),
        title = paste0(T("Comparaci\u00f3n de correlaciones entre los grupos de ", "Comparison of correlations across groups of "), options$compare_group),
        notes = c(T("Correlaciones de Pearson; *n* de cada grupo entre par\u00e9ntesis.", "Pearson correlations; *n* of each group in parentheses."),
                  if (length(gl) == 2) T("*z*: diferencia entre las *z* de Fisher.", "*z*: difference between Fisher's *z*.")
                  else T("\u03c7\u00b2 de homogeneidad de las *z* de Fisher.", "\u03c7\u00b2 test of homogeneity of Fisher's *z*."),
                  T("Contraste bilateral.", "Two-sided test."),
                  if (length(partial)) T("Sin controlar por otras variables.", "Not controlling for other variables.")))
    }
  }
  if (length(options$compare_pairs) >= 1) {
    sel <- strsplit(options$compare_pairs, " \u2013 ", fixed = TRUE)
    if (length(sel) < 2) {
      items[[length(items) + 1]] <- note(T("Elige al menos dos correlaciones para compararlas.", "Choose at least two correlations to compare them."))
    } else {
      cmp <- utils::combn(length(sel), 2)
      rows <- lapply(seq_len(ncol(cmp)), function(j) {
        p1 <- sel[[cmp[1, j]]]; p2 <- sel[[cmp[2, j]]]
        vv <- unique(c(p1, p2))
        X <- stats::na.omit(num[vv])
        R <- stats::cor(X); n <- nrow(X)
        common <- intersect(p1, p2)
        if (length(common) == 1) {
          a <- setdiff(p1, common); b <- setdiff(p2, common)
          rt <- psych::r.test(n, r12 = R[common, a], r13 = R[common, b], r23 = R[a, b])
          st <- paste0("*t*(", n - 3, ") = ", format_number(rt$t, s$decimals, lang)); pv <- rt$p
          method <- "Williams"
        } else {
          rt <- psych::r.test(n, r12 = R[p1[1], p1[2]], r34 = R[p2[1], p2[2]], r13 = R[p1[1], p2[1]], r14 = R[p1[1], p2[2]],
                              r23 = R[p1[2], p2[1]], r24 = R[p1[2], p2[2]])
          st <- paste0("*Z* = ", format_number(rt$z, s$decimals, lang)); pv <- rt$p
          method <- "Steiger"
        }
        data.frame(c1 = paste(p1, collapse = " \u2013 "), r1 = R[p1[1], p1[2]], c2 = paste(p2, collapse = " \u2013 "), r2 = R[p2[1], p2[2]],
                   n = n, method = method, stat = st, p = pv, stringsAsFactors = FALSE)
      })
      dt <- do.call(rbind, rows)
      attr(dt, "values") <- dt
      items[[length(items) + 1]] <- result_table(dt, list(
        res_col("c1", T("Correlaci\u00f3n 1", "Correlation 1"), "text"), res_col("r1", "*r*~1~", "number_nolead"),
        res_col("c2", T("Correlaci\u00f3n 2", "Correlation 2"), "text"), res_col("r2", "*r*~2~", "number_nolead"),
        res_col("n", "*n*", "integer"), res_col("method", T("Prueba", "Test"), "text"),
        res_col("stat", T("Estad\u00edstico", "Statistic"), "text"), res_col("p", "*p*", "p")),
        title = T("Comparaci\u00f3n de correlaciones (misma muestra)", "Comparison of correlations (same sample)"),
        notes = c(T(paste("Correlaciones de Pearson con los casos completos en las variables de cada comparaci\u00f3n.",
                          "Williams: *t* para dos correlaciones con una variable en com\u00fan; Steiger (1980): *Z* para dos correlaciones sin variables en com\u00fan."),
                    paste("Pearson correlations with the complete cases on the variables of each comparison.",
                          "Williams: *t* for two correlations sharing a variable; Steiger (1980): *Z* for two correlations with no variable in common.")),
                  T("Contraste bilateral.", "Two-sided test."),
                  if (length(partial)) T("Sin controlar por otras variables.", "Not controlling for other variables.")))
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
  if (!length(methods) && !isTRUE(options$polychoric) && !length(options$compare_group) && !length(options$compare_pairs))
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
