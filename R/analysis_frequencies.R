# Frecuencias: prueba binomial, χ² de bondad de ajuste, χ² de independencia y
# McNemar (con Bowker y Q de Cochran).
#
# Fórmulas y referencias:
# - Binomial: stats::binom.test (p exacto); IC de Clopper-Pearson
#   (binom.test) o de Wilson (prop.test sin corrección). h de Cohen:
#   2·asen(√p) − 2·asen(√p0), con el IC transformado del de la proporción.
# - χ² de Pearson, corrección de Yates y prueba exacta de Fisher:
#   stats::chisq.test y stats::fisher.test. Razón de verosimilitudes:
#   G² = 2 Σ O ln(O/E). Lineal por lineal: (n − 1) r² con las puntuaciones
#   de las categorías.
# - Exacta multinomial: suma de las probabilidades de los resultados no más
#   probables que el observado (enumeración; Monte Carlo si hay demasiados).
# - w de Cohen, φ y V de Cramér, con IC por la χ² no centrada:
#   w = √(λ/n), V = √(λ / (n (min(f, c) − 1))).
# - Gamma, tau-b y tau-c de Kendall y d de Somers, con sus errores típicos
#   asintóticos (Agresti, 2010; como SPSS); p con el ET bajo la nula.
# - OR (IC de Woolf), riesgo relativo (IC logarítmico) y diferencia de
#   riesgos (IC de Wald); Mantel-Haenszel: stats::mantelhaen.test.
# - McNemar y Bowker: stats::mcnemar.test; exacta: binomial de los pares
#   discordantes; Q de Cochran (Cochran, 1950).

freq_keywords <- function(id) switch(id,
  binomial = kw(c("proporcion", "comparar proporcion con un valor", "dicotomica", "clopper-pearson", "wilson", "h de cohen"),
                c("proportion", "compare proportion to a value", "dichotomous", "clopper-pearson", "wilson", "cohen's h")),
  chisq_gof = kw(c("chi cuadrado", "ji cuadrado", "una variable categorica", "proporciones esperadas", "equiprobable", "multinomial",
                   "w de cohen", "exacta multinomial"),
                 c("chi-square", "chi squared", "one categorical variable", "expected proportions", "equiprobable", "multinomial",
                   "cohen's w", "exact multinomial")),
  chisq_ind = kw(c("chi cuadrado", "ji cuadrado", "tabla de contingencia", "tabla cruzada", "riesgo relativo", "odds ratio",
                   "razon de ventajas", "v de cramer", "phi", "fisher", "prueba exacta", "mantel-haenszel", "asociacion entre categoricas",
                   "gamma", "tau-b", "tau-c", "d de somers", "lineal por lineal", "residuos tipificados corregidos", "yates"),
                 c("chi-square", "chi squared", "contingency table", "crosstab", "relative risk", "odds ratio",
                   "cramer's v", "phi", "fisher", "exact test", "mantel-haenszel", "association between categorical",
                   "gamma", "tau-b", "tau-c", "somers' d", "linear-by-linear", "adjusted standardized residuals", "yates")),
  mcnemar = kw(c("proporciones relacionadas", "dicotomica antes y despues", "pre-post categorica", "muestras relacionadas",
                 "bowker", "q de cochran", "pares discordantes"),
               c("paired proportions", "dichotomous before and after", "categorical pre-post", "paired samples",
                 "bowker", "cochran's q", "discordant pairs")))

# Utilidades comunes ----------------------------------------------------------------------

# IC de un parámetro de no centralidad de la χ² (para w, φ y V).
ncp_chisq_ci <- function(chisq, df, level) {
  bound <- function(p) {
    g <- function(ncp) stats::pchisq(chisq, df, ncp) - p
    if (g(0) <= 0) return(0)
    stats::uniroot(g, c(0, max(10, chisq * 3)), extendInt = "downX", tol = 1e-10)$root
  }
  c(bound((1 + level) / 2), bound((1 - level) / 2))
}

# Prueba exacta multinomial (probabilidades no mayores que la observada).
exact_multinomial <- function(x, p, max_outcomes = 2e5, sims = 20000) {
  n <- sum(x); k <- length(x)
  p_obs <- stats::dmultinom(x, prob = p)
  n_out <- choose(n + k - 1, k - 1)
  if (n_out <= max_outcomes) {
    comps <- function(n, k) {
      if (k == 1) return(matrix(n, 1, 1))
      do.call(rbind, lapply(0:n, function(i) cbind(i, comps(n - i, k - 1))))
    }
    M <- comps(n, k)
    lp <- lfactorial(n) - rowSums(lfactorial(M)) + drop(M %*% log(p))
    probs <- exp(lp)
    list(p = min(1, sum(probs[probs <= p_obs * (1 + 1e-7)])), method = "exact")
  } else {
    old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
    set.seed(20261130)
    sim <- stats::rmultinom(sims, n, p)
    lp <- lfactorial(n) - colSums(lfactorial(sim)) + colSums(sim * log(p))
    list(p = (sum(exp(lp) <= p_obs * (1 + 1e-7)) + 1) / (sims + 1), method = "montecarlo", sims = sims)
  }
}

# Lee proporciones esperadas escritas a mano ("1; 2; 1" o "0,25; 0,5; 0,25").
parse_proportions <- function(text, k) {
  parts <- trimws(strsplit(trimws(text), "[;[:space:]]+")[[1]])
  parts <- parts[nzchar(parts)]
  v <- suppressWarnings(as.numeric(chartr(",", ".", parts)))
  if (length(v) != k || any(is.na(v)) || any(v < 0) || sum(v) <= 0) return(NULL)
  v / sum(v)
}

freq_levels <- function(x) if (is.factor(x)) levels(droplevels(x)) else sort(unique(stats::na.omit(x)))

# Prueba binomial -----------------------------------------------------------------------------

analysis_binomial <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "binomial", menu = "frequencies", order = 1, title = L("Prueba binomial", "Binomial test"),
    keywords = freq_keywords("binomial"),
    options = list(
      opt_section("variables",
        opt_variables("vars", L("Variables", "Variables"), measures = c("nominal", "ordinal"),
                      help = L("Se contrasta la proporci\u00f3n de cada categor\u00eda frente al resto.",
                               "The proportion of each category is tested against the rest."))),
      opt_section("initial",
        opt_choice("ci_method", L("Intervalo de confianza", "Confidence interval"),
                   list(wilson = "Wilson", clopper = L("Clopper-Pearson (exacto, conservador)", "Clopper-Pearson (exact, conservative)")),
                   help = L(paste("Wilson tiene una cobertura media m\u00e1s cercana al nivel nominal (Brown et al., 2001);",
                                  "Clopper-Pearson garantiza al menos esa cobertura, pero es m\u00e1s ancho."),
                            paste("Wilson's average coverage is closer to the nominal level (Brown et al., 2001);",
                                  "Clopper-Pearson guarantees at least that coverage, but is wider."))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("hypothesis",
        opt_number("p0", L("Proporci\u00f3n de prueba", "Test proportion"), 0.5, min = 0, max = 1, step = 0.01),
        opt_choice("alternative", L("Hip\u00f3tesis alternativa", "Alternative hypothesis"),
                   list(two.sided = L("Proporci\u00f3n \u2260 valor de prueba", "Proportion \u2260 test value"),
                        greater = L("Proporci\u00f3n > valor de prueba", "Proportion > test value"),
                        less = L("Proporci\u00f3n < valor de prueba", "Proportion < test value")))),
      opt_section("effect",
        opt_checkbox("h", L("*h* de Cohen", "Cohen's *h*"), TRUE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)),
      opt_section("plots",
        opt_checkbox("plot", L("Proporciones con IC", "Proportions with CI"), FALSE))
    ),
    run = run_binomial,
    conditions = list(es_ci = function(v) isTRUE(v$h))
  )
}

run_binomial <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  level <- options$ci_level / 100
  lvl_txt <- format_number(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1, lang)
  p0 <- options$p0
  alt <- options$alternative
  if (!is.finite(p0) || p0 <= 0 || p0 >= 1)
    return(results(error_message(T("La proporci\u00f3n de prueba debe estar entre 0 y 1.", "The test proportion must be between 0 and 1."))))
  rows <- list(); report <- character(0)
  for (v in options$vars) {
    x <- data[[v]]
    x <- x[!is.na(x)]
    n <- length(x)
    for (lv in freq_levels(x)) {
      k <- sum(as.character(x) == lv)
      bt <- stats::binom.test(k, n, p0, alternative = alt, conf.level = level)
      ci <- if (options$ci_method == "wilson")
        stats::prop.test(k, n, p0, alternative = alt, conf.level = level, correct = FALSE)$conf.int else bt$conf.int
      ci <- as.numeric(ci)
      h <- 2 * asin(sqrt(k / n)) - 2 * asin(sqrt(p0))
      hci <- 2 * asin(sqrt(ci)) - 2 * asin(sqrt(p0))
      if (alt == "greater") hci[2] <- pi - 2 * asin(sqrt(p0))
      if (alt == "less") hci[1] <- -2 * asin(sqrt(p0))
      rows[[length(rows) + 1]] <- data.frame(variable = v, level = lv, k = k, n = n, prop = k / n, low = ci[1], high = ci[2],
                                             p = bt$p.value, h = h, h_low = hci[1], h_high = hci[2], stringsAsFactors = FALSE)
      report <- c(report, paste0(v, " (", lv, "): ", k, "/", n, " = ", format_number(k / n, s$decimals, lang, leading_zero = FALSE),
        ", ", T(paste0("IC ", lvl_txt, " % "), paste0(lvl_txt, "% CI ")), format_ci(ci[1], ci[2], s$decimals, lang, leading_zero = FALSE),
        ", *p* ", p_text(bt$p.value, s),
        if (isTRUE(options$h)) paste0(", *h* = ", format_number(h, s$decimals, lang)), "."))
    }
  }
  tab <- do.call(rbind, rows)
  tab$h_txt <- lapply(seq_len(nrow(tab)), function(i) format_est_ci(tab$h[i], if (isTRUE(options$es_ci)) tab$h_low[i] else NA,
                                                                   if (isTRUE(options$es_ci)) tab$h_high[i] else NA, s$decimals, lang))
  attr(tab, "values") <- tab
  shown <- tab
  shown$variable[c(FALSE, shown$variable[-1] == shown$variable[-nrow(shown)])] <- ""
  cols <- c(list(res_col("variable", T("Variable", "Variable"), "text"), res_col("level", T("Categor\u00eda", "Category"), "text"),
                 res_col("k", "*n*", "integer"), res_col("n", T("Total", "Total"), "integer"),
                 res_col("prop", T("Proporci\u00f3n", "Proportion"), "number_nolead"),
                 res_col("ci", T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)), "ci"),
                 res_col("p", "*p*", "p")),
            if (isTRUE(options$h)) list(res_col("h_txt", "*h*", "number")))
  shown$ci <- Map(c, shown$low, shown$high)
  shown$ci <- lapply(shown$ci, function(v) v)
  notes <- c(sprintf(T("Proporci\u00f3n de prueba: %s. Hip\u00f3tesis alternativa: proporci\u00f3n %s %s.",
                       "Test proportion: %s. Alternative hypothesis: proportion %s %s."),
                     format_number(p0, 2, lang), c(two.sided = "\u2260", greater = ">", less = "<")[[alt]], format_number(p0, 2, lang)),
             T(paste("*p* exacto (binomial).", if (options$ci_method == "wilson") "IC de Wilson." else "IC de Clopper-Pearson."),
               paste("Exact *p* (binomial).", if (options$ci_method == "wilson") "Wilson CI." else "Clopper-Pearson CI.")),
             if (alt != "two.sided") T("IC unilaterales.", "One-sided CIs."),
             if (isTRUE(options$h)) T("*h* = 2 asen(\u221a*p*) \u2212 2 asen(\u221a*p*~0~)", "*h* = 2 arcsin(\u221a*p*) \u2212 2 arcsin(\u221a*p*~0~)"))
  items <- list(result_table(shown, cols, title = T("Prueba binomial", "Binomial test"), notes = notes), apa_report(report))
  if (isTRUE(options$plot)) {
    df <- tab
    df$lab <- paste(df$variable, df$level, sep = ": ")
    df$lab <- factor(df$lab, levels = rev(df$lab))
    p <- ggplot2::ggplot(df, ggplot2::aes(y = .data$lab, x = .data$prop)) +
      ggplot2::geom_vline(xintercept = p0, linetype = "dashed", colour = style_accent()) +
      ggplot2::geom_errorbarh(ggplot2::aes(xmin = .data$low, xmax = .data$high), height = .15) +
      ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .8) +
      ggplot2::scale_x_continuous(limits = c(0, 1), labels = axis_labels(lang)) +
      ggplot2::labs(x = T("Proporci\u00f3n", "Proportion"), y = NULL) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Proporciones con IC", "Proportions with CI"),
      note = T(sprintf("Barras: IC %s %%. La l\u00ednea discontinua marca la proporci\u00f3n de prueba.", lvl_txt),
               sprintf("Bars: %s%% CI. The dashed line marks the test proportion.", lvl_txt)),
      width = 5.5, height = 1.2 + 0.35 * nrow(df))
  }
  do.call(results, items)
}

# χ² de bondad de ajuste -------------------------------------------------------------------

analysis_chisq_gof <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "chisq_gof", menu = "frequencies", order = 2,
    title = L("Prueba \u03c7\u00b2 de bondad de ajuste", "\u03c7\u00b2 goodness-of-fit test"),
    keywords = freq_keywords("chisq_gof"),
    options = list(
      opt_section("variables",
        opt_variables("var", L("Variable", "Variable"), measures = c("nominal", "ordinal"), multiple = FALSE)),
      opt_section("initial",
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("hypothesis",
        opt_choice("expected", L("Proporciones esperadas", "Expected proportions"),
                   list(equal = L("Iguales", "Equal"), custom = L("Personalizadas", "Custom"))),
        opt_text("proportions", L("Proporciones personalizadas", "Custom proportions"),
                 placeholder = L("0,25; 0,50; 0,25", "0.25; 0.50; 0.25"),
                 help = L(paste("Proporciones (o pesos) en el orden de las categor\u00edas, separadas por punto y coma;",
                                "se reescalan para que sumen 1. P. ej., 1; 2; 1."),
                          paste("Proportions (or weights) in the order of the categories, separated by semicolons;",
                                "they are rescaled to sum to 1. E.g., 1; 2; 1.")))),
      opt_section("assumptions",
        opt_group(L("Alternativas", "Alternatives"),
          opt_checkbox("exact", L("Prueba exacta multinomial", "Exact multinomial test"), FALSE))),
      opt_section("effect",
        opt_checkbox("w", L("*w* de Cohen", "Cohen's *w*"), TRUE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)),
      opt_section("advanced",
        opt_checkbox("resid", L("Residuos tipificados", "Standardized residuals"), TRUE),
        opt_checkbox("adj_resid", L("Residuos tipificados corregidos", "Adjusted standardized residuals"), FALSE)),
      opt_section("plots",
        opt_checkbox("plot", L("Frecuencias observadas y esperadas", "Observed and expected frequencies"), FALSE))
    ),
    run = run_chisq_gof,
    conditions = list(
      proportions = function(v) v$expected == "custom",
      es_ci = function(v) isTRUE(v$w))
  )
}

run_chisq_gof <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  level <- options$ci_level / 100
  lvl_txt <- fnum(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1)
  v <- options$var
  x <- data[[v]]
  x <- x[!is.na(x)]
  lv <- freq_levels(x)
  k <- length(lv)
  if (k < 2) return(results(error_message(T("La variable necesita al menos dos categor\u00edas con datos.",
                                            "The variable needs at least two categories with data."))))
  obs <- vapply(lv, function(l) sum(as.character(x) == l), 0)
  n <- sum(obs)
  p <- rep(1 / k, k)
  if (options$expected == "custom") {
    p <- parse_proportions(if (is.null(options$proportions)) "" else options$proportions, k)
    if (is.null(p)) return(results(error_message(T(
      sprintf("Escribe %d proporciones (o pesos) no negativos, una por categor\u00eda (%s), separadas por punto y coma.", k, paste(lv, collapse = ", ")),
      sprintf("Write %d non-negative proportions (or weights), one per category (%s), separated by semicolons.", k, paste(lv, collapse = ", "))))))
  }
  ct <- suppressWarnings(stats::chisq.test(obs, p = p))
  E <- n * p
  items <- list()
  tab <- data.frame(level = lv, obs = obs, pct = 100 * obs / n, exp = E, prop = p, resid = (obs - E) / sqrt(E),
                    adj = (obs - E) / sqrt(E * (1 - p)), stringsAsFactors = FALSE)
  cols <- c(list(res_col("level", T("Categor\u00eda", "Category"), "text"), res_col("obs", T("Observada", "Observed"), "integer"),
                 res_col("pct", "%", "percent"), res_col("prop", T("Proporci\u00f3n esperada", "Expected proportion"), "number_nolead"),
                 res_col("exp", T("Esperada", "Expected"))),
            if (isTRUE(options$resid)) list(res_col("resid", T("Residuo tipificado", "Standardized residual"))),
            if (isTRUE(options$adj_resid)) list(res_col("adj", T("Residuo corregido", "Adjusted residual"))))
  items[[1]] <- result_table(tab, cols, title = T("Frecuencias observadas y esperadas", "Observed and expected frequencies"),
    notes = c(if (isTRUE(options$resid)) T("Residuo tipificado = (*O* \u2212 *E*) / \u221a*E*.", "Standardized residual = (*O* \u2212 *E*) / \u221a*E*."),
              if (isTRUE(options$adj_resid)) T("Residuo corregido = (*O* \u2212 *E*) / \u221a(*E*(1 \u2212 *p*)).", "Adjusted residual = (*O* \u2212 *E*) / \u221a(*E*(1 \u2212 *p*)).")))
  wv <- sqrt(unname(ct$statistic) / n)
  wci <- if (isTRUE(options$es_ci)) sqrt(ncp_chisq_ci(unname(ct$statistic), k - 1, level) / n) else c(NA, NA)
  tt <- data.frame(test = T("\u03c7\u00b2 de Pearson", "Pearson \u03c7\u00b2"), stat = unname(ct$statistic), df = k - 1, p = ct$p.value,
                   stringsAsFactors = FALSE)
  ex <- NULL
  if (isTRUE(options$exact)) {
    ex <- exact_multinomial(obs, p)
    tt <- rbind(tt, data.frame(test = T("Exacta multinomial", "Exact multinomial"), stat = NA, df = NA, p = ex$p))
  }
  tt$w <- c(list(format_est_ci(wv, wci[1], wci[2], s$decimals, lang, leading_zero = FALSE)), rep(list(NA), nrow(tt) - 1))
  cols <- c(list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", T("Estad\u00edstico", "Statistic")),
                 res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
            if (isTRUE(options$w)) list(res_col("w", "*w*", "number")))
  low <- sum(E < 5)
  attr(tt, "values") <- list(chisq = ct, w = c(wv, wci), exact = ex)
  items[[2]] <- result_table(tt, cols, title = T("Prueba \u03c7\u00b2 de bondad de ajuste", "\u03c7\u00b2 goodness-of-fit test"),
    notes = c(if (options$expected == "equal") T("Proporciones esperadas iguales.", "Equal expected proportions."),
              T(sprintf("%d casillas (%s %%) tienen frecuencia esperada menor que 5; la m\u00ednima es %s.", low, fnum(100 * low / k, 1), fnum(min(E))),
                sprintf("%d cells (%s%%) have expected frequency below 5; the minimum is %s.", low, fnum(100 * low / k, 1), fnum(min(E)))),
              if (!is.null(ex) && ex$method == "montecarlo") T(sprintf("*p* exacto por Monte Carlo (%d simulaciones).", ex$sims),
                                                                 sprintf("Exact *p* by Monte Carlo (%d simulations).", ex$sims)),
              if (isTRUE(options$w) && isTRUE(options$es_ci)) T(sprintf("*w* = \u221a(\u03c7\u00b2/*n*); entre corchetes, IC %s %% por la \u03c7\u00b2 no centrada.", lvl_txt),
                                                                  sprintf("*w* = \u221a(\u03c7\u00b2/*n*); in brackets, %s%% CI from the noncentral \u03c7\u00b2.", lvl_txt))))
  items[[3]] <- apa_report(paste0(v, ": \u03c7\u00b2(", k - 1, ", *N* = ", n, ") = ", fnum(ct$statistic), ", *p* ", p_text(ct$p.value, s),
    if (isTRUE(options$w)) paste0(", *w* = ", format_number(wv, s$decimals, lang, leading_zero = FALSE)), "."))
  if (isTRUE(options$plot)) {
    df <- data.frame(level = factor(rep(lv, 2), levels = lv), n = c(obs, E),
                     type = factor(rep(c(T("Observada", "Observed"), T("Esperada", "Expected")), each = k),
                                   levels = c(T("Observada", "Observed"), T("Esperada", "Expected"))))
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$level, y = .data$n, fill = .data$type)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = .75), width = .7, colour = "black", linewidth = .3) +
      ggplot2::scale_fill_manual(values = c("#5f6670", "white")) +
      ggplot2::labs(x = v, y = T("Frecuencia", "Frequency"), fill = NULL) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Frecuencias observadas y esperadas", "Observed and expected frequencies"),
                                              width = min(8, 2.5 + 0.7 * k))
  }
  do.call(results, items)
}
