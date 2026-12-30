# Pruebas t --------------------------------------------------------------------------
#
# Tres análisis (una muestra, muestras independientes, muestras relacionadas)
# con un mismo motor de cálculo.
#
# Fórmulas y referencias:
# - Pruebas t, Wilcoxon y Mann-Whitney: stats::t.test y stats::wilcox.test
#   (p exacto si n < 50 y no hay empates; si no, aproximación normal con
#   corrección por continuidad). Prueba de los signos: stats::binom.test sobre
#   las diferencias no nulas.
# - Levene: ANOVA sobre las desviaciones absolutas respecto a la media del grupo
#   (Levene, 1960) o a la mediana (Brown y Forsythe, 1974).
# - d de Cohen: (diferencia de medias - valor de prueba) / DT, con DT según el
#   diseño (una muestra: DT; Student: DT combinada; Welch: raíz de la media de
#   las varianzas; relacionadas: DT de las diferencias, d_z, o media de las DT,
#   d_av). IC por la distribución t no centrada, como effectsize::cohens_d.
# - g de Hedges: d por la corrección exacta J(gl) = Γ(gl/2) / (√(gl/2) Γ((gl-1)/2)).
# - d_av: IC bootstrap BCa (5000 réplicas, semilla fija; Efron, 1987).
# - Correlación biserial de rangos: (U1 - U2) / máximo, con IC por la
#   transformación de Fisher (Kerby, 2014), como effectsize::rank_biserial.

ttest_keywords <- function() list(
  one = kw(c("comparar media con un valor", "valor de referencia", "wilcoxon una muestra", "rangos con signo",
             "d de cohen", "g de hedges", "t de student", "biserial de rangos"),
           c("compare mean to a value", "test value", "one-sample wilcoxon", "signed rank",
             "cohen's d", "hedges' g", "student's t", "rank-biserial")),
  ind = kw(c("dos grupos", "comparar grupos", "welch", "levene", "brown-forsythe", "mann-whitney", "u de mann-whitney",
             "d de cohen", "g de hedges", "t de student", "biserial de rangos"),
           c("two groups", "compare groups", "welch", "levene", "brown-forsythe", "mann-whitney", "mann-whitney u",
             "cohen's d", "hedges' g", "student's t", "rank-biserial")),
  paired = kw(c("medidas repetidas", "pre-post", "antes y despues", "dos momentos", "wilcoxon", "prueba de los signos",
                "muestras dependientes", "pareadas", "d de cohen", "biserial de rangos"),
              c("repeated measures", "pre-post", "before and after", "two time points", "wilcoxon", "sign test",
                "dependent samples", "matched pairs", "cohen's d", "rank-biserial"))
)

# Opciones ---------------------------------------------------------------------------

ttest_options <- function(design) {
  L <- function(es, en) list(es = es, en = en)
  variables <- switch(design,
    one = opt_section("variables",
      opt_variables("vars", L("Variables dependientes", "Dependent variables"), measures = "continuous")),
    ind = opt_section("variables",
      opt_variables("vars", L("Variables dependientes", "Dependent variables"), measures = "continuous"),
      opt_variables("group", L("Variable de agrupaci\u00f3n", "Grouping variable"), measures = c("nominal", "ordinal"),
                    multiple = FALSE),
      opt_levels("levels", L("Grupos que se comparan", "Groups to compare"), of = "group",
                 help = L("Si la variable tiene m\u00e1s de dos categor\u00edas, elige las dos que quieres comparar.",
                          "If the variable has more than two categories, choose the two to compare."))),
    paired = opt_section("variables",
      opt_variables("vars1", L("Primera medida", "First measure"), measures = "continuous"),
      opt_variables("vars2", L("Segunda medida", "Second measure"), measures = "continuous",
                    help = L("Las variables se emparejan por orden: la primera con la primera, la segunda con la segunda\u2026",
                             "Variables are paired in order: first with first, second with second\u2026")))
  )
  missing_labels <- if (design == "paired")
    list(analysis = L("Excluir casos pareja a pareja", "Exclude cases pair by pair"),
         listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"))
  else
    list(analysis = L("Excluir casos variable a variable", "Exclude cases variable by variable"),
         listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"))
  alt_labels <- switch(design,
    one = list(two.sided = L("Media \u2260 valor de prueba", "Mean \u2260 test value"),
               greater = L("Media > valor de prueba", "Mean > test value"),
               less = L("Media < valor de prueba", "Mean < test value")),
    ind = list(two.sided = L("Grupo 1 \u2260 grupo 2", "Group 1 \u2260 group 2"),
               greater = L("Grupo 1 > grupo 2", "Group 1 > group 2"),
               less = L("Grupo 1 < grupo 2", "Group 1 < group 2")),
    paired = list(two.sided = L("Primera medida \u2260 segunda", "First measure \u2260 second"),
                  greater = L("Primera medida > segunda", "First measure > second"),
                  less = L("Primera medida < segunda", "First measure < second")))
  nonparametric <- switch(design,
    one = list(opt_checkbox("wilcoxon", L("Wilcoxon de rangos con signo", "Wilcoxon signed-rank"), FALSE)),
    ind = list(opt_checkbox("mann_whitney", L("*U* de Mann-Whitney", "Mann-Whitney *U*"), FALSE)),
    paired = list(opt_checkbox("wilcoxon", L("Wilcoxon de rangos con signo", "Wilcoxon signed-rank"), FALSE),
                  opt_checkbox("sign", L("Prueba de los signos", "Sign test"), FALSE)))
  checks <- list(opt_checkbox("shapiro", if (design == "paired")
    L("Normalidad de las diferencias (Shapiro-Wilk)", "Normality of differences (Shapiro-Wilk)") else
    L("Normalidad (Shapiro-Wilk)", "Normality (Shapiro-Wilk)"), TRUE))
  if (design == "ind") checks <- c(checks, list(
    opt_checkbox("levene", L("Homogeneidad de varianzas (Levene)", "Equality of variances (Levene)"), TRUE),
    opt_choice("levene_center", L("Centro de la prueba de Levene", "Levene's test center"),
               list(median = L("Mediana (Brown-Forsythe)", "Median (Brown-Forsythe)"), mean = L("Media", "Mean")))))
  effect <- list(
    opt_checkbox("es_d", L("*d* de Cohen", "Cohen's *d*"), FALSE),
    opt_checkbox("es_g", L("*g* de Hedges", "Hedges' *g*"), TRUE),
    opt_checkbox("es_rb", L("Correlaci\u00f3n biserial de rangos (pruebas no param\u00e9tricas)",
                            "Rank-biserial correlation (non-parametric tests)"), TRUE),
    opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE))
  if (design == "paired") effect <- c(effect, list(
    opt_checkbox("pair_cor", L("Correlaci\u00f3n entre las medidas", "Correlation between measures"), FALSE),
    opt_choice("es_standardizer", L("Estandarizador de *d* y *g*", "Standardizer of *d* and *g*"),
               list(dav = L("Media de las *DT* (*d*~av~)", "Mean of the *SD*s (*d*~av~)"),
                    dz = L("*DT* de las diferencias (*d*~z~)", "*SD* of the differences (*d*~z~)")),
               help = L(paste("*d*~av~ (por defecto) se expresa en la escala de las puntuaciones y se puede comparar con los dise\u00f1os",
                              "entre-sujetos y en metaan\u00e1lisis; *d*~z~ crece con la correlaci\u00f3n entre las medidas (Lakens, 2013)."),
                        paste("*d*~av~ (default) is on the scale of the scores and is comparable with between-subjects designs and in",
                              "meta-analyses; *d*~z~ grows with the correlation between the measures (Lakens, 2013).")))))
  plots <- list(
    opt_checkbox("plot_means", L("Medias con IC", "Means with CI"), FALSE),
    opt_checkbox("plot_qq", if (design == "paired") L("Gr\u00e1fico Q-Q de las diferencias", "Q-Q plot of differences") else
      L("Gr\u00e1fico Q-Q", "Q-Q plot"), FALSE),
    opt_checkbox("plot_y0", L("Iniciar el eje Y en 0", "Start the Y axis at 0"), FALSE))
  if (design == "paired") plots <- c(plots, list(
    opt_checkbox("plot_lines", L("L\u00edneas individuales en el gr\u00e1fico de medias", "Individual lines in the means plot"), FALSE)))

  list(
    variables,
    opt_section("initial",
      opt_choice("missing", L("Valores perdidos", "Missing values"), missing_labels),
      opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
      opt_checkbox("descriptives", if (design == "ind") L("Descriptivos por grupo", "Descriptives by group") else
        L("Descriptivos", "Descriptives"), TRUE),
      opt_checkbox("mean_diff", L("Diferencia de medias e IC", "Mean difference and CI"), TRUE),
      opt_report()),
    do.call(opt_section, c(list("hypothesis",
      opt_choice("alternative", L("Hip\u00f3tesis alternativa", "Alternative hypothesis"), alt_labels)),
      if (design == "one") list(opt_number("mu", L("Valor de prueba", "Test value"), 0)),
      NULL)),
    opt_section("assumptions",
      do.call(opt_group, c(list(L("Comprobaci\u00f3n", "Checks")), checks)),
      do.call(opt_group, c(list(L("Pruebas", "Tests")),
        if (design == "ind") list(opt_checkbox("welch", L("*t* de Welch", "Welch's *t*"), TRUE)),
        list(opt_checkbox("student", L("*t* de Student", "Student's *t*"), TRUE)), nonparametric,
        list(asymptotic_option())))),
    do.call(opt_section, c(list("effect"), effect)),
    do.call(opt_section, c(list("advanced"), permutation_options(),
      if (design != "ind") list(opt_choice("zero_method", L("Diferencias nulas en Wilcoxon", "Zero differences in Wilcoxon"),
        list(wilcoxon = L("Se eliminan (Wilcoxon, como R y SPSS)", "Removed (Wilcoxon, as R and SPSS)"),
             pratt = L("Se ordenan con las dem\u00e1s (Pratt)", "Ranked with the others (Pratt)")),
        help = L(paste("Con Pratt (1959), las diferencias nulas cuentan al ordenar los valores absolutos, pero no en la suma;",
                       "aprovecha la informaci\u00f3n de los empates en el valor de prueba."),
                 paste("With Pratt (1959), zero differences count when ranking the absolute values, but not in the sum;",
                       "it uses the information of ties at the test value.")))))),
    do.call(opt_section, c(list("plots"), plots))
  )
}

# Opciones que solo se muestran cuando aplican.
ttest_conditions <- function(design) {
  nonpar <- switch(design, one = "wilcoxon", ind = "mann_whitney", paired = c("wilcoxon", "sign"))
  any_nonpar <- function(v) any(vapply(nonpar, function(o) isTRUE(v[[o]]), TRUE))
  c(list(
      es_rb = any_nonpar,
      p_asymptotic = function(v) any(vapply(intersect(nonpar, c("wilcoxon", "mann_whitney")), function(o) isTRUE(v[[o]]), TRUE)),
      p_method = function(v) isTRUE(v$wilcoxon) || isTRUE(v$mann_whitney),
      perm_n = function(v) isTRUE(v$wilcoxon) || isTRUE(v$mann_whitney),
      perm_seed = function(v) isTRUE(v$wilcoxon) || isTRUE(v$mann_whitney),
      mc_ci_level = function(v) isTRUE(v$wilcoxon) || isTRUE(v$mann_whitney),
      es_ci = function(v) isTRUE(v$es_d) || isTRUE(v$es_g) || (isTRUE(v$es_rb) && any_nonpar(v)),
      plot_y0 = function(v) isTRUE(v$plot_means)),
    if (design == "ind") list(levene_center = function(v) isTRUE(v$levene)),
    if (design != "ind") list(zero_method = function(v) isTRUE(v$wilcoxon)),
    if (design == "paired") list(es_standardizer = function(v) isTRUE(v$es_d) || isTRUE(v$es_g),
                                 plot_lines = function(v) isTRUE(v$plot_means)))
}

ttest_analysis <- function(design) {
  L <- function(es, en) list(es = es, en = en)
  title <- switch(design,
    one = L("Prueba t para una muestra", "One-sample t-test"),
    ind = L("Prueba t para muestras independientes", "Independent samples t-test"),
    paired = L("Prueba t para muestras relacionadas", "Paired samples t-test"))
  comet_analysis(
    id = switch(design, one = "ttest_one", ind = "ttest_ind", paired = "ttest_paired"),
    title = title, menu = "ttests", order = match(design, c("one", "ind", "paired")),
    keywords = ttest_keywords()[[design]],
    options = ttest_options(design),
    run = function(data, options, ctx) run_ttest(data, options, ctx, design),
    conditions = ttest_conditions(design)
  )
}

analysis_ttest_one <- function() ttest_analysis("one")
analysis_ttest_ind <- function() ttest_analysis("ind")
analysis_ttest_paired <- function() ttest_analysis("paired")

# Cálculos ---------------------------------------------------------------------------

# Nivel de confianza de un IC bilateral equivalente al unilateral.
ci_adjust <- function(level, alternative) if (alternative == "two.sided") level else 2 * level - 1

limit_ci <- function(ci, alternative, lower = -Inf, upper = Inf) {
  if (alternative == "greater") ci[2] <- upper
  if (alternative == "less") ci[1] <- lower
  ci
}

# Parámetros de no centralidad que dejan t en los cuantiles (1 ± nivel) / 2.
ncp_t_ci <- function(t, df, level) {
  f <- function(ncp, p) stats::pt(t, df, ncp) - p
  root <- function(p) stats::uniroot(f, c(t - 1, t + 1), p = p, extendInt = "downX", tol = 1e-10)$root
  c(root((1 + level) / 2), root((1 - level) / 2))
}

hedges_j <- function(df) exp(lgamma(df / 2) - log(sqrt(df / 2)) - lgamma((df - 1) / 2))

# d (y g) con IC por t no centrada. 'hn' convierte t en d: d = t * sqrt(hn).
cohen_d <- function(diff, s, se, df, hn, level, alternative, hedges = FALSE) {
  d <- diff / s
  ci <- c(NA_real_, NA_real_)
  if (is.finite(d) && df > 0) {
    ci <- ncp_t_ci(diff / se, df, ci_adjust(level, alternative)) * sqrt(hn)
    ci <- limit_ci(ci, alternative)
  }
  j <- if (hedges) hedges_j(df) else 1
  c(value = d * j, low = ci[1] * j, high = ci[2] * j)
}

# d_av (diferencia media / media de las DT) con IC bootstrap BCa.
d_av <- function(x, y, level, alternative, hedges = FALSE, reps = 5000) {
  est <- function(i) mean(x[i] - y[i]) / ((stats::sd(x[i]) + stats::sd(y[i])) / 2)
  n <- length(x)
  j <- if (hedges) hedges_j(n - 1) else 1
  theta <- est(seq_len(n))
  boot <- with_seed(20261128, replicate(reps, est(sample.int(n, n, replace = TRUE))))
  lv <- ci_adjust(level, alternative)
  ci <- bca_ci(theta, boot, vapply(seq_len(n), function(i) est(seq_len(n)[-i]), 0), lv)
  ci <- limit_ci(ci, alternative)
  c(value = theta * j, low = ci[1] * j, high = ci[2] * j)
}

# IC bootstrap BCa (Efron, 1987): corrección del sesgo (z0) y aceleración (a,
# por jackknife), como boot::boot.ci(type = "bca").
bca_ci <- function(theta, boot, jack, level) {
  boot <- boot[is.finite(boot)]
  z0 <- stats::qnorm(mean(boot < theta) + mean(boot == theta) / 2)
  dj <- mean(jack) - jack
  a <- sum(dj^3) / (6 * sum(dj^2)^1.5)
  if (!is.finite(a)) a <- 0
  za <- stats::qnorm(c((1 - level) / 2, (1 + level) / 2))
  adj <- stats::pnorm(z0 + (z0 + za) / (1 - a * (z0 + za)))
  unname(stats::quantile(boot, adj, type = 6, names = FALSE))
}
# Correlación biserial de rangos (una muestra o relacionadas: d son las
# diferencias respecto al valor de prueba; independientes: x e y).
rank_biserial <- function(level, alternative, d = NULL, x = NULL, y = NULL) {
  if (!is.null(d)) {
    nz <- d != 0
    r <- numeric(length(d))
    r[nz] <- sign(d[nz]) * rank(abs(d[nz]))
    # Las diferencias nulas se descartan, como en la prueba de Wilcoxon.
    nd <- sum(nz)
    rb <- (sum(r[r > 0]) + sum(r[r < 0])) / (nd * (nd + 1) / 2)
    se <- sqrt((2 * nd^3 + 3 * nd^2 + nd) / 6) / ((nd^2 + nd) / 2)
  } else {
    n1 <- length(x); n2 <- length(y)
    r <- rank(c(x, y))
    u1 <- sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2
    u2 <- sum(r[-seq_len(n1)]) - n2 * (n2 + 1) / 2
    rb <- (u1 - u2) / (n1 * n2)
    se <- sqrt((n1 + n2 + 1) / (3 * n1 * n2))
  }
  lv <- ci_adjust(level, alternative)
  ci <- tanh(atanh(rb) + c(-1, 1) * stats::qnorm((1 + lv) / 2) * se)
  ci <- limit_ci(ci, alternative, -1, 1)
  c(value = rb, low = ci[1], high = ci[2])
}

# Levene (centro "mean") o Brown-Forsythe (centro "median").
levene_test <- function(x, g, center = "mean") {
  g <- droplevels(as.factor(g))
  ctr <- if (center == "mean") stats::ave(x, g, FUN = mean) else stats::ave(x, g, FUN = stats::median)
  fit <- stats::anova(stats::lm(abs(x - ctr) ~ g))
  list(F = fit[1, "F value"], df1 = fit[1, "Df"], df2 = fit[2, "Df"], p = fit[1, "Pr(>F)"])
}

# Ejecución --------------------------------------------------------------------------

run_ttest <- function(data, options, ctx, design) {
  lang <- ctx$lang
  s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  alt <- options$alternative
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  ci_title <- function(side) T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt))
  mu <- if (design == "one") options$mu else 0
  pre_notes <- character(0)

  # Comparaciones -------------------------------------------------------------
  comps <- list()
  if (design == "paired") {
    v1 <- options$vars1; v2 <- options$vars2
    if (length(v1) != length(v2))
      return(results(error_message(T(
        "Las dos listas de variables deben tener el mismo n\u00famero de variables (se emparejan por orden).",
        "Both variable lists must have the same number of variables (they are paired in order)."))))
    keep <- if (options$missing == "listwise") stats::complete.cases(data[c(v1, v2)]) else rep(TRUE, nrow(data))
    for (i in seq_along(v1)) {
      ok <- keep & !is.na(data[[v1[i]]]) & !is.na(data[[v2[i]]])
      comps[[i]] <- list(label = paste(v1[i], "\u2013", v2[i]), v1 = v1[i], v2 = v2[i],
                         x = data[[v1[i]]][ok], y = data[[v2[i]]][ok], rows = which(ok))
    }
  } else {
    vars <- options$vars
    keep <- rep(TRUE, nrow(data))
    groups <- NULL
    if (design == "ind") {
      g <- data[[options$group]]
      groups <- options$levels
      if (length(groups) < 2) {
        observed <- levels(droplevels(g))
        if (length(observed) < 2)
          return(results(error_message(T(
            sprintf("La variable %s tiene menos de dos categor\u00edas con datos: no hay grupos que comparar.", options$group),
            sprintf("Variable %s has fewer than two categories with data: there are no groups to compare.", options$group)))))
        if (length(observed) != 2)
          return(results(error_message(T(
            sprintf("La variable %s tiene %d categor\u00edas: elige las dos que quieres comparar.", options$group, length(observed)),
            sprintf("Variable %s has %d categories: choose the two to compare.", options$group, length(observed))))))
        groups <- observed
      }
      keep <- !is.na(g) & as.character(g) %in% groups
      if (any(!keep)) pre_notes <- c(pre_notes, T(
        sprintf("Se excluyen %d casos que no pertenecen a los grupos comparados o tienen perdido el grupo.", sum(!keep)),
        sprintf("%d cases outside the compared groups or with a missing group are excluded.", sum(!keep))))
    }
    if (options$missing == "listwise") {
      cc <- stats::complete.cases(data[vars])
      if (any(keep & !cc)) pre_notes <- c(pre_notes, T(
        sprintf("Se excluyen %d casos con alg\u00fan valor perdido en las variables dependientes.", sum(keep & !cc)),
        sprintf("%d cases with a missing value in any dependent variable are excluded.", sum(keep & !cc))))
      keep <- keep & cc
    }
    for (v in vars) {
      ok <- keep & !is.na(data[[v]])
      if (design == "one") {
        comps[[v]] <- list(label = v, x = data[[v]][ok])
      } else {
        gv <- as.character(data[[options$group]])
        comps[[v]] <- list(label = v, x = data[[v]][ok & gv == groups[1]], y = data[[v]][ok & gv == groups[2]],
                           groups = groups)
      }
    }
  }

  too_small <- vapply(comps, function(cp) {
    if (design == "ind") min(length(cp$x), length(cp$y)) < 2 else length(cp$x) < 2
  }, TRUE)
  if (any(too_small)) pre_notes <- c(pre_notes, T(
    sprintf("Sin casos suficientes para: %s.", paste(vapply(comps[too_small], `[[`, "", "label"), collapse = ", ")),
    sprintf("Not enough cases for: %s.", paste(vapply(comps[too_small], `[[`, "", "label"), collapse = ", "))))
  comps <- comps[!too_small]
  # Sin variación no hay error típico (mismo criterio que stats::t.test()).
  flat <- vapply(comps, function(cp) {
    if (design == "ind") {
      se <- sqrt(stats::var(cp$x) / length(cp$x) + stats::var(cp$y) / length(cp$y))
      se <= 10 * .Machine$double.eps * max(abs(mean(cp$x)), abs(mean(cp$y)))
    } else {
      z <- if (design == "paired") cp$x - cp$y else cp$x
      stats::sd(z) / sqrt(length(z)) <= 10 * .Machine$double.eps * abs(mean(if (design == "paired") cp$x else z))
    }
  }, TRUE)
  if (any(flat)) pre_notes <- c(pre_notes, T(
    sprintf("Sin variaci\u00f3n en los datos (no se puede hacer la prueba): %s.", paste(vapply(comps[flat], `[[`, "", "label"), collapse = ", ")),
    sprintf("No variation in the data (the test cannot be computed): %s.", paste(vapply(comps[flat], `[[`, "", "label"), collapse = ", "))))
  comps <- comps[!flat]
  if (!length(comps)) return(results(error_message(paste(pre_notes, collapse = " "))))

  items <- list()
  tests <- c(welch = isTRUE(options$welch), student = isTRUE(options$student),
             mann_whitney = isTRUE(options$mann_whitney), wilcoxon = isTRUE(options$wilcoxon),
             sign = isTRUE(options$sign))
  tests <- names(tests)[tests]
  test_name <- function(t) switch(t,
    student = T("*t* de Student", "Student's *t*"), welch = T("*t* de Welch", "Welch's *t*"),
    mann_whitney = T("*U* de Mann-Whitney", "Mann-Whitney *U*"),
    wilcoxon = T("*W* de Wilcoxon", "Wilcoxon *W*"), sign = T("Signos", "Sign test"))

  # Pruebas -------------------------------------------------------------------
  rows <- list(); es_rows <- list(); report <- character(0); mc_rows <- character(0)
  pc <- perm_control(options); methods_used <- character(0); fallback <- FALSE
  for (cp in comps) {
    x <- cp$x; y <- cp$y
    diffs <- if (design == "paired") x - y else NULL
    sentences <- character(0)
    for (t in tests) {
      r <- list(tid = t, variable = cp$label, test = test_name(t), stat = NA_real_, df = NA_real_, p = NA_real_, p_asym = NA_real_,
                md = NA_real_, se = NA_real_, md_low = NA_real_, md_high = NA_real_)
      es <- list()
      if (t %in% c("student", "welch")) {
        tt <- switch(design,
          one = stats::t.test(x, mu = mu, alternative = alt, conf.level = level),
          ind = stats::t.test(x, y, var.equal = t == "student", alternative = alt, conf.level = level),
          paired = stats::t.test(x, y, paired = TRUE, alternative = alt, conf.level = level))
        est <- if (design == "ind") unname(tt$estimate[1] - tt$estimate[2]) else unname(tt$estimate)
        r[c("stat", "df", "p", "md", "se")] <- list(unname(tt$statistic), unname(tt$parameter), tt$p.value,
                                                   est - mu, tt$stderr)
        r[c("md_low", "md_high")] <- as.list(tt$conf.int - mu)
        # d y g
        sdz <- switch(design,
          one = list(s = stats::sd(x), hn = 1 / length(x)),
          ind = if (t == "student") {
            n1 <- length(x); n2 <- length(y)
            list(s = sqrt(((n1 - 1) * stats::var(x) + (n2 - 1) * stats::var(y)) / (n1 + n2 - 2)), hn = 1 / n1 + 1 / n2)
          } else {
            n1 <- length(x); n2 <- length(y); s1 <- stats::var(x); s2 <- stats::var(y)
            list(s = sqrt((s1 + s2) / 2), hn = 2 * (n2 * s1 + n1 * s2) / (n1 * n2 * (s1 + s2)))
          },
          paired = list(s = stats::sd(diffs), hn = 1 / length(diffs)))
        dav <- design == "paired" && identical(options$es_standardizer, "dav")
        dname <- if (design == "paired") if (dav) "*d*~av~" else "*d*~z~" else T("*d* de Cohen", "Cohen's *d*")
        gname <- if (design == "paired") if (dav) "*g*~av~" else "*g*~z~" else T("*g* de Hedges", "Hedges' *g*")
        for (h in c(FALSE, TRUE)) {
          if ((!h && !isTRUE(options$es_d)) || (h && !isTRUE(options$es_g))) next
          v <- if (dav) d_av(x, y, level, alt, hedges = h) else
            cohen_d(est - mu, sdz$s, tt$stderr, unname(tt$parameter), sdz$hn, level, alt, hedges = h)
          es[[length(es) + 1]] <- list(measure = if (h) gname else dname, value = v)
        }
      } else if (t %in% c("wilcoxon", "mann_whitney")) {
        wt <- switch(design,
          one = signrank_test(x - mu, alt, pc),
          ind = ranksum_test(x, y, alt, pc),
          paired = signrank_test(diffs, alt, pc))
        methods_used <- c(methods_used, wt$method)
        fallback <- fallback || isTRUE(wt$fallback)
        if (wt$method == "montecarlo") {
          lvt <- format_number(pc$ci * 100, if ((pc$ci * 100) %% 1 == 0) 0 else 1, lang)
          mc_rows <- c(mc_rows, T(
            sprintf("%s (%s): *p* por Monte Carlo, IC %s %% %s.", test_name(t), cp$label, lvt, format_ci(wt$p_ci[1], wt$p_ci[2], 3, lang)),
            sprintf("%s (%s): Monte Carlo *p*, %s%% CI %s.", test_name(t), cp$label, lvt, format_ci(wt$p_ci[1], wt$p_ci[2], 3, lang))))
        }
        r[c("stat", "p", "p_asym")] <- list(wt$stat, wt$p, wt$p_asym)
        if (isTRUE(options$es_rb)) {
          v <- if (design == "ind") rank_biserial(level, alt, x = x, y = y) else
            rank_biserial(level, alt, d = if (design == "one") x - mu else diffs)
          es[[length(es) + 1]] <- list(measure = "*r*~rb~", value = v)
        }
      } else if (t == "sign") {
        nz <- diffs[diffs != 0]
        bt <- stats::binom.test(sum(nz > 0), length(nz), 0.5, alternative = alt)
        r[c("stat", "p")] <- list(sum(nz > 0), bt$p.value)
      }
      rows[[length(rows) + 1]] <- r
      for (e in es) es_rows[[length(es_rows) + 1]] <- list(variable = cp$label, test = test_name(t),
        measure = e$measure, value = unname(e$value["value"]), low = unname(e$value["low"]), high = unname(e$value["high"]))
      sentences <- c(sentences, ttest_sentence(t, r, es, options, s))
    }
    if (length(sentences)) report <- c(report, paste0(cp$label, ": ", paste(sentences, collapse = "; "), "."))
  }

  # Notas de la tabla de pruebas
  h1 <- switch(design,
    one = sprintf("\u03bc %s %s", c(two.sided = "\u2260", greater = ">", less = "<")[[alt]], fnum(mu)),
    ind = sprintf("\u03bc~%s~ %s \u03bc~%s~", comps[[1]]$groups[1], c(two.sided = "\u2260", greater = ">", less = "<")[[alt]],
                  comps[[1]]$groups[2]),
    paired = sprintf(T("\u03bc~dif~ %s 0 (dif = primera medida \u2212 segunda)", "\u03bc~diff~ %s 0 (diff = first measure \u2212 second)"),
                     c(two.sided = "\u2260", greater = ">", less = "<")[[alt]]))
  test_notes <- c(pre_notes, paste0(T("Hip\u00f3tesis alternativa: ", "Alternative hypothesis: "), h1, "."))
  if (isTRUE(options$mean_diff) && any(tests %in% c("student", "welch"))) test_notes <- c(test_notes, T(
    "Diferencia: diferencia de medias, con su error t\u00edpico (*ET*) e IC.",
    "Difference: mean difference, with its standard error (*SE*) and CI."))
  if (alt != "two.sided" && isTRUE(options$mean_diff)) test_notes <- c(test_notes, T(
    "Los IC son unilaterales, de acuerdo con la hip\u00f3tesis alternativa.",
    "Confidence intervals are one-sided, following the alternative hypothesis."))
  rank_tests <- any(tests %in% c("wilcoxon", "mann_whitney"))
  show_asym <- rank_tests && isTRUE(options$p_asymptotic)
  if (rank_tests) test_notes <- c(test_notes, exact_note(T, pc, unique(methods_used), asym = show_asym, fallback = fallback,
    asym_text = if (identical(pc$zero, "pratt")) T("*p* asint\u00f3tico: aproximaci\u00f3n normal con correcci\u00f3n por continuidad.",
                                                    "Asymptotic *p*: normal approximation with continuity correction.")), mc_rows,
    if ("wilcoxon" %in% tests && identical(pc$zero, "pratt")) T("Wilcoxon: diferencias nulas tratadas con el m\u00e9todo de Pratt (1959).",
                                                               "Wilcoxon: zero differences handled with Pratt's (1959) method."))
  if ("sign" %in% tests) test_notes <- c(test_notes, T(
    "En la prueba de los signos, el estad\u00edstico es el n\u00famero de diferencias positivas (prueba binomial exacta).",
    "In the sign test, the statistic is the number of positive differences (exact binomial test)."))

  # Descriptivos
  if (isTRUE(options$descriptives)) items[[length(items) + 1]] <- ttest_descriptives(
    comps, design, level, ci_title, T, median = any(tests %in% c("mann_whitney", "wilcoxon", "sign")))

  # Supuestos (todos en una tabla)
  arows <- list()
  if (isTRUE(options$shapiro)) {
    chk <- T("Normalidad (*W* de Shapiro-Wilk)", "Normality (Shapiro-Wilk *W*)")
    if (design == "paired") chk <- T("Normalidad de las diferencias (*W* de Shapiro-Wilk)",
                                     "Normality of differences (Shapiro-Wilk *W*)")
    for (cp in comps) {
      samples <- switch(design, one = list(cp$x), ind = list(cp$x, cp$y), paired = list(cp$x - cp$y))
      grp <- if (design == "ind") cp$groups else NA_character_
      for (k in seq_along(samples)) {
        w <- shapiro_safe(samples[[k]])
        arows[[length(arows) + 1]] <- assumption_row(chk, cp$label, w[["W"]], w[["p"]], group = grp[k])
      }
    }
  }
  if (design == "ind" && isTRUE(options$levene)) {
    chk <- if (options$levene_center == "median")
      T("Homogeneidad de varianzas (*F* de Levene, centrada en la mediana)", "Equality of variances (Levene's *F*, median-centered)") else
      T("Homogeneidad de varianzas (*F* de Levene)", "Equality of variances (Levene's *F*)")
    for (cp in comps) {
      l <- levene_test(c(cp$x, cp$y), rep(1:2, c(length(cp$x), length(cp$y))), options$levene_center)
      arows[[length(arows) + 1]] <- assumption_row(chk, cp$label, l$F, l$p,
        df = paste0(format_number(l$df1, 0, lang), "; ", format_number(l$df2, 0, lang)))
    }
  }
  if (length(arows)) items[[length(items) + 1]] <- assumption_table(arows, lang)

  # Tabla de pruebas
  if (length(rows)) {
    tab <- do.call(rbind, lapply(rows, as.data.frame))
    tab$md_ci <- Map(c, tab$md_low, tab$md_high)
    stat_title <- T("Estad\u00edstico", "Statistic")
    cols <- list(res_col("variable", T("Variable", "Variable"), "text"), res_col("test", T("Prueba", "Test"), "text"),
                 res_col("stat", stat_title), res_col("df", T("*gl*", "*df*")), res_col("p", "*p*", "p"))
    if (show_asym) cols <- c(cols, list(res_col("p_asym", T("*p* asint\u00f3tico", "Asymptotic *p*"), "p")))
    if (isTRUE(options$mean_diff) && any(tests %in% c("student", "welch"))) cols <- c(cols, list(
      res_col("md", T("Diferencia", "Difference")), res_col("se", T("*ET*", "*SE*")),
      res_col("md_ci", ci_title(), "ci")))
    if (all(tests %in% c("mann_whitney", "wilcoxon", "sign"))) cols <- cols[-4]
    # gl enteros salvo en Welch; estad\u00edsticos de rangos sin decimales si son enteros.
    tab$df <- lapply(seq_len(nrow(tab)), function(i) if (is.na(tab$df[i])) NA else
      if (tab$tid[i] == "welch") fnum(tab$df[i]) else format_number(tab$df[i], 0, lang))
    tab$stat <- lapply(seq_len(nrow(tab)), function(i) {
      v <- tab$stat[i]
      if (tab$tid[i] %in% c("mann_whitney", "wilcoxon", "sign") && v %% 1 == 0) format_number(v, 0, lang) else fnum(v)
    })
    # Tamaños del efecto en la propia tabla: una columna por medida, valor [IC].
    if (length(es_rows)) {
      et <- do.call(rbind, lapply(es_rows, as.data.frame))
      measures <- unique(et$measure)
      for (k in seq_along(measures)) {
        tab[[paste0("m", k)]] <- lapply(seq_len(nrow(tab)), function(r) {
          hit <- et[et$variable == tab$variable[r] & et$test == tab$test[r] & et$measure == measures[k], ]
          if (!nrow(hit)) return(NA)
          format_est_ci(hit$value, if (isTRUE(options$es_ci)) hit$low else NA, if (isTRUE(options$es_ci)) hit$high else NA,
                        s$decimals, lang, leading_zero = measures[k] != "*r*~rb~")
        })
      }
      cols <- c(cols, lapply(seq_along(measures), function(k) res_col(paste0("m", k), measures[k], "number")))
      test_notes <- c(test_notes,
                      if (isTRUE(options$es_ci)) T(sprintf("Tama\u00f1os del efecto con su IC %s %% entre corchetes.", lvl_txt),
                                                   sprintf("Effect sizes with their %s%% CI in brackets.", lvl_txt)),
                      ttest_es_notes(design, tests, options, alt, T))
      attr(tab, "values") <- et
    }
    items[[length(items) + 1]] <- result_table(tab, cols, title = switch(design,
        one = T("Prueba t para una muestra", "One-sample t-test"),
        ind = T("Prueba t para muestras independientes", "Independent samples t-test"),
        paired = T("Prueba t para muestras relacionadas", "Paired samples t-test")),
      notes = test_notes, report = if (length(report)) apa_report(report))
  } else {
    items[[length(items) + 1]] <- note(T("Selecciona alguna prueba en Supuestos.", "Select a test under Assumptions."))
  }

  # Correlación entre las medidas
  if (design == "paired" && isTRUE(options$pair_cor)) {
    ct <- do.call(rbind, lapply(comps, function(cp) {
      k <- cor_test_safe(cp$x, cp$y)
      data.frame(variable = cp$label, n = length(cp$x), r = unname(k$estimate), p = k$p.value)
    }))
    items[[length(items) + 1]] <- result_table(ct, list(res_col("variable", T("Pareja", "Pair"), "text"),
      res_col("n", "*n*", "integer"), res_col("r", "*r*", "number_nolead"), res_col("p", "*p*", "p")),
      title = T("Correlaci\u00f3n entre las medidas", "Correlation between measures"),
      notes = T("Correlaci\u00f3n de Pearson.", "Pearson correlation."))
  }

  items <- c(items, ttest_plots(comps, design, options, level, mu, T))
  do.call(results, items)
}

# Frase APA de una prueba.
ttest_sentence <- function(t, r, es, options, s) {
  lang <- s$lang
  T <- function(es_, en) if (lang == "es") es_ else en
  f <- function(x, lead = TRUE) format_number(x, s$decimals, lang, leading_zero = lead)
  lvl <- level_text(options$ci_level, lang)
  ci_txt <- function(lo, hi, lead = TRUE) paste0(T(paste0("IC ", lvl, " % "), paste0(lvl, "% CI ")), format_ci(lo, hi, s$decimals, lang, leading_zero = lead))
  stat <- switch(t,
    student = paste0("*t*(", format_number(r$df, 0, lang), ") = ", f(r$stat)),
    welch = paste0("*t*(", f(r$df), ") = ", f(r$stat)),
    mann_whitney = paste0("*U* = ", format_number(r$stat, if (r$stat %% 1 == 0) 0 else 1, lang)),
    wilcoxon = paste0("*W* = ", format_number(r$stat, if (r$stat %% 1 == 0) 0 else 1, lang)),
    sign = paste0(T("signos: ", "sign test: "), format_number(r$stat, 0, lang), T(" diferencias positivas", " positive differences")))
  parts <- c(stat, paste0("*p* ", p_text(r$p, s)))
  for (e in es) {
    # La correlación biserial de rangos no puede pasar de 1.
    lead <- !grepl("rb", e$measure, fixed = TRUE)
    parts <- c(parts, paste0(e$measure, " = ", f(e$value["value"], lead),
                             if (isTRUE(options$es_ci) && all(is.finite(e$value[c("low", "high")])))
                               paste0(", ", ci_txt(e$value["low"], e$value["high"], lead))))
  }
  paste(parts, collapse = ", ")
}

ttest_es_notes <- function(design, tests, options, alt, T) {
  notes <- character(0)
  par <- any(tests %in% c("student", "welch")) && (isTRUE(options$es_d) || isTRUE(options$es_g))
  if (par) notes <- c(notes, switch(design,
    one = T("*d* = (*M* \u2212 valor de prueba) / *DT*.", "*d* = (*M* \u2212 test value) / *SD*."),
    ind = c(if ("student" %in% tests) T("Con *t* de Student, *d* usa la *DT* combinada.", "With Student's *t*, *d* uses the pooled *SD*."),
            if ("welch" %in% tests) T("Con *t* de Welch, *d* usa la ra\u00edz de la media de las varianzas.",
                                      "With Welch's *t*, *d* uses the square root of the mean of the variances.")),
    paired = if (identical(options$es_standardizer, "dav"))
      T("*d*~av~ = diferencia de medias / media de las *DT*; IC bootstrap BCa (5000 r\u00e9plicas).",
        "*d*~av~ = mean difference / mean of the *SD*s; BCa bootstrap CI (5000 resamples).") else
      T("*d*~z~ = diferencia de medias / *DT* de las diferencias.", "*d*~z~ = mean difference / *SD* of the differences.")))
  if (par && isTRUE(options$es_g)) notes <- c(notes, T("*g* aplica a *d* la correcci\u00f3n exacta de Hedges.",
                                                     "*g* applies Hedges' exact correction to *d*."))
  if (isTRUE(options$es_ci)) {
    m <- c(if (par && !identical(options$es_standardizer, "dav"))
             T("IC de *d* y *g* por la distribuci\u00f3n *t* no centrada", "CIs for *d* and *g* from the noncentral *t* distribution"),
           if (any(tests %in% c("wilcoxon", "mann_whitney")) && isTRUE(options$es_rb))
             T("IC de *r*~rb~ por la transformaci\u00f3n de Fisher", "CIs for *r*~rb~ via Fisher's transformation"))
    if (length(m)) notes <- c(notes, paste0(paste(m, collapse = T("; ", "; ")), "."))
    if (alt != "two.sided") notes <- c(notes, T("IC unilaterales, de acuerdo con la hip\u00f3tesis alternativa.",
                                                "One-sided CIs, following the alternative hypothesis."))
  }
  notes
}

ttest_descriptives <- function(comps, design, level, ci_title, T, median = FALSE) {
  one <- function(label, group, x) {
    n <- length(x); m <- mean(x); sd <- stats::sd(x); se <- sd / sqrt(n)
    q <- stats::qt((1 + level) / 2, n - 1)
    data.frame(variable = label, group = group, n = n, mean = m, median = stats::median(x), sd = sd, se = se,
               low = m - q * se, high = m + q * se)
  }
  tab <- do.call(rbind, lapply(comps, function(cp) switch(design,
    one = one(cp$label, NA, cp$x),
    ind = rbind(one(cp$label, cp$groups[1], cp$x), one("", cp$groups[2], cp$y)),
    paired = rbind(one(cp$v1, NA, cp$x), one(cp$v2, NA, cp$y),
                   one(T("Diferencia", "Difference"), NA, cp$x - cp$y)))))
  cols <- list(res_col("variable", T("Variable", "Variable"), "text"))
  if (design == "ind") cols <- c(cols, list(res_col("group", T("Grupo", "Group"), "text")))
  cols <- c(cols, list(res_col("n", "*n*", "integer"), res_col("mean", "*M*")),
            if (median) list(res_col("median", "*Mdn*")), list(res_col("sd", T("*DT*", "*SD*")),
                       res_col("se", T("*ET*", "*SE*")), res_col("ci", ci_title(), "ci")))
  notes <- if (design == "paired") T("Diferencia = primera medida \u2212 segunda, con los casos completos de cada pareja.",
                                     "Difference = first measure \u2212 second, using complete cases of each pair.")
  result_table(tab, cols, title = if (design == "ind") T("Descriptivos por grupo", "Group descriptives") else
    T("Descriptivos", "Descriptives"), notes = notes)
}

ttest_plots <- function(comps, design, options, level, mu, T) {
  items <- list()
  lang <- T("es", "en")
  lvl <- level_text(options$ci_level, lang)
  summ <- function(x, label) {
    n <- length(x); m <- mean(x); se <- stats::sd(x) / sqrt(n); q <- stats::qt((1 + level) / 2, n - 1)
    data.frame(x = label, m = m, low = m - q * se, high = m + q * se)
  }
  bar_note <- T(sprintf("Las barras de error representan el IC %s %% de la media.", lvl),
                sprintf("Error bars show the %s%% CI of the mean.", lvl))
  for (cp in comps) {
    if (isTRUE(options$plot_means)) {
      df <- switch(design,
        one = summ(cp$x, cp$label),
        ind = rbind(summ(cp$x, cp$groups[1]), summ(cp$y, cp$groups[2])),
        paired = rbind(summ(cp$x, cp$v1), summ(cp$y, cp$v2)))
      df$x <- factor(df$x, levels = unique(df$x))
      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$m))
      if (design == "paired" && isTRUE(options$plot_lines)) {
        ind <- data.frame(id = rep(seq_along(cp$x), 2), x = factor(rep(c(cp$v1, cp$v2), each = length(cp$x)), levels = levels(df$x)),
                          y = c(cp$x, cp$y))
        p <- p + ggplot2::geom_line(data = ind, ggplot2::aes(x = .data$x, y = .data$y, group = .data$id),
                                    colour = "#9aa1aa", alpha = .45, linewidth = .3) +
          ggplot2::geom_point(data = ind, ggplot2::aes(x = .data$x, y = .data$y), colour = "#9aa1aa", alpha = .45, size = .8)
      }
      if (design == "one") p <- p + ggplot2::geom_hline(yintercept = mu, linetype = "dashed", colour = style_accent())
      if (design == "paired") p <- p + ggplot2::geom_line(ggplot2::aes(group = 1), linewidth = .5)
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high), width = .12, linewidth = .5) +
        ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .8) +
        ggplot2::labs(x = if (design == "ind") options$group else NULL,
                      y = if (design == "paired") T("Media", "Mean") else cp$label) + theme_apa()
      if (isTRUE(options$plot_y0)) p <- p + ggplot2::expand_limits(y = 0)
      note_txt <- bar_note
      if (design == "one") note_txt <- paste(note_txt, T(sprintf("La l\u00ednea discontinua marca el valor de prueba (%s).",
                                                                  format_number(mu, 2, lang)),
                                                          sprintf("The dashed line marks the test value (%s).", format_number(mu, 2, lang))))
      items[[length(items) + 1]] <- result_plot(p, title = paste0(T("Medias de ", "Means of "), cp$label),
                                                note = note_txt, width = if (design == "one") 3.5 else 4.5)
    }
    if (isTRUE(options$plot_qq)) {
      df <- switch(design,
        one = data.frame(v = cp$x, g = ""),
        ind = data.frame(v = c(cp$x, cp$y), g = factor(rep(cp$groups, c(length(cp$x), length(cp$y))), levels = cp$groups)),
        paired = data.frame(v = cp$x - cp$y, g = ""))
      p <- ggplot2::ggplot(df, ggplot2::aes(sample = .data$v)) +
        ggplot2::stat_qq_line(colour = style_accent(), linewidth = .7) +
        ggplot2::stat_qq(shape = 21, fill = "white", colour = "black", size = 1.6) +
        ggplot2::labs(x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"),
                      y = T("Cuantiles observados", "Observed quantiles")) + theme_apa()
      if (design == "ind") p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$g))
      title <- if (design == "paired") paste0(T("Gr\u00e1fico Q-Q de las diferencias: ", "Q-Q plot of differences: "), cp$label) else
        paste0(T("Gr\u00e1fico Q-Q de ", "Q-Q plot of "), cp$label)
      items[[length(items) + 1]] <- result_plot(p, title = title)
    }
  }
  items
}
