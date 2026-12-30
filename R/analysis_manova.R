# MANOVA ---------------------------------------------------------------------------------
#
# Varias variables dependientes con factores entre-sujetos, covariables
# (MANCOVA) y, si se miden en varias celdas intra, factores intra-sujetos
# (MANOVA doblemente multivariado). Los cálculos multivariados están en
# manova_engine.R; los análisis de seguimiento de cada VD reutilizan el motor
# y las tablas del ANOVA.

manova_measures <- function(text) {
  m <- trimws(strsplit(if (is.null(text)) "" else text, "[;,]")[[1]])
  m[nzchar(m)]
}

analysis_manova <- function() {
  L <- function(es, en) list(es = es, en = en)
  factors <- function(values) {
    wn <- if (nzchar(trimws(values$within %||% "")) && length(values$dv) >= 2) {
      tryCatch(vapply(parse_within(values$within, values$dv), `[[`, "", "name"), error = function(e) character(0))
    } else character(0)
    unique(c(values$between, wn))
  }
  pick <- function(id, label, max = Inf, help = NULL)
    opt_pick(id, label, of = c("between", "dv", "within"), choices = factors, max = max, help = help)
  has_within <- function(v) nzchar(trimws(v$within %||% ""))
  comet_analysis(
    id = "manova", menu = "anova", order = 2,
    title = L("MANOVA", "MANOVA"),
    keywords = kw(
      c("multivariado", "multivariante", "varias variables dependientes", "mancova", "pillai", "lambda de wilks",
        "hotelling", "roy", "m de box", "doblemente multivariado", "medidas repetidas", "analisis discriminante",
        "funciones discriminantes", "correlacion canonica", "t2 de hotelling", "anova de seguimiento"),
      c("multivariate", "several dependent variables", "mancova", "pillai", "wilks' lambda", "hotelling", "roy",
        "box's m", "doubly multivariate", "repeated measures", "discriminant analysis", "discriminant functions",
        "canonical correlation", "hotelling's t2", "follow-up anova")),
    options = list(
      opt_section("variables",
        opt_variables("dv", L("Variables dependientes", "Dependent variables"), measures = "continuous",
                      help = L(paste("Sin factores intra-sujetos, cada variable es una VD (al menos dos). Con factores intra,",
                                     "una columna por cada VD y cada nivel (o combinaci\u00f3n de niveles): primero todas las de la",
                                     "primera VD, luego las de la segunda, etc."),
                               paste("Without within-subjects factors, each variable is a DV (at least two). With within factors,",
                                     "one column per DV and level (or combination of levels): first all those of the first DV,",
                                     "then those of the second, etc."))),
        opt_text("within", L("Factores intra-sujetos (opcional)", "Within-subjects factors (optional)"),
                 placeholder = L("tiempo(pre, post)", "time(pre, post)"),
                 help = L("Como en el ANOVA: tiempo(pre, post); tarea(A, B). D\u00e9jalo vac\u00edo si no hay medidas repetidas.",
                          "As in ANOVA: time(pre, post); task(A, B). Leave empty without repeated measures.")),
        opt_text("measures", L("Nombres de las VD (con factores intra)", "DV names (with within factors)"),
                 placeholder = L("ansiedad; depresi\u00f3n", "anxiety; depression"),
                 help = L("Separados por punto y coma, en el orden de las columnas.", "Separated by semicolons, in column order.")),
        opt_variables("between", L("Factores entre-sujetos", "Between-subjects factors"),
                      measures = c("nominal", "ordinal"), required = FALSE),
        opt_variables("covariates", L("Covariables", "Covariates"), measures = "continuous", required = FALSE)
      ),
      opt_section("initial",
        opt_choice("ss_type", L("Sumas de cuadrados", "Sums of squares"),
                   list(`3` = L("Tipo III", "Type III"), `2` = L("Tipo II", "Type II"), `1` = L("Tipo I", "Type I"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_checkbox("descriptives", L("Medias marginales estimadas y descriptivos de cada VD", "Estimated marginal means and descriptives of each DV"), TRUE),
        opt_report()
      ),
      opt_section("hypothesis", label = L("Contrastes multivariados", "Multivariate tests"),
        opt_checkbox("mv_pillai", L("Traza de Pillai", "Pillai's trace"), TRUE),
        opt_checkbox("mv_wilks", L("Lambda de Wilks", "Wilks' lambda"), TRUE),
        opt_checkbox("mv_hotelling", L("Traza de Hotelling-Lawley", "Hotelling-Lawley trace"), FALSE),
        opt_checkbox("mv_roy", L("Ra\u00edz mayor de Roy", "Roy's largest root"), FALSE)
      ),
      opt_section("assumptions",
        opt_group(L("Comprobaci\u00f3n", "Checks"),
          opt_checkbox("box_m", L("Igualdad de las matrices de covarianzas (*M* de Box)", "Equality of covariance matrices (Box's *M*)"), TRUE),
          opt_checkbox("levene", L("Homogeneidad de varianzas de cada VD (Levene)", "Equality of variances of each DV (Levene)"), TRUE),
          opt_checkbox("mardia", L("Normalidad multivariante de los residuos (Mardia)", "Multivariate normality of residuals (Mardia)"), TRUE),
          opt_checkbox("normality", L("Normalidad de los residuos de cada VD (Shapiro-Wilk)", "Normality of the residuals of each DV (Shapiro-Wilk)"), TRUE),
          opt_checkbox("dv_corr", L("Correlaci\u00f3n entre las VD (esfericidad de Bartlett)", "Correlation between DVs (Bartlett's sphericity)"), TRUE),
          opt_checkbox("slopes", L("Homogeneidad de pendientes (MANCOVA)", "Homogeneity of slopes (MANCOVA)"), TRUE),
          opt_choice("levene_center", L("Centro de la prueba de Levene", "Levene's test center"),
                     list(median = L("Mediana (Brown-Forsythe)", "Median (Brown-Forsythe)"), mean = L("Media", "Mean"))),
          opt_choice("levene_on", L("Con covariables, prueba de Levene sobre", "With covariates, Levene's test on"),
                     list(residuals = L("Los residuos del modelo", "The model residuals"), dv = L("La variable dependiente", "The dependent variable")),
                     help = L(paste("El supuesto se refiere a la varianza de los errores: con covariables, la de los residuos.",
                                    "La de la variable dependiente mezcla esa varianza con la que explican las covariables."),
                              paste("The assumption concerns the error variance: with covariates, that of the residuals.",
                                    "That of the dependent variable mixes it with the variance explained by the covariates.")))
        )
      ),
      opt_section("effect",
        opt_checkbox("es_etap", "\u03b7\u00b2~p~", FALSE),
        opt_checkbox("es_omegap", "\u03c9\u00b2~p~", TRUE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
      ),
      opt_section("custom", label = L("An\u00e1lisis de seguimiento", "Follow-up analyses"),
        opt_group(L("ANOVA de cada VD", "ANOVA of each DV"),
          opt_checkbox("univariate", L("ANOVA de seguimiento de cada VD", "Follow-up ANOVA of each DV"), TRUE),
          opt_choice("univariate_adjust", L("Correcci\u00f3n de *p* entre las VD", "*p* correction across DVs"),
                     list(holm = "Holm", bonferroni = "Bonferroni", bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
                          none = L("Sin correcci\u00f3n", "No correction"))),
          opt_choice("univariate_sph", L("Correcci\u00f3n de esfericidad", "Sphericity correction"),
                     list(gg = "Greenhouse-Geisser", hf = "Huynh-Feldt", none = L("Ninguna", "None")))
        ),
        opt_group(L("An\u00e1lisis discriminante descriptivo", "Descriptive discriminant analysis"),
          opt_checkbox("discriminant", L("Funciones discriminantes de cada factor entre-sujetos", "Discriminant functions of each between-subjects factor"), TRUE)
        )
      ),
      opt_section("custom", label = L("Comparaciones m\u00faltiples", "Multiple comparisons"),
        opt_group(L("Contrastes planificados (cada VD)", "Planned contrasts (each DV)"),
          pick("contrast_factors", L("Factores", "Factors")),
          opt_choice("contrast_type", L("Tipo de contraste", "Contrast type"),
                     list(simple = L("Simple (frente a la primera categor\u00eda)", "Simple (vs. first category)"),
                          deviation = L("Desviaci\u00f3n (frente a la media global)", "Deviation (vs. grand mean)"),
                          repeated = L("Repetido (categor\u00edas consecutivas)", "Repeated (consecutive categories)"),
                          helmert = L("Helmert (frente a las siguientes)", "Helmert (vs. subsequent)"),
                          difference = L("Diferencia (frente a las anteriores)", "Difference (vs. previous)"),
                          polynomial = L("Polin\u00f3mico", "Polynomial")))
        ),
        opt_group(L("Comparaciones post hoc", "Post hoc comparisons"),
          pick("posthoc_terms", L("Factores", "Factors")),
          opt_checkbox("ph_multivariate", L("Multivariadas (*T*\u00b2 de Hotelling, todas las VD)", "Multivariate (Hotelling's *T*\u00b2, all DVs)"), TRUE),
          opt_choice("ph_mv_adjust", L("Correcci\u00f3n de las multivariadas", "Correction of the multivariate ones"),
                     list(holm = "Holm", bonferroni = "Bonferroni", bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
                          none = L("Sin correcci\u00f3n", "No correction"))),
          opt_checkbox("ph_tukey", L("Tukey (cada VD)", "Tukey (each DV)"), TRUE),
          opt_checkbox("ph_bonferroni", L("Bonferroni (cada VD)", "Bonferroni (each DV)"), FALSE),
          opt_checkbox("ph_holm", L("Holm (cada VD)", "Holm (each DV)"), FALSE),
          opt_checkbox("ph_scheffe", L("Scheff\u00e9 (cada VD)", "Scheff\u00e9 (each DV)"), FALSE),
          opt_checkbox("ph_bh", L("Benjamini-Hochberg (cada VD)", "Benjamini-Hochberg (each DV)"), FALSE),
          opt_checkbox("ph_by", L("Benjamini-Yekutieli (cada VD)", "Benjamini-Yekutieli (each DV)"), FALSE),
          opt_checkbox("ph_none", L("Sin correcci\u00f3n (cada VD)", "No correction (each DV)"), FALSE),
          opt_checkbox("ph_games", L("Games-Howell (cada VD; A-CA)", "Games-Howell (each DV; A-CR)"), FALSE),
          opt_checkbox("ph_d", L("*d* de Cohen", "Cohen's *d*"), TRUE),
          opt_checkbox("ph_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
        ),
        opt_group(L("Efectos simples (cada VD)", "Simple effects (each DV)"),
          pick("se_factors", L("Factores de la interacci\u00f3n", "Interaction factors"), max = 3,
               help = L("Como en el ANOVA, en cada VD.", "As in ANOVA, for each DV.")),
          opt_checkbox("se_evaluate", L("Evaluar los efectos simples", "Evaluate simple effects"), TRUE),
          opt_checkbox("se_compare", L("Comparar los efectos simples entre s\u00ed (diferencias de diferencias)",
                                       "Compare simple effects with each other (differences of differences)"), TRUE),
          opt_choice("se_adjust", L("Correcci\u00f3n al evaluarlos", "Correction when evaluating"),
                     list(holm = "Holm", bonferroni = "Bonferroni", tukey = "Tukey", bh = "Benjamini-Hochberg",
                          by = "Benjamini-Yekutieli", none = L("Sin correcci\u00f3n", "No correction"))),
          opt_choice("se_compare_adjust", L("Correcci\u00f3n al compararlos", "Correction when comparing"),
                     list(holm = "Holm", bonferroni = "Bonferroni", bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
                          none = L("Sin correcci\u00f3n (como emmeans)", "No correction (as emmeans)")))
        )
      ),
      opt_section("plots",
        opt_checkbox("plot_means", L("Gr\u00e1fico de medias marginales de cada VD", "Marginal means plot of each DV"), FALSE),
        opt_checkbox("plot_qq", L("Gr\u00e1fico Q-Q de los residuos de cada VD", "Q-Q plot of the residuals of each DV"), FALSE),
        pick("plot_x", L("Eje horizontal", "Horizontal axis"), max = 1),
        pick("plot_lines", L("L\u00edneas separadas", "Separate lines"), max = 1),
        pick("plot_panels", L("Gr\u00e1ficos separados", "Separate plots"), max = 1),
        opt_choice("plot_error", L("Barras de error", "Error bars"),
                   list(ci = L("Intervalo de confianza", "Confidence interval"), se = L("Error t\u00edpico", "Standard error"),
                        none = L("Ninguna", "None"))),
        opt_choice("plot_ci_type", L("Barras de error con factores intra", "Error bars with within factors"),
                   list(within = L("Intra-sujetos (Cousineau-Morey)", "Within-subjects (Cousineau-Morey)"),
                        between = L("Del modelo (entre sujetos)", "From the model (between subjects)"))),
        opt_checkbox("plot_individual", L("L\u00edneas individuales (factor intra en el eje horizontal)",
                                          "Individual lines (within factor on the horizontal axis)"), FALSE),
        opt_checkbox("plot_y0", L("Iniciar el eje Y en 0", "Start the Y axis at 0"), FALSE)
      )
    ),
    run = run_manova,
    conditions = list(
      measures = has_within,
      box_m = function(v) length(v$between) > 0 || !length(v$dv),
      levene = function(v) length(v$between) > 0 || !length(v$dv),
      levene_center = function(v) (length(v$between) > 0 || !length(v$dv)) && isTRUE(v$levene),
      levene_on = function(v) length(v$covariates) > 0 && isTRUE(v$levene),
      slopes = function(v) length(v$covariates) > 0,
      univariate_adjust = function(v) isTRUE(v$univariate),
      univariate_sph = function(v) isTRUE(v$univariate) && has_within(v),
      discriminant = function(v) length(v$between) > 0 || !length(v$dv),
      contrast_type = function(v) length(v$contrast_factors) > 0,
      ph_multivariate = function(v) length(v$posthoc_terms) > 0,
      ph_mv_adjust = function(v) length(v$posthoc_terms) > 0 && isTRUE(v$ph_multivariate),
      ph_tukey = function(v) length(v$posthoc_terms) > 0,
      ph_bonferroni = function(v) length(v$posthoc_terms) > 0,
      ph_holm = function(v) length(v$posthoc_terms) > 0,
      ph_scheffe = function(v) length(v$posthoc_terms) > 0,
      ph_bh = function(v) length(v$posthoc_terms) > 0,
      ph_by = function(v) length(v$posthoc_terms) > 0,
      ph_none = function(v) length(v$posthoc_terms) > 0,
      ph_games = function(v) length(v$posthoc_terms) > 0 && !has_within(v),
      ph_d = function(v) length(v$posthoc_terms) > 0,
      ph_ci = function(v) length(v$posthoc_terms) > 0,
      se_evaluate = function(v) length(v$se_factors) > 0,
      se_compare = function(v) length(v$se_factors) > 0,
      se_adjust = function(v) length(v$se_factors) > 0 && isTRUE(v$se_evaluate),
      se_compare_adjust = function(v) length(v$se_factors) > 0 && isTRUE(v$se_compare),
      es_ci = function(v) isTRUE(v$es_etap) || isTRUE(v$es_omegap),
      plot_x = function(v) isTRUE(v$plot_means),
      plot_lines = function(v) isTRUE(v$plot_means),
      plot_panels = function(v) isTRUE(v$plot_means),
      plot_error = function(v) isTRUE(v$plot_means),
      plot_individual = function(v) isTRUE(v$plot_means) && has_within(v),
      plot_ci_type = function(v) isTRUE(v$plot_means) && has_within(v) && !identical(v$plot_error, "none") && !length(v$covariates),
      plot_y0 = function(v) isTRUE(v$plot_means))
  )
}

# Ejecución --------------------------------------------------------------------------

run_manova <- function(data, options, ctx) {
  lang <- ctx$lang
  s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  err <- function(es, en) results(error_message(T(es, en)))
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  ci_title <- function(side) if (side == "ci") T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)) else
    T(sprintf("IC %s %% (%s)", lvl_txt, if (side == "low") "inf." else "sup."),
      sprintf("%s%% CI (%s)", lvl_txt, if (side == "low") "lower" else "upper"))

  # Diseño ---------------------------------------------------------------------
  cols <- options$dv
  between <- options$between
  covariates <- options$covariates
  within <- list()
  if (nzchar(trimws(options$within %||% ""))) {
    within <- tryCatch(parse_within(options$within, cols, T("Medida", "Measure")), comet_within_syntax = function(e) e)
    if (inherits(within, "error")) return(err(
      sprintf("No se entiende la definici\u00f3n del factor intra \u00ab%s\u00bb. Escribe, p. ej., tiempo(pre, post).", conditionMessage(within)),
      sprintf("Cannot read the within factor \u00ab%s\u00bb. Write, e.g., time(pre, post).", conditionMessage(within))))
    if (any(vapply(within, function(f) length(f$levels) < 2, TRUE)))
      return(err("Cada factor intra necesita al menos dos niveles.", "Each within factor needs at least two levels."))
    k <- prod(vapply(within, function(f) length(f$levels), 0))
    measures <- manova_measures(options$measures)
    if (!length(measures)) return(err(
      "Con factores intra-sujetos, escribe los nombres de las variables dependientes (separados por punto y coma).",
      "With within-subjects factors, write the names of the dependent variables (separated by semicolons)."))
    if (length(cols) != k * length(measures)) return(err(
      sprintf("Con %d VD y %d celdas intra hacen falta %d columnas, pero hay %d.", length(measures), k, k * length(measures), length(cols)),
      sprintf("With %d DVs and %d within cells, %d columns are needed, but there are %d.", length(measures), k, k * length(measures), length(cols))))
  } else {
    k <- 1
    measures <- cols
  }
  p <- length(measures)
  if (p < 2) return(err("El MANOVA necesita al menos dos variables dependientes.", "MANOVA needs at least two dependent variables."))
  wnames <- vapply(within, `[[`, "", "name")
  if (any(duplicated(c(between, wnames))))
    return(err("Los factores intra no pueden llamarse como un factor entre-sujetos.",
               "Within factors cannot share a name with a between-subjects factor."))
  if (!length(c(between, wnames, covariates)))
    return(err("Elige al menos un factor o una covariable.", "Choose at least one factor or covariate."))
  options <- match_factor_options(options, c(between, wnames), T("Medida", "Measure"))
  both <- intersect(cols, covariates)
  if (length(both)) return(err(
    paste0("Hay variables que est\u00e1n a la vez como dependientes y como covariables: ", paste(both, collapse = ", "), "."),
    paste0("Some variables are both dependent variables and covariates: ", paste(both, collapse = ", "), ".")))
  col_of <- lapply(seq_len(p), function(v) ((v - 1) * k + 1):(v * k))
  used <- c(cols, between, covariates)
  cc <- stats::complete.cases(data[used])
  d <- data[cc, , drop = FALSE]
  pre_notes <- character(0)
  if (any(!cc)) pre_notes <- T(
    sprintf("Se excluyen %d casos con valores perdidos en alguna variable del an\u00e1lisis.", sum(!cc)),
    sprintf("%d cases with missing values in any analyzed variable are excluded.", sum(!cc)))
  frame <- d[c(between, covariates)]
  for (b in between) {
    frame[[b]] <- droplevels(as.factor(frame[[b]]))
    if (nlevels(frame[[b]]) < 2) return(err(sprintf("El factor %s tiene menos de dos categor\u00edas con datos.", b),
                                            sprintf("Factor %s has fewer than two categories with data.", b)))
  }
  for (cv in covariates) frame[[cv]] <- frame[[cv]] - mean(frame[[cv]])
  if (!ncol(frame)) frame <- data.frame(.x = rep(0, nrow(d)))
  Y <- as.matrix(d[cols])
  type <- as.integer(options$ss_type)
  fit <- function(Yx) tryCatch(anova_model(Yx, frame, between, covariates, within),
                               comet_anova_rank = function(e) e, comet_anova_df = function(e) e)
  m <- fit(Y)
  if (inherits(m, "comet_anova_rank")) return(err(
    "Hay combinaciones de los factores sin casos (celdas vac\u00edas): el modelo no se puede estimar.",
    "Some factor combinations have no cases (empty cells): the model cannot be estimated."))
  if (inherits(m, "comet_anova_df") || m$df_e < p * max(1, k)) return(err(
    "No hay casos suficientes para estimar el modelo multivariado.", "Not enough cases to estimate the multivariate model."))
  # Las pruebas multivariadas invierten la matriz de error: una VD sin
  # variación (dentro de los grupos) o que es combinación lineal de otras la
  # hace singular.
  ev <- eigen(m$E, symmetric = TRUE, only.values = TRUE)$values
  if (!all(is.finite(ev)) || min(ev) <= max(ev) * 1e-10) return(err(
    "Alguna variable dependiente no var\u00eda dentro de los grupos o es combinaci\u00f3n lineal de otras: la matriz de error es singular y el MANOVA no se puede calcular.",
    "Some dependent variable does not vary within groups or is a linear combination of others: the error matrix is singular and the MANOVA cannot be computed."))
  # Modelo de cada VD (para los análisis de seguimiento).
  mv <- lapply(col_of, function(ix) fit(Y[, ix, drop = FALSE]))
  names(mv) <- measures
  n <- m$n
  is_rm <- length(within) > 0
  factors <- c(between, wnames)
  retitle <- function(items, v) lapply(items, function(it) {
    if (!is.null(it$title)) it$title <- paste0(it$title, " \u2014 ", v)
    it
  })

  items <- list()
  letters_f <- LETTERS[seq_along(factors)]
  code <- if (length(factors)) paste0(paste(letters_f, collapse = ""), "-",
                                      paste(c(if (length(between)) T("CA", "CR"), if (is_rm) T("MR", "RM")), collapse = "-")) else ""
  fdesc <- vapply(seq_along(factors), function(i) {
    f <- factors[i]
    nl <- if (f %in% between) nlevels(frame[[f]]) else length(within[[match(f, wnames)]]$levels)
    sprintf("%s = %s (%d %s, %s)", letters_f[i], f, nl, T("niveles", "levels"),
            if (f %in% between) T("entre-sujetos", "between-subjects") else T("intra-sujetos", "within-subjects"))
  }, "")
  dline <- paste0(T("Dise\u00f1o: ", "Design: "), if (length(covariates)) "MANCOVA" else "MANOVA",
                  if (is_rm) T(" doblemente multivariado", " (doubly multivariate)"), if (nzchar(code)) paste0(" ", code), ". ",
                  if (length(fdesc)) paste0(paste(fdesc, collapse = "; "), ". "),
                  T("Variables dependientes: ", "Dependent variables: "), paste(measures, collapse = ", "), ".",
                  if (length(covariates)) paste0(" ", T("Covariables: ", "Covariates: "), paste(covariates, collapse = ", "), "."),
                  " *N* = ", n, ".")
  items[[1]] <- note(paste(c(dline, pre_notes), collapse = " "))
  if (is_rm) {
    map <- cbind(data.frame(column = cols, dv = rep(measures, each = k), stringsAsFactors = FALSE),
                 m$cells[rep(seq_len(k), p), , drop = FALSE])
    items[[length(items) + 1]] <- result_table(map,
      c(list(res_col("column", T("Columna", "Column"), "text"), res_col("dv", T("VD", "DV"), "text")),
        lapply(names(m$cells), function(f) res_col(f, f, "text"))),
      title = T("Correspondencia de las columnas", "Column mapping"),
      notes = T("Comprueba que cada columna est\u00e1 asignada a su VD y a su nivel.", "Check that each column is assigned to its DV and level."))
  }

  # Descriptivos de cada VD ----------------------------------------------------------
  if (isTRUE(options$descriptives)) for (v in measures)
    items <- c(items, retitle(list(anova_means(d, frame, between, within, mv[[v]], level, ci_title, T)), v))

  # Supuestos ------------------------------------------------------------------------
  arows <- list()
  resid <- m$Y - m$X %*% m$B
  box_note <- NULL
  if (isTRUE(options$box_m) && length(between)) {
    cells <- interaction(frame[between], drop = TRUE)
    bm <- box_m(Y, cells)
    if (!is.na(bm$F)) arows[[length(arows) + 1]] <- assumption_row(
      T("Igualdad de las matrices de covarianzas (*F* de la *M* de Box)", "Equality of covariance matrices (Box's *M* *F*)"),
      T("Todas", "All"), bm$F, bm$p, df = paste0(format_number(bm$df1, 0, lang), "; ", fnum(bm$df2)))
    box_note <- if (is.na(bm$F)) T(
      "La *M* de Box no se calcula: hacen falta al menos dos grupos con m\u00e1s casos que variables dependientes.",
      "Box's *M* is not computed: at least two groups with more cases than dependent variables are needed.")
      else if (bm$dropped > 0) T(sprintf("*M* de Box sin %d grupos con no m\u00e1s casos que variables dependientes (matrices singulares).", bm$dropped),
                                 sprintf("Box's *M* without %d groups with no more cases than dependent variables (singular matrices).", bm$dropped))
  }
  if (isTRUE(options$levene) && length(between)) {
    cells <- interaction(frame[between], drop = TRUE)
    # Con covariables, sobre los residuos: el supuesto es la igualdad de las
    # varianzas de error (sin covariables, da lo mismo).
    lev_resid <- length(covariates) > 0 && !identical(options$levene_on, "dv")
    chk <- if (options$levene_center == "median")
      T("Homogeneidad de varianzas (*F* de Levene, centrada en la mediana)", "Equality of variances (Levene's *F*, median-centered)") else
      T("Homogeneidad de varianzas (*F* de Levene)", "Equality of variances (Levene's *F*)")
    for (i in seq_along(cols)) {
      l <- levene_test(if (lev_resid) resid[, i] else Y[, i], cells, options$levene_center)
      arows[[length(arows) + 1]] <- assumption_row(chk, cols[i], l$F, l$p,
        df = paste0(format_number(l$df1, 0, lang), "; ", format_number(l$df2, 0, lang)))
    }
  }
  if (isTRUE(options$mardia) && nrow(resid) > ncol(resid) + 1) {
    md <- tryCatch(mardia_test(resid), error = function(e) NULL)
    if (!is.null(md)) {
      arows[[length(arows) + 1]] <- assumption_row(T("Normalidad multivariante: asimetr\u00eda de Mardia (\u03c7\u00b2)", "Multivariate normality: Mardia's skewness (\u03c7\u00b2)"),
                                                   T("Residuos", "Residuals"), md$skew, md$p_skew, df = format_number(md$df, 0, lang))
      arows[[length(arows) + 1]] <- assumption_row(T("Normalidad multivariante: curtosis de Mardia (*z*)", "Multivariate normality: Mardia's kurtosis (*z*)"),
                                                   T("Residuos", "Residuals"), md$kurt, md$p_kurt)
    }
  }
  if (isTRUE(options$normality)) {
    chk <- T("Normalidad de los residuos (*W* de Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk *W*)")
    for (i in seq_along(cols)) { w <- shapiro_safe(resid[, i]); arows[[length(arows) + 1]] <- assumption_row(chk, cols[i], w[["W"]], w[["p"]]) }
  }
  tb <- manova_transforms(p, within)[[1]]$T
  E_b <- crossprod((m$Y - m$X %*% m$B) %*% tb)
  if (isTRUE(options$dv_corr)) {
    bs <- bartlett_sphericity(E_b, m$df_e)
    arows[[length(arows) + 1]] <- assumption_row(T("Correlaci\u00f3n entre las VD (\u03c7\u00b2 de esfericidad de Bartlett)",
                                                   "Correlation between DVs (Bartlett's sphericity \u03c7\u00b2)"),
                                                 T("Todas", "All"), bs$chisq, bs$p, df = format_number(bs$df, 0, lang))
  }
  slopes_skipped <- FALSE
  if (isTRUE(options$slopes) && length(covariates) && length(between)) {
    sl <- manova_slopes(frame, between, covariates, Y %*% tb)
    if (is.null(sl)) slopes_skipped <- TRUE
    for (r in seq_len(NROW(sl))) arows[[length(arows) + 1]] <- assumption_row(
      T("Homogeneidad de pendientes (*F* de la traza de Pillai)", "Homogeneity of slopes (Pillai's trace *F*)"), sl$effect[r], sl$F[r], sl$p[r],
      df = paste0(fnum(sl$df1[r]), "; ", fnum(sl$df2[r])))
  }
  if (length(arows)) {
    an <- c(if (isTRUE(options$box_m) && length(between)) T(
              "*M* de Box: con muestras grandes es muy sensible; suele valorarse con \u03b1 = .001 (Tabachnick y Fidell).",
              "Box's *M*: very sensitive with large samples; it is usually evaluated at \u03b1 = .001 (Tabachnick & Fidell)."),
            box_note,
            if (isTRUE(options$dv_corr)) T(
              "Esfericidad de Bartlett: un resultado significativo indica que las VD est\u00e1n correlacionadas (lo que justifica el MANOVA).",
              "Bartlett's sphericity: a significant result indicates that the DVs are correlated (which supports MANOVA)."),
            if (is_rm) T("Con medidas repetidas, la esfericidad de Bartlett usa la media de las celdas de cada VD.",
                         "With repeated measures, Bartlett's sphericity uses the mean of the cells of each DV."),
            if (isTRUE(slopes_skipped)) slopes_skip_note(T))
    items[[length(items) + 1]] <- assumption_table(arows, lang, notes = an)
  }

  # Contrastes multivariados -------------------------------------------------------------
  tests <- c(pillai = isTRUE(options$mv_pillai), wilks = isTRUE(options$mv_wilks),
             hotelling = isTRUE(options$mv_hotelling), roy = isTRUE(options$mv_roy))
  tests <- names(tests)[tests]
  if (!length(tests)) tests <- "pillai"
  tname <- c(pillai = T("Traza de Pillai", "Pillai's trace"), wilks = T("Lambda de Wilks", "Wilks' lambda"),
             hotelling = T("Traza de Hotelling-Lawley", "Hotelling-Lawley trace"), roy = T("Ra\u00edz mayor de Roy", "Roy's largest root"))
  tsym <- c(pillai = T("*V* de Pillai", "Pillai's *V*"), wilks = "\u039b", hotelling = "*U*", roy = "\u03b8")
  mt <- manova_table(m, p, type)
  mt <- mt[mt$test %in% tests, , drop = FALSE]
  mt <- mt[order(match(mt$effect, unique(mt$effect)), match(mt$test, tests)), , drop = FALSE]
  es_sel <- c(omega2p = isTRUE(options$es_omegap), eta2p = isTRUE(options$es_etap))
  es_sel <- names(es_sel)[es_sel]
  es_name <- c(eta2p = "\u03b7\u00b2~p~", omega2p = "\u03c9\u00b2~p~")
  es_cell <- function(e, F, df1, df2) {
    v <- manova_effect(F, df1, df2)[[e]]
    ci <- if (isTRUE(options$es_ci)) es_ci(v, df1, df2, level, F_obs = if (e == "omega2p") F) else c(NA, NA)
    format_est_ci(v, ci[1], ci[2], s$decimals, lang, leading_zero = FALSE)
  }
  tab <- data.frame(effect = mt$effect, test = unname(tname[mt$test]), value = mt$value, F = mt$F,
                    df1 = vapply(mt$df1, function(x) if (is.na(x)) "" else if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else fnum(x), ""),
                    df2 = vapply(mt$df2, function(x) if (is.na(x)) "" else if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else fnum(x), ""),
                    p = mt$p, stringsAsFactors = FALSE)
  for (e in es_sel) tab[[e]] <- lapply(seq_len(nrow(mt)), function(i) es_cell(e, mt$F[i], mt$df1[i], mt$df2[i]))
  tab$effect[c(FALSE, tab$effect[-1] == tab$effect[-nrow(tab)])] <- ""
  cols_mt <- c(list(res_col("effect", T("Efecto", "Effect"), "text"), res_col("test", T("Prueba", "Test"), "text"),
                    res_col("value", T("Valor", "Value"), nolead = mt$test == "wilks"), res_col("F", "*F*"), res_col("df1", T("*gl*~1~", "*df*~1~"), "text"),
                    res_col("df2", T("*gl*~2~", "*df*~2~"), "text"), res_col("p", "*p*", "p")),
               lapply(es_sel, function(e) res_col(e, es_name[[e]], "number")))
  ss_note <- T(sprintf("Sumas de cuadrados de tipo %s.", c("I", "II", "III")[type]), sprintf("Type %s sums of squares.", c("I", "II", "III")[type]))
  mv_notes <- c(ss_note,
    T("*F* aproximada (exacta cuando hay una sola funci\u00f3n); la de Roy es un l\u00edmite superior. Wilks, con la *F* de Rao.",
      "Approximate *F* (exact when there is a single function); Roy's is an upper bound. Wilks, with Rao's *F*."),
    if (length(covariates)) T("Covariables centradas en su media.", "Covariates centered at their mean."),
    if (length(es_sel)) T(paste0("Tama\u00f1os del efecto multivariados de cada prueba, a partir de su *F* (\u03b7\u00b2~p~ = *F* *gl*~1~ / (*F* *gl*~1~ + *gl*~2~))",
                                 if (isTRUE(options$es_ci)) sprintf(", con su IC %s %% por la *F* no centrada", lvl_txt), "."),
                          paste0("Multivariate effect sizes of each test, from its *F* (\u03b7\u00b2~p~ = *F* *df*~1~ / (*F* *df*~1~ + *df*~2~))",
                                 if (isTRUE(options$es_ci)) sprintf(", with their %s%% CI from the noncentral *F*", lvl_txt), ".")),
    if (is_rm) T("Efectos intra-sujetos: contrastes ortonormales de las celdas de cada VD (sin suponer esfericidad).",
                 "Within-subjects effects: orthonormal contrasts of the cells of each DV (sphericity is not assumed)."))
  items[[length(items) + 1]] <- result_table(tab, cols_mt, title = T("Contrastes multivariados", "Multivariate tests"), notes = mv_notes)

  # Informe: la primera prueba elegida y el primer tamaño del efecto.
  first <- mt[mt$test == tests[1], , drop = FALSE]
  report <- vapply(seq_len(nrow(first)), function(i) {
    r <- first[i, ]
    fd <- function(x) if (is.na(x)) "" else if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else fnum(x)
    txt <- paste0(r$effect, ": ", tsym[[tests[1]]], " = ", format_number(r$value, s$decimals, lang, leading_zero = tests[1] != "wilks"),
                  ", *F*(", fd(r$df1), list_sep(), fd(r$df2), ") = ", fnum(r$F), ", *p* ", p_text(r$p, s))
    if (length(es_sel)) {
      e <- es_sel[1]
      v <- manova_effect(r$F, r$df1, r$df2)[[e]]
      txt <- paste0(txt, ", ", es_name[[e]], " = ", format_number(v, s$decimals, lang, leading_zero = FALSE))
      if (isTRUE(options$es_ci)) {
        ci <- es_ci(v, r$df1, r$df2, level, F_obs = if (e == "omega2p") r$F)
        txt <- paste0(txt, T(paste0(", IC ", lvl_txt, " % "), paste0(", ", lvl_txt, "% CI ")),
                      format_ci(ci[1], ci[2], s$decimals, lang, leading_zero = FALSE))
      }
    }
    paste0(txt, ".")
  }, "")

  # ANOVA de seguimiento ----------------------------------------------------------------------
  if (isTRUE(options$univariate)) {
    rows <- list()
    for (v in measures) {
      st <- anova_tables(mv[[v]], type)
      est <- anova_effect_sizes(st, n, observed = covariates)
      for (stt in st) {
        eps <- if (stt$q > 1) switch(options$univariate_sph, gg = stt$sph$gg, hf = stt$sph$hf, none = 1) else 1
        for (i in seq_len(nrow(stt$rows))) {
          r <- stt$rows[i, ]
          j <- match(r$effect, est$effect)
          rows[[length(rows) + 1]] <- data.frame(dv = v, effect = r$effect, F = r$F, df1 = r$df * eps, df2 = stt$df_e * eps,
            p = stats::pf(r$F, r$df * eps, stt$df_e * eps, lower.tail = FALSE), eta2p = est$eta2p[j], omega2p = est$omega2p[j],
            df1u = r$df, df2u = stt$df_e, stringsAsFactors = FALSE)
        }
      }
    }
    ut <- do.call(rbind, rows)
    if (!is.null(ut) && nrow(ut)) {
      # Corrección entre las VD: para cada efecto, sus p de las distintas VD.
      ut$p_adj <- ut$p
      if (options$univariate_adjust != "none")
        for (eff in unique(ut$effect)) { ix <- ut$effect == eff; ut$p_adj[ix] <- stats::p.adjust(ut$p[ix], padj_method(options$univariate_adjust)) }
      fd <- function(x) vapply(x, function(y) if (abs(y - round(y)) < 1e-8) format_number(y, 0, lang) else fnum(y), "")
      out <- data.frame(dv = ut$dv, effect = ut$effect, F = ut$F, df1 = fd(ut$df1), df2 = fd(ut$df2), p = ut$p,
                        stringsAsFactors = FALSE)
      if (options$univariate_adjust != "none") out$p_adj <- ut$p_adj
      for (e in es_sel) out[[e]] <- lapply(seq_len(nrow(ut)), function(i) {
        ci <- if (isTRUE(options$es_ci)) es_ci(ut[[e]][i], ut$df1u[i], ut$df2u[i], level, F_obs = if (e == "omega2p") ut$F[i]) else c(NA, NA)
        format_est_ci(ut[[e]][i], ci[1], ci[2], s$decimals, lang, leading_zero = FALSE)
      })
      out$dv[c(FALSE, out$dv[-1] == out$dv[-nrow(out)])] <- ""
      adj_name <- c(bonferroni = "Bonferroni", holm = "Holm", bh = "BH", by = "BY")
      cols_u <- c(list(res_col("dv", T("VD", "DV"), "text"), res_col("effect", T("Efecto", "Effect"), "text"),
                       res_col("F", "*F*"), res_col("df1", T("*gl*~1~", "*df*~1~"), "text"),
                       res_col("df2", T("*gl*~2~", "*df*~2~"), "text"), res_col("p", "*p*", "p")),
                  if (options$univariate_adjust != "none") list(res_col("p_adj", paste0("*p*~", adj_name[[options$univariate_adjust]], "~"), "p")),
                  lapply(es_sel, function(e) res_col(e, es_name[[e]], "number")))
      items[[length(items) + 1]] <- result_table(out, cols_u, title = T("ANOVA de seguimiento de cada VD", "Follow-up ANOVA of each DV"),
        notes = c(ss_note,
                  if (options$univariate_adjust != "none") T(sprintf("*p* corregida por %s entre las %d VD de cada efecto.", adj_name[[options$univariate_adjust]], p),
                                                              sprintf("*p* corrected by %s across the %d DVs of each effect.", adj_name[[options$univariate_adjust]], p)),
                  if (is_rm && options$univariate_sph != "none") T(sprintf("Efectos intra con la correcci\u00f3n de %s.", c(gg = "Greenhouse-Geisser", hf = "Huynh-Feldt")[[options$univariate_sph]]),
                                                                   sprintf("Within effects with the %s correction.", c(gg = "Greenhouse-Geisser", hf = "Huynh-Feldt")[[options$univariate_sph]])),
                  if (length(es_sel)) T("Tama\u00f1os del efecto univariados, como en el ANOVA.", "Univariate effect sizes, as in ANOVA."),
                  T(paste("Cada ANOVA examina una VD por separado e ignora la correlaci\u00f3n entre ellas; la combinaci\u00f3n de VD",
                          "que separa los grupos la describe el an\u00e1lisis discriminante (Huberty y Morris, 1989)."),
                    paste("Each ANOVA examines one DV separately and ignores the correlation between them; the combination of DVs",
                          "that separates the groups is described by the discriminant analysis (Huberty & Morris, 1989)."))))
    }
  }

  # Análisis discriminante descriptivo --------------------------------------------------------
  if (isTRUE(options$discriminant) && length(between)) {
    s_b <- term_sscp(m, Y %*% tb, type)
    mains <- which(m$labels %in% paste0("`", between, "`") | m$labels %in% between)
    for (ti in mains) {
      f <- gsub("`", "", m$labels[ti])
      dd <- tryCatch(manova_discriminant(s_b$H[[ti + 1]], s_b$E, s_b$df[ti + 1], m$df_e), error = function(e) NULL)
      if (is.null(dd)) next
      nf <- length(dd$lambda)
      fn <- paste0(T("Funci\u00f3n ", "Function "), seq_len(nf))
      items[[length(items) + 1]] <- result_table(
        data.frame(fn = fn, eig = dd$lambda, pct = dd$pct, cum = cumsum(dd$pct), rc = dd$rc, stringsAsFactors = FALSE),
        list(res_col("fn", T("Funci\u00f3n", "Function"), "text"), res_col("eig", T("Autovalor", "Eigenvalue")),
             res_col("pct", T("% de varianza", "% of variance")), res_col("cum", T("% acumulado", "Cumulative %")),
             res_col("rc", T("Correlaci\u00f3n can\u00f3nica", "Canonical correlation"), "number_nolead")),
        title = paste0(T("Funciones discriminantes: ", "Discriminant functions: "), f))
      red <- dd$reduction
      items[[length(items) + 1]] <- result_table(
        data.frame(fn = paste0(red$from, if (nf > 1) paste0(T(" a ", " to "), nf) else ""), wilks = red$wilks, chisq = red$chisq,
                   df = red$df, p = red$p, stringsAsFactors = FALSE)[seq_len(nf), ],
        list(res_col("fn", T("Funciones", "Functions"), "text"), res_col("wilks", "\u039b", "number_nolead"),
             res_col("chisq", "\u03c7\u00b2"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
        title = paste0(T("Reducci\u00f3n de dimensiones: ", "Dimension reduction: "), f),
        notes = T("Lambda de Wilks de las funciones desde la indicada hasta la \u00faltima, con la \u03c7\u00b2 de Bartlett.",
                  "Wilks' lambda of the functions from the given one to the last, with Bartlett's \u03c7\u00b2."))
      coef <- data.frame(dv = measures, stringsAsFactors = FALSE)
      for (j in seq_len(nf)) { coef[[paste0("s", j)]] <- dd$std[, j]; coef[[paste0("r", j)]] <- dd$structure[, j] }
      cc_cols <- c(list(res_col("dv", T("VD", "DV"), "text")),
                   unlist(lapply(seq_len(nf), function(j) list(
                     res_col(paste0("s", j), paste0(T("Estandarizado ", "Standardized "), j)),
                     res_col(paste0("r", j), paste0(T("Estructura ", "Structure "), j), "number_nolead"))), recursive = FALSE))
      items[[length(items) + 1]] <- result_table(coef, cc_cols, title = paste0(T("Coeficientes discriminantes: ", "Discriminant coefficients: "), f),
        notes = T(paste("Estandarizados: con la covarianza intra-grupo combinada. Estructura: correlaciones intra-grupo entre cada VD y cada funci\u00f3n.",
                        if (is_rm) "Con medidas repetidas, sobre la media de las celdas de cada VD." else ""),
                  paste("Standardized: with the pooled within-group covariance. Structure: within-group correlations between each DV and each function.",
                        if (is_rm) "With repeated measures, on the mean of the cells of each DV." else "")))
      # Centroides: medias de las puntuaciones discriminantes en cada nivel.
      Z <- scale(Y %*% tb, scale = FALSE) %*% dd$raw
      lv <- levels(frame[[f]])
      cen <- data.frame(level = lv, stringsAsFactors = FALSE)
      for (j in seq_len(nf)) cen[[paste0("f", j)]] <- vapply(lv, function(l) mean(Z[frame[[f]] == l, j]), 0)
      items[[length(items) + 1]] <- result_table(cen, c(list(res_col("level", f, "text")),
        lapply(seq_len(nf), function(j) res_col(paste0("f", j), paste0(T("Funci\u00f3n ", "Function "), j)))),
        title = paste0(T("Centroides de los grupos: ", "Group centroids: "), f),
        notes = c(T("Medias de las puntuaciones discriminantes (centradas en la media total).", "Means of the discriminant scores (centered at the grand mean)."),
                  if (length(covariates)) T("Sin ajustar por las covariables.", "Not adjusted for the covariates.")))
    }
  }

  # Comparaciones múltiples --------------------------------------------------------------------
  if (length(options$contrast_factors)) for (v in measures)
    items <- c(items, retitle(anova_contrasts(options, mv[[v]], level, ci_title, T, lang), v))
  if (length(options$posthoc_terms) && isTRUE(options$ph_multivariate)) {
    rows <- list()
    adj <- options$ph_mv_adjust
    for (f in options$posthoc_terms) {
      g <- emm_grid(mv[[1]], f)
      lv <- g$combos[[f]]
      pr <- utils::combn(length(lv), 2)
      res <- lapply(seq_len(ncol(pr)), function(j) manova_pair(m, g, col_of, pr[1, j], pr[2, j]))
      pv <- vapply(res, `[[`, 0, "p")
      rows[[length(rows) + 1]] <- data.frame(factor = c(f, rep("", ncol(pr) - 1)),
        comparison = paste(lv[pr[1, ]], "\u2212", lv[pr[2, ]]), T2 = vapply(res, `[[`, 0, "T2"), F = vapply(res, `[[`, 0, "F"),
        df1 = res[[1]]$df1, df2 = res[[1]]$df2, p = pv, p_adj = if (adj == "none") pv else stats::p.adjust(pv, padj_method(adj)),
        stringsAsFactors = FALSE)
    }
    tab <- do.call(rbind, rows)
    adj_name <- c(bonferroni = "Bonferroni", holm = "Holm", bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
                  none = T("sin corregir", "uncorrected"))
    items[[length(items) + 1]] <- result_table(tab,
      c(list(res_col("factor", T("Factor", "Factor"), "text"), res_col("comparison", T("Comparaci\u00f3n", "Comparison"), "text"),
             res_col("T2", "*T*\u00b2"), res_col("F", "*F*"), res_col("df1", T("*gl*~1~", "*df*~1~"), "integer"),
             res_col("df2", T("*gl*~2~", "*df*~2~"), "integer"), res_col("p", "*p*", "p")),
        if (adj != "none") list(res_col("p_adj", paste0("*p*~", adj_name[[adj]], "~"), "p"))),
      title = T("Comparaciones post hoc multivariadas", "Multivariate post hoc comparisons"),
      notes = T(sprintf("*T*\u00b2 de Hotelling de la diferencia entre las medias marginales estimadas de las %d VD a la vez; *F* exacta. Correcci\u00f3n: %s, dentro de cada factor.",
                        p, adj_name[[adj]]),
                sprintf("Hotelling's *T*\u00b2 of the difference between the estimated marginal means of the %d DVs jointly; exact *F*. Correction: %s, within each factor.",
                        p, adj_name[[adj]])))
  }
  if (length(options$posthoc_terms)) {
    uopt <- options; uopt$ph_dunn <- FALSE; uopt$ph_conover <- FALSE
    for (v in measures)
      items <- c(items, retitle(anova_posthoc(uopt, mv[[v]], d, frame, between, covariates, within, Y[, col_of[[match(v, measures)]], drop = FALSE],
                                              level, ci_title, T, lang), v))
  }
  if (length(options$se_factors) >= 2) for (v in measures)
    items <- c(items, retitle(anova_simple_effects(options, mv[[v]], level, ci_title, T, lang), v))

  # Gráficos -------------------------------------------------------------------------------------
  for (v in measures) {
    r <- mv[[v]]$Y - mv[[v]]$X %*% mv[[v]]$B
    items <- c(items, retitle(anova_plots(options, mv[[v]], factors, level, r, T, lang), v))
  }

  if (length(report)) items[[length(items) + 1]] <- apa_report(report)
  do.call(results, items)
}
