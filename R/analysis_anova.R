# ANOVA ---------------------------------------------------------------------------------
#
# Un único análisis para diseños entre-sujetos, de medidas repetidas y mixtos,
# con covariables (ANCOVA). Los cálculos están en anova_engine.R.

anova_factor_names <- function(values, lang = "es") {
  wn <- if (length(values$dv) >= 2) {
    tryCatch(vapply(parse_within(values$within, values$dv, if (lang == "es") "Medida" else "Measure"),
                    `[[`, "", "name"), error = function(e) character(0))
  } else character(0)
  unique(c(values$between, wn))
}

analysis_anova <- function() {
  L <- function(es, en) list(es = es, en = en)
  factors <- function(values) anova_factor_names(values)
  between_factors <- function(values) values$between
  pick <- function(id, label, max = Inf, help = NULL, from = factors)
    opt_pick(id, label, of = c("between", "dv", "within"), choices = from, max = max, help = help)
  comet_analysis(
    id = "anova", menu = "anova", order = 1,
    title = L("ANOVA", "ANOVA"),
    keywords = kw(
      c("analisis de varianza", "ancova", "covariables", "medidas repetidas", "intra-sujetos", "entre-sujetos",
        "mixto", "factorial", "interaccion", "efectos simples", "contrastes de interaccion", "post hoc", "tukey",
        "bonferroni", "holm", "scheffe", "games-howell", "dunn", "conover", "welch", "brown-forsythe",
        "kruskal-wallis", "friedman", "esfericidad", "mauchly", "greenhouse-geisser", "huynh-feldt",
        "eta cuadrado", "omega cuadrado", "medias marginales", "contrastes polinomicos", "levene",
        "homogeneidad de pendientes"),
      c("analysis of variance", "ancova", "covariates", "repeated measures", "within-subjects", "between-subjects",
        "mixed", "factorial", "interaction", "simple effects", "interaction contrasts", "post hoc", "tukey",
        "bonferroni", "holm", "scheffe", "games-howell", "dunn", "conover", "welch", "brown-forsythe",
        "kruskal-wallis", "friedman", "sphericity", "mauchly", "greenhouse-geisser", "huynh-feldt",
        "eta squared", "omega squared", "estimated marginal means", "polynomial contrasts", "levene",
        "homogeneity of slopes")),
    options = list(
      opt_section("variables",
        opt_variables("dv", L("Variable dependiente", "Dependent variable"), measures = "continuous",
                      help = L(paste("Una variable si no hay medidas repetidas (CA). Con medidas repetidas (MR), una variable",
                                     "por cada nivel del factor intra (o por cada combinaci\u00f3n de niveles, si hay varios)."),
                               paste("One variable without repeated measures (CA). With repeated measures (MR), one variable",
                                     "per level of the within factor (or per combination of levels, if there are several)."))),
        opt_variables("between", L("Factores entre-sujetos", "Between-subjects factors"),
                      measures = c("nominal", "ordinal"), required = FALSE),
        opt_text("within", L("Factores intra-sujetos", "Within-subjects factors"),
                 placeholder = L("tiempo(pre, post, seguimiento)", "time(pre, post, follow-up)"),
                 help = L(paste("Escribe el nombre de cada factor y, entre par\u00e9ntesis, sus niveles separados por comas;",
                                "p. ej., tiempo(pre, post, seguimiento). Si hay dos factores o m\u00e1s, sep\u00e1ralos con punto y coma:",
                                "tiempo(pre, post); tarea(A, B). En ese caso, las medidas repetidas deben ir en este orden:",
                                "pre-A, pre-B, post-A, post-B. Si lo dejas vac\u00edo, se crea un factor con un nivel por medida."),
                          paste("Write the name of each factor and, in brackets, its levels separated by commas;",
                                "e.g., time(pre, post, follow-up). With two or more factors, separate them with semicolons:",
                                "time(pre, post); task(A, B). The repeated measures must then be in this order:",
                                "pre-A, pre-B, post-A, post-B. If left empty, one factor is created with one level per measure."))),
        opt_variables("covariates", L("Covariables", "Covariates"), measures = "continuous", required = FALSE)
      ),
      opt_section("initial",
        opt_choice("ss_type", L("Sumas de cuadrados", "Sums of squares"),
                   list(`3` = L("Tipo III", "Type III"), `2` = L("Tipo II", "Type II"), `1` = L("Tipo I", "Type I"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_checkbox("descriptives", L("Medias marginales estimadas y descriptivos", "Estimated marginal means and descriptives"), TRUE),
        opt_report()
      ),
      opt_section("assumptions",
        opt_group(L("Comprobaci\u00f3n", "Checks"),
          opt_checkbox("normality", L("Normalidad de los residuos (Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk)"), TRUE),
          opt_checkbox("levene", L("Homogeneidad de varianzas (Levene)", "Equality of variances (Levene)"), TRUE),
          opt_checkbox("sphericity", L("Esfericidad (Mauchly)", "Sphericity (Mauchly)"), TRUE),
          opt_checkbox("slopes", L("Homogeneidad de pendientes (ANCOVA)", "Homogeneity of slopes (ANCOVA)"), TRUE),
          opt_choice("levene_center", L("Centro de la prueba de Levene", "Levene's test center"),
                     list(median = L("Mediana (Brown-Forsythe)", "Median (Brown-Forsythe)"), mean = L("Media", "Mean"))),
          opt_choice("levene_on", L("Con covariables, prueba de Levene sobre", "With covariates, Levene's test on"),
                     list(residuals = L("Los residuos del modelo", "The model residuals"), dv = L("La variable dependiente", "The dependent variable")),
                     help = L(paste("El supuesto se refiere a la varianza de los errores: con covariables, la de los residuos.",
                                    "La de la variable dependiente mezcla esa varianza con la que explican las covariables."),
                              paste("The assumption concerns the error variance: with covariates, that of the residuals.",
                                    "That of the dependent variable mixes it with the variance explained by the covariates.")))
        ),
        opt_group(L("Correcci\u00f3n de esfericidad", "Sphericity correction"),
          opt_checkbox("sph_none", L("Ninguna", "None"), FALSE),
          opt_checkbox("sph_gg", L("Greenhouse-Geisser", "Greenhouse-Geisser"), TRUE),
          opt_checkbox("sph_hf", L("Huynh-Feldt", "Huynh-Feldt"), FALSE)
        ),
        opt_group(L("Alternativas", "Alternatives"),
          opt_checkbox("welch", L("*F* de Welch (A-CA)", "Welch's *F* (A-CR)"), TRUE),
          opt_checkbox("brown_forsythe", L("*F* de Brown-Forsythe (A-CA)", "Brown-Forsythe *F* (A-CR)"), FALSE),
          opt_checkbox("kruskal", L("Kruskal-Wallis (A-CA)", "Kruskal-Wallis (A-CR)"), FALSE),
          opt_checkbox("friedman", L("Friedman (A-MR)", "Friedman (A-RM)"), FALSE),
          asymptotic_option()
        )
      ),
      opt_section("effect",
        opt_checkbox("es_omegap", "\u03c9\u00b2~p~", TRUE),
        opt_checkbox("es_etap", "\u03b7\u00b2~p~", FALSE),
        opt_checkbox("es_etag", L("\u03b7\u00b2~G~ (generalizada; siempre con factores intra)", "\u03b7\u00b2~G~ (generalized; always with within factors)"), FALSE,
                     help = L(paste("Con factores intra-sujetos, \u03b7\u00b2~G~ se da siempre y es el del informe APA: \u03c9\u00b2~p~ y \u03b7\u00b2~p~",
                                    "dependen del dise\u00f1o y no se comparan con los de dise\u00f1os entre-sujetos (Olejnik y Algina, 2003; Bakeman, 2005)."),
                              paste("With within-subjects factors, \u03b7\u00b2~G~ is always given and is the one in the APA report: \u03c9\u00b2~p~ and",
                                    "\u03b7\u00b2~p~ depend on the design and are not comparable with those of between-subjects designs",
                                    "(Olejnik & Algina, 2003; Bakeman, 2005)."))),
        opt_checkbox("es_omega", "\u03c9\u00b2", FALSE),
        opt_checkbox("es_eta", "\u03b7\u00b2", FALSE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
      ),
      opt_section("custom", label = L("Comparaciones m\u00faltiples", "Multiple comparisons"),
        opt_group(L("Contrastes planificados", "Planned contrasts"),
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
          opt_checkbox("ph_tukey", "Tukey", TRUE),
          opt_checkbox("ph_bonferroni", "Bonferroni", FALSE),
          opt_checkbox("ph_holm", "Holm", FALSE),
          opt_checkbox("ph_scheffe", "Scheff\u00e9", FALSE),
          opt_checkbox("ph_bh", "Benjamini-Hochberg", FALSE),
          opt_checkbox("ph_by", "Benjamini-Yekutieli", FALSE),
          opt_checkbox("ph_none", L("Sin correcci\u00f3n", "No correction"), FALSE),
          opt_checkbox("ph_games", L("Games-Howell (A-CA)", "Games-Howell (A-CR)"), FALSE),
          opt_checkbox("ph_dunn", L("Dunn, no param\u00e9trica (A-CA)", "Dunn, non-parametric (A-CR)"), FALSE),
          opt_checkbox("ph_conover", L("Durbin-Conover, no param\u00e9trica (A-MR)", "Durbin-Conover, non-parametric (A-RM)"), FALSE),
          opt_checkbox("ph_d", L("*d* de Cohen", "Cohen's *d*"), TRUE),
          opt_checkbox("ph_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
        ),
        opt_group(L("Efectos simples", "Simple effects"),
          pick("se_factors", L("Factores de la interacci\u00f3n", "Interaction factors"), max = 3,
               help = L(paste("Dos o tres factores. Cada uno se eval\u00faa en cada nivel (o combinaci\u00f3n de niveles) de los dem\u00e1s;",
                              "con tres, la comparaci\u00f3n entre efectos simples usa los dos primeros en cada nivel del tercero."),
                        paste("Two or three factors. Each is evaluated at each level (or combination of levels) of the others;",
                              "with three, the comparison between simple effects uses the first two at each level of the third."))),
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
      do.call(opt_section, c(list("advanced"), permutation_options())),
      opt_section("plots",
        opt_checkbox("plot_means", L("Gr\u00e1fico de medias marginales", "Marginal means plot"), FALSE),
        opt_checkbox("plot_qq", L("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), FALSE),
        pick("plot_x", L("Eje horizontal", "Horizontal axis"), max = 1),
        pick("plot_lines", L("L\u00edneas separadas", "Separate lines"), max = 1),
        pick("plot_panels", L("Gr\u00e1ficos separados", "Separate plots"), max = 1),
        opt_choice("plot_error", L("Barras de error", "Error bars"),
                   list(ci = L("Intervalo de confianza", "Confidence interval"), se = L("Error t\u00edpico", "Standard error"),
                        none = L("Ninguna", "None"))),
        opt_choice("plot_ci_type", L("Barras de error con factores intra", "Error bars with within factors"),
                   list(within = L("Intra-sujetos (Cousineau-Morey)", "Within-subjects (Cousineau-Morey)"),
                        between = L("Del modelo (entre sujetos)", "From the model (between subjects)")),
                   help = L(paste("Las barras intra-sujetos eliminan las diferencias individuales, como el propio ANOVA de medidas",
                                  "repetidas, y permiten comparar visualmente las condiciones (Morey, 2008)."),
                            paste("Within-subject bars remove individual differences, as the repeated-measures ANOVA itself does,",
                                  "and allow conditions to be compared visually (Morey, 2008)."))),
        opt_checkbox("plot_individual", L("L\u00edneas individuales (factor intra en el eje horizontal)",
                                          "Individual lines (within factor on the horizontal axis)"), FALSE),
        opt_checkbox("plot_y0", L("Iniciar el eje Y en 0", "Start the Y axis at 0"), FALSE)
      )
    ),
    run = run_anova,
    conditions = list(
      # Con una sola VD el diseño es completamente aleatorizado (sin medidas repetidas).
      sphericity = function(v) length(v$dv) != 1,
      sph_none = function(v) length(v$dv) != 1,
      sph_gg = function(v) length(v$dv) != 1,
      sph_hf = function(v) length(v$dv) != 1,
      levene = function(v) length(v$between) > 0 || !length(v$dv),
      levene_center = function(v) (length(v$between) > 0 || !length(v$dv)) && isTRUE(v$levene),
      levene_on = function(v) length(v$covariates) > 0 && isTRUE(v$levene),
      slopes = function(v) length(v$covariates) > 0,
      welch = function(v) length(v$dv) <= 1 && length(v$between) <= 1 && !length(v$covariates),
      brown_forsythe = function(v) length(v$dv) <= 1 && length(v$between) <= 1 && !length(v$covariates),
      kruskal = function(v) length(v$dv) <= 1 && length(v$between) <= 1 && !length(v$covariates),
      friedman = function(v) length(v$dv) != 1 && !length(v$between) && !length(v$covariates),
      p_asymptotic = function(v) isTRUE(v$kruskal) || isTRUE(v$friedman) ||
        (length(v$posthoc_terms) > 0 && (isTRUE(v$ph_dunn) || isTRUE(v$ph_conover))),
      perm_n = function(v) isTRUE(v$kruskal) || isTRUE(v$friedman) ||
        (length(v$posthoc_terms) > 0 && (isTRUE(v$ph_dunn) || isTRUE(v$ph_conover))),
      perm_seed = function(v) isTRUE(v$kruskal) || isTRUE(v$friedman) ||
        (length(v$posthoc_terms) > 0 && (isTRUE(v$ph_dunn) || isTRUE(v$ph_conover))),
      p_method = function(v) isTRUE(v$kruskal) || isTRUE(v$friedman) ||
        (length(v$posthoc_terms) > 0 && (isTRUE(v$ph_dunn) || isTRUE(v$ph_conover))),
      mc_ci_level = function(v) isTRUE(v$kruskal) || isTRUE(v$friedman) ||
        (length(v$posthoc_terms) > 0 && (isTRUE(v$ph_dunn) || isTRUE(v$ph_conover))),
      contrast_type = function(v) length(v$contrast_factors) > 0,
      ph_tukey = function(v) length(v$posthoc_terms) > 0,
      ph_bonferroni = function(v) length(v$posthoc_terms) > 0,
      ph_holm = function(v) length(v$posthoc_terms) > 0,
      ph_scheffe = function(v) length(v$posthoc_terms) > 0,
      ph_bh = function(v) length(v$posthoc_terms) > 0,
      ph_by = function(v) length(v$posthoc_terms) > 0,
      ph_none = function(v) length(v$posthoc_terms) > 0,
      ph_games = function(v) length(v$posthoc_terms) > 0 && length(v$dv) <= 1,
      ph_dunn = function(v) length(v$posthoc_terms) > 0 && length(v$dv) <= 1,
      ph_conover = function(v) length(v$posthoc_terms) > 0 && length(v$dv) != 1,
      ph_d = function(v) length(v$posthoc_terms) > 0,
      ph_ci = function(v) length(v$posthoc_terms) > 0,
      se_evaluate = function(v) length(v$se_factors) > 0,
      se_compare = function(v) length(v$se_factors) > 0,
      se_adjust = function(v) length(v$se_factors) > 0 && isTRUE(v$se_evaluate),
      se_compare_adjust = function(v) length(v$se_factors) > 0 && isTRUE(v$se_compare),
      es_ci = function(v) any(vapply(c("es_omegap", "es_etap", "es_etag", "es_omega", "es_eta"), function(o) isTRUE(v[[o]]), TRUE)),
      plot_x = function(v) isTRUE(v$plot_means),
      plot_lines = function(v) isTRUE(v$plot_means),
      plot_panels = function(v) isTRUE(v$plot_means),
      plot_error = function(v) isTRUE(v$plot_means),
      plot_ci_type = function(v) isTRUE(v$plot_means) && length(v$dv) > 1 && !identical(v$plot_error, "none") && !length(v$covariates),
      plot_individual = function(v) isTRUE(v$plot_means) && length(v$dv) != 1,
      plot_y0 = function(v) isTRUE(v$plot_means))
  )
}

# Ejecución --------------------------------------------------------------------------

run_anova <- function(data, options, ctx) {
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

  # Diseño ------------------------------------------------------------------
  # Una sola caja de VD: una variable = ANOVA CA; varias = medidas repetidas.
  rm_vars <- if (length(options$dv) >= 2) options$dv else character(0)
  dv <- if (length(options$dv) == 1) options$dv else character(0)
  if (length(dv) && nzchar(trimws(if (is.null(options$within)) "" else options$within)))
    return(err("Con una sola variable dependiente no hay factores intra-sujetos: a\u00f1ade una variable por cada nivel.",
               "With a single dependent variable there are no within-subjects factors: add one variable per level."))
  between <- options$between
  covariates <- options$covariates
  within <- list()
  if (length(rm_vars)) {
    within <- tryCatch(parse_within(options$within, rm_vars, T("Medida", "Measure")), comet_within_syntax = function(e) e)
    if (inherits(within, "error")) return(err(
      sprintf("No se entiende la definici\u00f3n del factor intra \u00ab%s\u00bb. Escribe, p. ej., tiempo(pre, post).", conditionMessage(within)),
      sprintf("Cannot read the within factor \u00ab%s\u00bb. Write, e.g., time(pre, post).", conditionMessage(within))))
    ncell <- prod(vapply(within, function(f) length(f$levels), 0))
    if (ncell != length(rm_vars)) return(err(
      sprintf("Los factores intra definen %d celdas, pero hay %d medidas repetidas.", ncell, length(rm_vars)),
      sprintf("The within factors define %d cells, but there are %d repeated measures.", ncell, length(rm_vars))))
    if (any(vapply(within, function(f) length(f$levels) < 2, TRUE)))
      return(err("Cada factor intra necesita al menos dos niveles.", "Each within factor needs at least two levels."))
  }
  wnames <- vapply(within, `[[`, "", "name")
  if (any(duplicated(c(between, wnames))))
    return(err("Los factores intra no pueden llamarse como un factor entre-sujetos.",
               "Within factors cannot share a name with a between-subjects factor."))
  options <- match_factor_options(options, c(between, wnames), T("Medida", "Measure"))
  both <- intersect(c(rm_vars, dv), covariates)
  if (length(both)) return(err(
    paste0("Hay variables que est\u00e1n a la vez como dependientes y como covariables: ", paste(both, collapse = ", "), "."),
    paste0("Some variables are both dependent variables and covariates: ", paste(both, collapse = ", "), ".")))
  ycols <- if (length(rm_vars)) rm_vars else dv
  used <- c(ycols, between, covariates)
  cc <- stats::complete.cases(data[used])
  d <- data[cc, , drop = FALSE]
  pre_notes <- character(0)
  if (any(!cc)) pre_notes <- c(pre_notes, T(
    sprintf("Se excluyen %d casos con valores perdidos en alguna variable del an\u00e1lisis.", sum(!cc)),
    sprintf("%d cases with missing values in any analyzed variable are excluded.", sum(!cc))))
  # Con medidas repetidas, un modelo mixto aprovecha los casos incompletos.
  if (length(rm_vars) && any(!cc) && any(rowSums(!is.na(data[!cc, ycols, drop = FALSE])) > 0)) pre_notes <- c(pre_notes, T(
    "Un modelo mixto (men\u00fa Modelos mixtos, con los datos en formato largo) aprovecha tambi\u00e9n las medidas disponibles de esos casos.",
    "A mixed model (Mixed models menu, with the data in long format) also uses the available measures of those cases."))
  frame <- d[c(between, covariates)]
  for (b in between) {
    frame[[b]] <- droplevels(as.factor(frame[[b]]))
    if (nlevels(frame[[b]]) < 2) return(err(sprintf("El factor %s tiene menos de dos categor\u00edas con datos.", b),
                                            sprintf("Factor %s has fewer than two categories with data.", b)))
  }
  for (cv in covariates) frame[[cv]] <- frame[[cv]] - mean(frame[[cv]])
  if (!ncol(frame)) frame <- data.frame(.x = rep(0, nrow(d)))
  Y <- as.matrix(d[ycols])
  type <- as.integer(options$ss_type)
  flat <- covariates[vapply(covariates, function(v) stats::sd(frame[[v]]) %in% c(0, NA), TRUE)]
  if (length(flat)) return(err(sprintf("La covariable %s no var\u00eda.", flat[1]), sprintf("Covariate %s does not vary.", flat[1])))
  m <- tryCatch(anova_model(Y, frame, between, covariates, within),
                comet_anova_rank = function(e) e, comet_anova_df = function(e) e,
                error = function(e) structure(class = c("comet_anova_singular", "error", "condition"), list(message = conditionMessage(e), call = NULL)))
  if (inherits(m, "comet_anova_singular")) return(err(
    "El modelo no se puede estimar: hay covariables o factores redundantes, o variables con escalas muy distintas.",
    "The model cannot be estimated: there are redundant covariates or factors, or variables on very different scales."))
  if (inherits(m, "comet_anova_rank")) return(err(
    "Hay combinaciones de los factores sin casos (celdas vac\u00edas): el modelo no se puede estimar.",
    "Some factor combinations have no cases (empty cells): the model cannot be estimated."))
  if (inherits(m, "comet_anova_df")) return(err("No hay casos suficientes para estimar el modelo.",
                                                 "Not enough cases to estimate the model."))
  strata <- anova_tables(m, type)
  n <- m$n
  is_rm <- length(within) > 0
  factors <- c(between, wnames)

  items <- list()
  # Diseño: notación A-CA, AB-MR, AB-CA-MR...
  letters_f <- LETTERS[seq_along(factors)]
  code <- paste0(paste(letters_f, collapse = ""), "-",
                 paste(c(if (length(between)) T("CA", "CR"), if (is_rm) T("MR", "RM")), collapse = "-"))
  fdesc <- vapply(seq_along(factors), function(i) {
    f <- factors[i]
    nl <- if (f %in% between) nlevels(frame[[f]]) else length(within[[match(f, wnames)]]$levels)
    sprintf("%s = %s (%d %s, %s)", letters_f[i], f, nl, T("niveles", "levels"),
            if (f %in% between) T("entre-sujetos", "between-subjects") else T("intra-sujetos", "within-subjects"))
  }, "")
  dline <- paste0(T("Dise\u00f1o: ", "Design: "), if (length(covariates)) "ANCOVA " else "ANOVA ", code, ". ",
                  paste(fdesc, collapse = "; "), ".",
                  if (length(covariates)) paste0(" ", T("Covariables: ", "Covariates: "), paste(covariates, collapse = ", "), "."),
                  " *N* = ", n, ".")
  items[[1]] <- note(paste(c(dline, pre_notes), collapse = " "))
  if (is_rm) {
    corr_tab <- cbind(data.frame(column = rm_vars, stringsAsFactors = FALSE), m$cells)
    items[[length(items) + 1]] <- result_table(corr_tab,
      c(list(res_col("column", T("Medida (columna)", "Measure (column)"), "text")),
        lapply(names(m$cells), function(f) res_col(f, f, "text"))),
      title = T("Correspondencia de las medidas repetidas", "Repeated measures mapping"),
      notes = T("Comprueba que cada columna est\u00e1 asignada a su nivel.", "Check that each column is assigned to its level."))
  }

  # Descriptivos por celda -------------------------------------------------------
  if (isTRUE(options$descriptives)) items[[length(items) + 1]] <- anova_means(d, frame, between, within, m, level, ci_title, T)

  # Supuestos ---------------------------------------------------------------------
  arows <- list()
  resid <- m$Y - m$X %*% m$B
  if (isTRUE(options$normality)) {
    chk <- T("Normalidad de los residuos (*W* de Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk *W*)")
    if (is_rm) {
      for (i in seq_along(rm_vars)) { w <- shapiro_safe(resid[, i]); arows[[length(arows) + 1]] <- assumption_row(chk, rm_vars[i], w[["W"]], w[["p"]]) }
    } else { w <- shapiro_safe(resid[, 1]); arows[[length(arows) + 1]] <- assumption_row(chk, dv, w[["W"]], w[["p"]]) }
  }
  if (isTRUE(options$levene) && length(between)) {
    cells <- interaction(frame[between], drop = TRUE)
    # Con covariables, sobre los residuos: el supuesto es la igualdad de las
    # varianzas de error (sin covariables, da lo mismo).
    lev_resid <- length(covariates) > 0 && !identical(options$levene_on, "dv")
    chk <- if (options$levene_center == "median")
      T("Homogeneidad de varianzas (*F* de Levene, centrada en la mediana)", "Equality of variances (Levene's *F*, median-centered)") else
      T("Homogeneidad de varianzas (*F* de Levene)", "Equality of variances (Levene's *F*)")
    for (i in seq_along(ycols)) {
      l <- levene_test(if (lev_resid) resid[, i] else Y[, i], cells, options$levene_center)
      arows[[length(arows) + 1]] <- assumption_row(chk, ycols[i], l$F, l$p,
        df = paste0(format_number(l$df1, 0, lang), "; ", format_number(l$df2, 0, lang)))
    }
  }
  if (isTRUE(options$sphericity) && is_rm) {
    chk <- T("Esfericidad (*W* de Mauchly)", "Sphericity (Mauchly's *W*)")
    for (stt in strata[-1]) if (stt$q > 1) arows[[length(arows) + 1]] <- assumption_row(chk, stt$name, stt$sph$W, stt$sph$p,
      df = format_number(stt$sph$df, 0, lang))
  }
  slopes_skipped <- FALSE
  if (isTRUE(options$slopes) && length(covariates) && length(between)) {
    chk <- T("Homogeneidad de pendientes (*F*)", "Homogeneity of slopes (*F*)")
    sl <- anova_slopes(d, frame, between, covariates, Y)
    if (is.null(sl)) slopes_skipped <- TRUE
    for (r in seq_len(NROW(sl))) arows[[length(arows) + 1]] <- assumption_row(chk, sl$effect[r], sl$F[r], sl$p[r],
      df = paste0(format_number(sl$df[r], 0, lang), "; ", format_number(sl$df_e[r], 0, lang)))
  }
  if (length(arows)) {
    an <- NULL
    if (isTRUE(options$slopes) && length(covariates) && length(between)) an <- T(
      "Homogeneidad de pendientes: interacciones de cada covariable con los factores entre-sujetos, a\u00f1adidas al modelo.",
      "Homogeneity of slopes: interactions of each covariate with the between-subjects factors, added to the model.")
    if (is_rm && isTRUE(options$normality)) an <- c(an, T("Residuos de cada medida repetida.", "Residuals of each repeated measure."))
    if (isTRUE(slopes_skipped)) an <- c(an, slopes_skip_note(T))
    items[[length(items) + 1]] <- assumption_table(arows, lang, notes = an)
  }

  # Tamaños del efecto (en las propias tablas de efectos) ----------------------
  # Con factores intra, η²G siempre (y es el del informe).
  es_sel <- c(omega2p = isTRUE(options$es_omegap), eta2p = isTRUE(options$es_etap), eta2g = isTRUE(options$es_etag) || is_rm,
              omega2 = isTRUE(options$es_omega), eta2 = isTRUE(options$es_eta))
  es_sel <- names(es_sel)[es_sel]
  es_tab <- anova_effect_sizes(strata, n, observed = covariates)
  es_name <- c(eta2 = "\u03b7\u00b2", eta2p = "\u03b7\u00b2~p~", eta2g = "\u03b7\u00b2~G~", omega2 = "\u03c9\u00b2", omega2p = "\u03c9\u00b2~p~")
  es_interval <- function(e, i) {
    if (!isTRUE(options$es_ci)) return(c(NA, NA))
    om <- if (e == "omega2") list(mse = es_tab$mse[i], D = es_tab$D2[i]) else if (e == "omega2p") list(mse = es_tab$mse[i], D = es_tab$Dp[i])
    es_ci(es_tab[[e]][i], es_tab$df[i], es_tab$df_e[i], level, F_obs = if (startsWith(e, "omega")) es_tab$F[i], omega = om)
  }
  # Celda "valor [IC]" de un efecto, o NA si la fila no lleva tamaño del efecto.
  es_cell <- function(e, effect) {
    i <- match(effect, es_tab$effect)
    if (is.na(i)) return(NA)
    ci <- es_interval(e, i)
    format_est_ci(es_tab[[e]][i], ci[1], ci[2], s$decimals, lang, leading_zero = FALSE)
  }
  add_es <- function(tab, show) {
    for (e in es_sel) tab[[e]] <- lapply(seq_len(nrow(tab)), function(r) if (show[r]) es_cell(e, tab$effect[r]) else NA)
    tab
  }
  es_cols <- lapply(es_sel, function(e) res_col(e, es_name[[e]], "number"))
  es_notes <- if (length(es_sel)) c(
    if (isTRUE(options$es_ci)) T(sprintf("Tama\u00f1os del efecto con su IC %s %% entre corchetes, por la distribuci\u00f3n *F* no centrada (sin correcci\u00f3n de esfericidad).", lvl_txt),
                                sprintf("Effect sizes with their %s%% CI in brackets, from the noncentral *F* distribution (without sphericity correction).", lvl_txt)),
    if (isTRUE(options$es_ci) && any(grepl("omega", es_sel))) T(
      "IC de \u03c9\u00b2: l\u00edmites de la *F* no centrada convertidos con la misma f\u00f3rmula que la estimaci\u00f3n; \u03c9\u00b2 negativos se truncan en 0.",
      "\u03c9\u00b2 CIs: noncentral *F* limits converted with the same formula as the estimate; negative \u03c9\u00b2 are truncated at 0."),
    if ("eta2g" %in% es_sel) T(
      paste0("\u03b7\u00b2~G~ considera manipulados los factores", if (length(covariates)) " y medidas las covariables" else "", "."),
      paste0("\u03b7\u00b2~G~ treats factors as manipulated", if (length(covariates)) " and covariates as measured" else "", ".")))

  # Tablas ANOVA ------------------------------------------------------------------
  corr <- c(none = isTRUE(options$sph_none), gg = isTRUE(options$sph_gg), hf = isTRUE(options$sph_hf))
  corr <- names(corr)[corr]
  if (!length(corr)) corr <- "none"
  ss_note <- T(sprintf("Sumas de cuadrados de tipo %s.", c("I", "II", "III")[type]),
               sprintf("Type %s sums of squares.", c("I", "II", "III")[type]))
  cov_note <- if (length(covariates)) T("Covariables centradas en su media.", "Covariates centered at their mean.")
  report <- list()
  fmt_df <- function(x) if (is.na(x)) "" else if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else fnum(x)
  if (is_rm) {
    wrows <- list()
    corr_name <- c(none = T("Ninguna", "None"), gg = "Greenhouse-Geisser", hf = "Huynh-Feldt")
    for (stt in strata[-1]) {
      cors <- if (stt$q > 1) corr else "none"
      for (i in seq_len(nrow(stt$rows))) {
        r <- stt$rows[i, ]
        for (cr in cors) {
          eps <- switch(cr, none = 1, gg = stt$sph$gg, hf = stt$sph$hf)
          wrows[[length(wrows) + 1]] <- data.frame(effect = r$effect, corr = if (stt$q > 1) corr_name[[cr]] else "\u2014",
            ss = r$ss, df = fmt_df(r$df * eps), ms = r$ss / (r$df * eps), F = r$F,
            p = stats::pf(r$F, r$df * eps, stt$df_e * eps, lower.tail = FALSE), first = cr == cors[1], stringsAsFactors = FALSE)
        }
        rep_c <- if (stt$q > 1 && "gg" %in% cors) "gg" else cors[1]
        eps <- switch(rep_c, none = 1, gg = stt$sph$gg, hf = stt$sph$hf)
        report[[r$effect]] <- anova_sentence(r$effect, r$F, r$df * eps, stt$df_e * eps,
                                             stats::pf(r$F, r$df * eps, stt$df_e * eps, lower.tail = FALSE), s)
      }
      for (cr in cors) {
        eps <- switch(cr, none = 1, gg = stt$sph$gg, hf = stt$sph$hf)
        wrows[[length(wrows) + 1]] <- data.frame(effect = paste0(T("Residuos (", "Residuals ("), stt$name, ")"),
          corr = if (stt$q > 1) corr_name[[cr]] else "\u2014", ss = stt$ss_e, df = fmt_df(stt$df_e * eps),
          ms = stt$ss_e / (stt$df_e * eps), F = NA, p = NA, first = FALSE, stringsAsFactors = FALSE)
      }
    }
    wt <- add_es(do.call(rbind, wrows), do.call(rbind, wrows)$first)
    # Repeticiones del nombre del efecto en las filas de corrección.
    wt$effect[c(FALSE, wt$effect[-1] == wt$effect[-nrow(wt)])] <- ""
    cols <- list(res_col("effect", T("Efecto", "Effect"), "text"))
    if (any(wt$corr != "\u2014")) cols <- c(cols, list(res_col("corr", T("Correcci\u00f3n", "Correction"), "text")))
    cols <- c(cols, list(res_col("ss", T("*SC*", "*SS*")), res_col("df", T("*gl*", "*df*"), "text"),
                         res_col("ms", T("*MC*", "*MS*")), res_col("F", "*F*"), res_col("p", "*p*", "p")), es_cols)
    sph_note <- if (any(c("gg", "hf") %in% corr) && any(vapply(strata[-1], `[[`, 0, "q") > 1)) T("Correcci\u00f3n de Huynh-Feldt con la f\u00f3rmula de Lecoutre (como R y car); \u00e9psilon m\u00e1ximo, 1.",
                                                   "Huynh-Feldt correction with Lecoutre's formula (as in R and car); maximum epsilon, 1.")
    attr(wt, "values") <- es_tab
    items[[length(items) + 1]] <- result_table(wt, cols, title = T("Efectos intra-sujetos", "Within-subjects effects"),
                                               notes = c(ss_note, cov_note, sph_note, es_notes))
  }
  bt <- strata[[1]]$rows
  if (nrow(bt) || !is_rm) {
    tab <- rbind(data.frame(effect = bt$effect, ss = bt$ss, df = bt$df, ms = bt$ms, F = bt$F, p = bt$p),
                 data.frame(effect = T("Residuos", "Residuals"), ss = strata[[1]]$ss_e, df = strata[[1]]$df_e,
                            ms = strata[[1]]$ms_e, F = NA, p = NA))
    tab <- add_es(tab, c(rep(TRUE, nrow(bt)), FALSE))
    for (i in seq_len(nrow(bt))) report[[bt$effect[i]]] <- anova_sentence(bt$effect[i], bt$F[i], bt$df[i], strata[[1]]$df_e, bt$p[i], s)
    cols <- c(list(res_col("effect", T("Efecto", "Effect"), "text"), res_col("ss", T("*SC*", "*SS*")),
                   res_col("df", T("*gl*", "*df*"), "integer"), res_col("ms", T("*MC*", "*MS*")),
                   res_col("F", "*F*"), res_col("p", "*p*", "p")), es_cols)
    title <- if (is_rm) T("Efectos entre-sujetos", "Between-subjects effects") else if (length(covariates)) "ANCOVA" else "ANOVA"
    attr(tab, "values") <- es_tab
    items[[length(items) + 1]] <- result_table(tab, cols, title = title,
                                               notes = c(ss_note, if (!is_rm) cov_note, es_notes))
  }
  # Informe: el primer tamaño del efecto elegido.
  if (length(es_sel)) {
    first <- if (is_rm) "eta2g" else es_sel[1]
    report <- vapply(names(report), function(eff) {
      i <- match(eff, es_tab$effect)
      v <- es_tab[[first]][i]
      if (is.na(v)) return(report[[eff]])
      ci <- if (isTRUE(options$es_ci)) es_interval(first, i) else NULL
      paste0(sub("\\.$", "", report[[eff]]), ", ", es_name[[first]], " = ", format_number(v, s$decimals, lang, leading_zero = FALSE),
             if (!is.null(ci)) paste0(T(paste0(", IC ", lvl_txt, " % "), paste0(", ", lvl_txt, "% CI ")),
                                      format_ci(ci[1], ci[2], s$decimals, lang, leading_zero = FALSE)), ".")
    }, "")
  }
  if (length(report)) items[[length(items) + 1]] <- apa_report(unname(unlist(report)))

  # Alternativas -------------------------------------------------------------------
  items <- c(items, anova_alternatives(options, d, frame, between, covariates, within, Y, T, lang))

  # Comparaciones múltiples: contrastes planificados ------------------------------
  items <- c(items, anova_contrasts(options, m, level, ci_title, T, lang))

  # Post hoc ------------------------------------------------------------------------------
  items <- c(items, anova_posthoc(options, m, d, frame, between, covariates, within, Y, level, ci_title, T, lang))

  # Efectos simples ---------------------------------------------------------------------
  items <- c(items, anova_simple_effects(options, m, level, ci_title, T, lang))

  # Gráficos -------------------------------------------------------------------------------
  items <- c(items, anova_plots(options, m, factors, level, resid, T, lang))

  do.call(results, items)
}

# Contrastes planificados sobre las medias marginales estimadas.
anova_contrasts <- function(options, m, level, ci_title, T, lang) {
  if (length(options$contrast_factors)) {
    rows <- list()
    for (f in options$contrast_factors) {
      g <- emm_grid(m, f)
      e <- emm_estimates(m, g)
      cw <- contrast_weights(options$contrast_type, g$combos[[f]], lang)
      r <- emm_contrast(e, cw$C)
      q <- stats::qt((1 + level) / 2, e$df)
      rows[[length(rows) + 1]] <- data.frame(factor = c(f, rep("", nrow(r) - 1)), contrast = cw$label, est = r$est,
        se = r$se, t = r$t, df = r$df, p = r$p, low = r$est - q * r$se, high = r$est + q * r$se, stringsAsFactors = FALSE)
    }
    tab <- do.call(rbind, rows)
    cols <- list(res_col("factor", T("Factor", "Factor"), "text"), res_col("contrast", T("Contraste", "Contrast"), "text"),
                 res_col("est", T("Estimaci\u00f3n", "Estimate")), res_col("se", T("*ET*", "*SE*")), res_col("ci", ci_title("ci"), "ci"),
                 res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"))
    return(list(result_table(tab, cols, title = T("Contrastes planificados", "Planned contrasts"),
      notes = c(if (options$contrast_type == "polynomial") T("Coeficientes polin\u00f3micos ortonormales.", "Orthonormal polynomial coefficients."),
                T("Sobre las medias marginales estimadas; *p* sin corregir.", "On estimated marginal means; uncorrected *p*.")))))
  }
  list()
}

anova_sentence <- function(effect, F, df1, df2, p, s) {
  lang <- s$lang
  fd <- function(x) if (is.na(x)) "" else if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else format_number(x, s$decimals, lang)
  paste0(effect, ": *F*(", fd(df1), list_sep(), fd(df2), ") = ", format_number(F, s$decimals, lang), ", *p* ", p_text(p, s), ".")
}

slopes_skip_note <- function(T) T(
  "No se ha podido contrastar la homogeneidad de pendientes: hay demasiadas combinaciones de niveles para los casos disponibles.",
  "Homogeneity of slopes could not be tested: there are too many combinations of levels for the available cases.")

# Pendientes homogéneas: interacciones covariable x factores, tipo III.
anova_slopes <- function(d, frame, between, covariates, Y) {
  bq <- function(x) paste0("`", x, "`")
  rhs <- c(bq(covariates), paste(bq(between), collapse = " * "),
           vapply(covariates, function(cv) paste0(bq(cv), ":(", paste(bq(between), collapse = " * "), ")"), ""))
  tt <- stats::terms(stats::as.formula(paste("~", paste(rhs, collapse = " + "))))
  X <- stats::model.matrix(tt, frame, contrasts.arg = stats::setNames(rep(list("contr.sum"), length(between)), between))
  y <- Y %*% rep(1 / sqrt(ncol(Y)), ncol(Y))
  # Con muchas combinaciones de niveles y pocos casos, el modelo con las
  # interacciones no se puede estimar: la prueba se omite (con nota).
  XtXi <- if (qr(X)$rank < ncol(X) || nrow(X) <= ncol(X)) NULL else tryCatch(xtx_inv(X), error = function(e) NULL)
  if (is.null(XtXi)) return(NULL)
  m <- list(X = X, assign = attr(X, "assign"), labels = attr(tt, "term.labels"), factors = attr(tt, "factors"), XtXi = XtXi)
  sc <- term_sscp(m, y, 3)
  df_e <- nrow(X) - ncol(X)
  ms_e <- sc$E[1, 1] / df_e
  # Interacciones con alguna covariable (por la matriz de términos, no por el nombre).
  is_cov <- gsub("`", "", rownames(m$factors), fixed = TRUE) %in% covariates
  idx <- which(colSums(m$factors > 0) > 1 & colSums(m$factors[is_cov, , drop = FALSE] > 0) > 0)
  data.frame(effect = gsub("`", "", gsub(":", " \u00d7 ", m$labels[idx], fixed = TRUE)),
             F = vapply(idx, function(i) sc$H[[i + 1]][1, 1] / sc$df[i + 1] / ms_e, 0),
             df = sc$df[idx + 1], df_e = df_e,
             p = vapply(idx, function(i) stats::pf(sc$H[[i + 1]][1, 1] / sc$df[i + 1] / ms_e, sc$df[i + 1], df_e, lower.tail = FALSE), 0))
}

# Orden de las combinaciones: el primer factor cambia más despacio.
order_combos <- function(combos, m) {
  if (!nrow(combos) || !ncol(combos)) return(combos)
  lv <- function(f) if (f %in% m$between) levels(m$frame[[f]]) else m$within[[match(f, vapply(m$within, `[[`, "", "name"))]]$levels
  o <- do.call(order, lapply(names(combos), function(f) match(combos[[f]], lv(f))))
  out <- combos[o, , drop = FALSE]
  attr(out, "order") <- o
  out
}

# Medias marginales estimadas de cada factor y de sus interacciones (hasta las
# celdas), en una tabla. En las celdas, además, n y DT observadas.
anova_means <- function(d, frame, between, within, m, level, ci_title, T) {
  wnames <- vapply(within, `[[`, "", "name")
  factors <- c(between, wnames)
  terms <- if (length(factors)) all_subsets(length(factors)) else list(integer(0))
  cov <- length(m$covariates) > 0
  q <- stats::qt((1 + level) / 2, m$df_e)
  blocks <- lapply(terms, function(tm) {
    fs <- factors[tm]
    g <- emm_grid(m, fs)
    e <- emm_estimates(m, g)
    oc <- order_combos(g$combos, m)
    o <- if (is.null(attr(oc, "order"))) seq_len(max(1, nrow(g$combos))) else attr(oc, "order")
    se <- sqrt(diag(e$V))
    cells <- length(fs) == length(factors)
    tab <- data.frame(term = c(paste(fs, collapse = " \u00d7 "), rep("", length(o) - 1)), stringsAsFactors = FALSE)
    for (f in factors) tab[[f]] <- if (f %in% fs) g$combos[[f]][o] else ""
    obs <- lapply(o, function(i) {
      idx <- rep(TRUE, nrow(d))
      for (b in intersect(fs, between)) idx <- idx & as.character(frame[[b]]) == g$combos[[b]][i]
      if (!cells) return(c(n = sum(idx), mean = NA, sd = NA))
      col <- 1
      if (length(within)) {
        cl <- rep(TRUE, nrow(m$cells))
        for (f in wnames) cl <- cl & m$cells[[f]] == g$combos[[f]][i]
        col <- which(cl)
      }
      x <- m$Y[idx, col]
      c(n = length(x), mean = mean(x), sd = stats::sd(x))
    })
    obs <- do.call(rbind, obs)
    cbind(tab, data.frame(n = obs[, "n"], obs_mean = obs[, "mean"], sd = obs[, "sd"], emm = e$est[o], se = se[o],
                          low = e$est[o] - q * se[o], high = e$est[o] + q * se[o]))
  })
  tab <- do.call(rbind, blocks)
  for (f in factors) tab[[f]][tab[[f]] == ""] <- NA
  cols <- c(if (length(factors) > 1) list(res_col("term", T("Efecto", "Effect"), "text")),
            lapply(factors, function(f) res_col(f, f, "text")),
            list(res_col("n", "*n*", "integer"), res_col("emm", "*M*")),
            if (cov) list(res_col("obs_mean", T("*M* observada", "Observed *M*"))),
            list(res_col("sd", T("*DT*", "*SD*")), res_col("se", T("*ET*", "*SE*")), res_col("ci", ci_title("ci"), "ci")))
  notes <- c(T("*M*: media marginal estimada, con su *ET* e IC del modelo; se promedia sobre los niveles de los dem\u00e1s factores con pesos iguales. *DT* observada en cada celda.",
               "*M*: estimated marginal mean, with its model-based *SE* and CI; averaged over the levels of the other factors with equal weights. Observed *SD* in each cell."),
             if (cov) T("*M* con las covariables en su media; *M* observada, sin ajustar.",
                        "*M* with covariates at their mean; observed *M*, unadjusted."),
             if (!cov) T("Sin covariables, la *M* de cada celda coincide con la media observada.",
                         "Without covariates, each cell's *M* equals the observed mean."))
  result_table(tab, cols, title = T("Medias marginales estimadas y descriptivos", "Estimated marginal means and descriptives"),
               notes = notes)
}

anova_alternatives <- function(options, d, frame, between, covariates, within, Y, T, lang) {
  rows <- list(); notes <- character(0)
  one_between <- length(between) == 1 && !length(covariates) && !length(within)
  one_within <- length(within) == 1 && !length(between) && !length(covariates)
  needs <- function(ok, what) {
    if (!ok) notes <<- c(notes, T(sprintf("%s solo se calcula en el dise\u00f1o %s, sin covariables.", what[1], what[2]),
                                  sprintf("%s is only computed in the %s design, without covariates.", what[1], what[2])))
    ok
  }
  y <- Y[, 1]
  pc <- perm_control(options)
  asym <- isTRUE(options$p_asymptotic)
  mc_used <- FALSE; methods_used <- character(0); fallback <- FALSE
  row <- function(test, stat, df, p, es = NA, es_name = "", p_asym = NA, p_ci = c(NA, NA))
    data.frame(test = test, stat = stat, df = df, p = p, p_asym = p_asym, p_low = p_ci[1], p_high = p_ci[2],
               es = es, es_name = es_name, stringsAsFactors = FALSE)
  # Welch y Brown-Forsythe ponderan por la varianza de cada grupo: necesitan
  # al menos dos casos y variación en cada grupo.
  var_ok <- TRUE
  if (one_between && (isTRUE(options$welch) || isTRUE(options$brown_forsythe))) {
    gs <- split(y, droplevels(as.factor(frame[[between]])))
    var_ok <- all(lengths(gs) >= 2) && all(vapply(gs, function(g) stats::var(g) > 0, TRUE))
    if (!var_ok) notes <- c(notes, T(
      "Las *F* de Welch y de Brown-Forsythe no se calculan: necesitan al menos dos casos y variaci\u00f3n en cada grupo.",
      "Welch's and Brown-Forsythe's *F* are not computed: they need at least two cases and some variation in each group."))
  }
  # La F de Welch está activada por defecto: fuera del diseño A-CA se omite sin nota.
  if (isTRUE(options$welch) && one_between && var_ok) {
    w <- stats::oneway.test(y ~ frame[[between]], var.equal = FALSE)
    rows[[length(rows) + 1]] <- row(T("*F* de Welch", "Welch's *F*"), unname(w$statistic),
      paste0(format_number(w$parameter[1], 0, lang), "; ", format_number(w$parameter[2], 2, lang)), w$p.value)
  }
  if (isTRUE(options$brown_forsythe) && needs(one_between, c(T("La *F* de Brown-Forsythe", "The Brown-Forsythe *F*"), T("A-CA", "A-CR"))) && var_ok) {
    b <- brown_forsythe_f(y, frame[[between]])
    rows[[length(rows) + 1]] <- row(T("*F* de Brown-Forsythe", "Brown-Forsythe *F*"), b$F,
      paste0(format_number(b$df1, 0, lang), "; ", format_number(b$df2, 2, lang)), b$p)
  }
  if (isTRUE(options$kruskal) && needs(one_between, c("Kruskal-Wallis", T("A-CA", "A-CR")))) {
    k <- stats::kruskal.test(y, frame[[between]])
    kp <- kruskal_perm(y, frame[[between]], pc)
    mc_used <- TRUE; methods_used <- c(methods_used, kp$method); fallback <- fallback || kp$fallback
    N <- length(y)
    rows[[length(rows) + 1]] <- row("Kruskal-Wallis (*H*)", unname(k$statistic), format_number(k$parameter, 0, lang),
      kp$p, unname(k$statistic) / ((N^2 - 1) / (N + 1)), "\u03b5\u00b2", k$p.value, kp$p_ci)
  }
  if (isTRUE(options$friedman) && needs(one_within, c("Friedman", T("A-MR", "A-RM")))) {
    f <- stats::friedman.test(Y)
    fp <- friedman_perm(Y, pc)
    mc_used <- TRUE; methods_used <- c(methods_used, fp$method); fallback <- fallback || fp$fallback
    rows[[length(rows) + 1]] <- row("Friedman (\u03c7\u00b2)", unname(f$statistic), format_number(f$parameter, 0, lang),
      fp$p, unname(f$statistic) / (nrow(Y) * (ncol(Y) - 1)), T("*W* de Kendall", "Kendall's *W*"), f$p.value, fp$p_ci)
  }
  out <- list()
  if (length(rows)) {
    tab <- do.call(rbind, rows)
    tab$p_ci <- Map(c, tab$p_low, tab$p_high)
    cols <- list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", T("Estad\u00edstico", "Statistic")),
                 res_col("df", T("*gl*", "*df*"), "text"), res_col("p", "*p*", "p"))
    lvt <- format_number(pc$ci * 100, if ((pc$ci * 100) %% 1 == 0) 0 else 1, lang)
    if ("montecarlo" %in% methods_used) cols <- c(cols, list(res_col("p_ci", T(paste0("IC ", lvt, " % de *p*"), paste0(lvt, "% CI of *p*")), "ci")))
    if (mc_used && asym) cols <- c(cols, list(res_col("p_asym", T("*p* asint\u00f3tico", "Asymptotic *p*"), "p")))
    if (any(!is.na(tab$es))) cols <- c(cols, list(res_col("es_name", T("Tama\u00f1o del efecto", "Effect size"), "text"),
                                                  res_col("es", T("Valor", "Value"), "number_nolead")))
    tnotes <- c(if (mc_used) exact_note(T, pc, unique(methods_used), fallback = fallback),
      if (mc_used && one_within) T("Permutaciones de los rangos dentro de cada sujeto.", "Ranks permuted within each subject."),
      if (mc_used && asym) T("*p* asint\u00f3tico: distribuci\u00f3n \u03c7\u00b2.", "Asymptotic *p*: \u03c7\u00b2 distribution."),
      if (any(!is.na(tab$es))) T("\u03b5\u00b2 = *H* / ((*n*\u00b2 \u2212 1) / (*n* + 1)); *W* de Kendall = \u03c7\u00b2 / (*n*(*k* \u2212 1)).",
                                 "\u03b5\u00b2 = *H* / ((*n*\u00b2 \u2212 1) / (*n* + 1)); Kendall's *W* = \u03c7\u00b2 / (*n*(*k* \u2212 1))."))
    out[[1]] <- result_table(tab, cols, title = T("Pruebas alternativas", "Alternative tests"), notes = tnotes)
  }
  if (length(notes)) out[[length(out) + 1]] <- note(paste(notes, collapse = " "))
  out
}

anova_posthoc <- function(options, m, d, frame, between, covariates, within, Y, level, ci_title, T, lang) {
  terms <- options$posthoc_terms
  if (!length(terms)) return(list())
  out <- list()
  methods <- c(tukey = isTRUE(options$ph_tukey), bonferroni = isTRUE(options$ph_bonferroni), holm = isTRUE(options$ph_holm),
               scheffe = isTRUE(options$ph_scheffe), bh = isTRUE(options$ph_bh), by = isTRUE(options$ph_by),
               none = isTRUE(options$ph_none))
  methods <- names(methods)[methods]
  mname <- vapply(c("tukey", "bonferroni", "holm", "scheffe", "bh", "by", "none"), adjust_name, "", lang = lang)
  mname[c("bh", "by")] <- c("BH", "BY")
  sigma <- sqrt(mean(diag(m$E / m$df_e)))
  if (length(methods)) {
    rows <- list()
    for (f in terms) {
      g <- emm_grid(m, f)
      e <- emm_estimates(m, g)
      lv <- g$combos[[f]]
      pw <- pairwise_matrix(lv)
      r <- emm_contrast(e, pw$C)
      crit <- adjust_crit(level, e$df, length(lv), nrow(pw$C), methods[1])
      row <- data.frame(factor = c(f, rep("", nrow(r) - 1)), comparison = pw$label, est = r$est, se = r$se, t = r$t,
                        df = r$df, low = r$est - crit * r$se, high = r$est + crit * r$se, d = r$est / sigma,
                        stringsAsFactors = FALSE)
      for (mt in methods) row[[paste0("p_", mt)]] <- adjust_p(r$t, r$df, r$p, length(lv), mt)
      rows[[length(rows) + 1]] <- row
    }
    tab <- do.call(rbind, rows)
    cols <- list(res_col("factor", T("Factor", "Factor"), "text"), res_col("comparison", T("Comparaci\u00f3n", "Comparison"), "text"),
                 res_col("est", T("Diferencia", "Difference")), res_col("se", T("*ET*", "*SE*")))
    if (isTRUE(options$ph_ci)) cols <- c(cols, list(res_col("ci", ci_title("ci"), "ci")))
    cols <- c(cols, list(res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer")))
    if (isTRUE(options$ph_d)) cols <- c(cols, list(res_col("d", "*d*")))
    cols <- c(cols, lapply(methods, function(mt) res_col(paste0("p_", mt), paste0("*p*~", mname[[mt]], "~"), "p")))
    notes <- c(T("Diferencias entre medias marginales estimadas.", "Differences between estimated marginal means."),
               if (isTRUE(options$ph_ci)) {
                 if (fdr_method(methods[1]) || methods[1] == "none") T("IC sin ajustar.", "Unadjusted CIs.") else
                   T(sprintf("IC ajustados por %s.", mname[[methods[1]]]), sprintf("CIs adjusted by %s.", mname[[methods[1]]]))
               },
               if (any(fdr_method(methods))) T(
                 "BH = Benjamini-Hochberg y BY = Benjamini-Yekutieli: controlan la tasa de falsos descubrimientos (BY, con cualquier dependencia).",
                 "BH = Benjamini-Hochberg and BY = Benjamini-Yekutieli: control the false discovery rate (BY, under any dependence)."),
               if (isTRUE(options$ph_d)) T("*d* = diferencia / *DT* residual (ra\u00edz de la media de las varianzas residuales de las celdas).",
                                           "*d* = difference / residual *SD* (square root of the mean residual variance of the cells)."))
    out[[1]] <- result_table(tab, cols, title = T("Comparaciones post hoc", "Post hoc comparisons"), notes = notes)
  }
  one_between <- length(between) == 1 && !length(covariates) && !length(within)
  one_within <- length(within) == 1 && !length(between) && !length(covariates)
  skipped <- character(0)
  if (isTRUE(options$ph_games)) {
    if (one_between) {
      gh <- games_howell(Y[, 1], frame[[between]], level)
      cols <- list(res_col("label", T("Comparaci\u00f3n", "Comparison"), "text"), res_col("est", T("Diferencia", "Difference")),
                   res_col("se", T("*ET*", "*SE*")), res_col("ci", ci_title("ci"), "ci"),
                   res_col("t", "*t*"), res_col("df", T("*gl*", "*df*")), res_col("p", "*p*", "p"))
      out[[length(out) + 1]] <- result_table(gh, cols, title = T(paste("Games-Howell:", between), paste("Games-Howell:", between)),
        notes = T("Sin suponer varianzas iguales; *p* e IC ajustados.", "Without assuming equal variances; adjusted *p* and CIs."))
    } else skipped <- c(skipped, "Games-Howell")
  }
  pc <- perm_control(options)
  asym <- isTRUE(options$p_asymptotic)
  # Correcciones de Dunn y Durbin-Conover: las elegidas entre Holm, Bonferroni,
  # BH, BY y sin corregir; si no hay ninguna de ellas (p. ej., solo Tukey), Holm.
  np_adj <- intersect(methods, c("holm", "bonferroni", "bh", "by"))
  if (!length(np_adj)) np_adj <- "holm"
  lvt <- format_number(pc$ci * 100, if ((pc$ci * 100) %% 1 == 0) 0 else 1, lang)
  mc_cols <- function(stat_cols, method) {
    c(list(res_col("label", T("Comparaci\u00f3n", "Comparison"), "text")), stat_cols,
      list(res_col("p", "*p*", "p")),
      if (method == "montecarlo") list(res_col("p_ci", T(paste0("IC ", lvt, " % de *p*"), paste0(lvt, "% CI of *p*")), "ci")),
      lapply(np_adj, function(a) res_col(paste0("p_", a), paste0("*p*~", mname[[a]], "~"), "p")),
      if (asym) list(res_col("p_asym", T("*p* asint\u00f3tico", "Asymptotic *p*"), "p")))
  }
  add_adj <- function(tab) { for (a in np_adj) tab[[paste0("p_", a)]] <- stats::p.adjust(tab$p, padj_method(a)); tab }
  np_note <- function(res, within_subject) c(
    exact_note(T, pc, res$method, fallback = res$fallback),
    if (within_subject) T("Permutaciones de los rangos dentro de cada sujeto.", "Ranks permuted within each subject."),
    T(sprintf("Correcciones (%s) aplicadas a esos *p*.", paste(mname[np_adj], collapse = ", ")),
      sprintf("Corrections (%s) applied to those *p*.", paste(mname[np_adj], collapse = ", "))))
  if (isTRUE(options$ph_dunn)) {
    if (one_between) {
      dn <- dunn_test(Y[, 1], frame[[between]])
      kp <- kruskal_perm(Y[, 1], frame[[between]], pc)
      dn$p_asym <- dn$p
      dn$p <- kp$pair_p
      dn$p_ci <- lapply(seq_len(nrow(dn)), function(i) kp$pair_ci[i, ])
      dn <- add_adj(dn)
      out[[length(out) + 1]] <- result_table(dn, mc_cols(list(res_col("z", "*z*")), kp$method), title = paste("Dunn:", between),
        notes = c(T("Rangos promedio, con correcci\u00f3n por empates.", "Mean ranks, with tie correction."), np_note(kp, FALSE),
                  if (asym) T("*p* asint\u00f3tico: distribuci\u00f3n normal, sin corregir.", "Asymptotic *p*: normal distribution, uncorrected.")))
    } else skipped <- c(skipped, "Dunn")
  }
  if (isTRUE(options$ph_conover)) {
    if (one_within) {
      cv <- conover_friedman(Y, within[[1]]$levels)
      fp <- friedman_perm(Y, pc)
      cv$p_asym <- cv$p
      cv$p <- fp$pair_p
      cv$p_ci <- lapply(seq_len(nrow(cv)), function(i) fp$pair_ci[i, ])
      cv <- add_adj(cv)
      out[[length(out) + 1]] <- result_table(cv, mc_cols(list(res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer")), fp$method),
        title = paste("Durbin-Conover:", within[[1]]$name),
        notes = c(T("Sobre los rangos de Friedman (Conover, 1999).", "On Friedman ranks (Conover, 1999)."), np_note(fp, TRUE),
                  if (asym) T("*p* asint\u00f3tico: distribuci\u00f3n *t*, sin corregir.", "Asymptotic *p*: *t* distribution, uncorrected.")))
    } else skipped <- c(skipped, "Durbin-Conover")
  }
  if (length(skipped)) out[[length(out) + 1]] <- note(T(
    sprintf("%s: solo en el dise\u00f1o A-CA (Games-Howell y Dunn) o A-MR (Durbin-Conover), sin covariables.", paste(skipped, collapse = ", ")),
    sprintf("%s: only in the A-CR (Games-Howell and Dunn) or A-RM (Durbin-Conover) design, without covariates.", paste(skipped, collapse = ", "))))
  out
}

# Efectos simples: evaluarlos (efecto de cada factor en cada nivel del otro,
# en las dos direcciones) y compararlos entre sí (contrastes de interacción
# por parejas x por parejas, como emmeans::contrast(interaction = c("pairwise",
# "pairwise"))), en cada nivel del tercer factor si lo hay.
anova_simple_effects <- function(options, m, level, ci_title, T, lang) {
  sf <- options$se_factors
  if (length(sf) < 2) return(list())
  out <- list()
  g <- emm_grid(m, sf)
  e <- emm_estimates(m, g)
  combos <- g$combos
  sigma <- sqrt(mean(diag(m$E / m$df_e)))
  adj <- options$se_adjust
  adj_name <- function(a) adjust_name(a, lang)
  uniq <- function(f) unique(combos[[f]])
  at_label <- function(i, others) paste(vapply(others, function(o) paste(o, "=", combos[[o]][i]), ""), collapse = ", ")
  blank_rep <- function(tab, cols) {
    for (cl in cols) { k <- tab[[cl]]; tab[[cl]][c(FALSE, k[-1] == k[-length(k)])] <- "" }
    tab
  }
  if (isTRUE(options$se_evaluate)) {
    ft <- list(); pt <- list()
    for (f in sf) {
      others <- setdiff(sf, f)
      key <- do.call(paste, c(combos[others], sep = "\u0001"))
      for (k in unique(key)) {
        idx <- which(key == k)
        # Mismo orden de niveles que el factor.
        idx <- idx[order(match(combos[[f]][idx], uniq(f)))]
        Cm <- matrix(0, length(idx) - 1, nrow(combos))
        for (r in seq_len(length(idx) - 1)) { Cm[r, idx[r]] <- 1; Cm[r, idx[r + 1]] <- -1 }
        j <- emm_joint(e, Cm)
        lab <- at_label(idx[1], others)
        ft[[length(ft) + 1]] <- data.frame(effect = f, at = lab, F = j$F, df1 = j$df1, df2 = j$df2, p = j$p, stringsAsFactors = FALSE)
        pw <- pairwise_matrix(combos[[f]][idx])
        C <- matrix(0, nrow(pw$C), nrow(combos)); C[, idx] <- pw$C
        r <- emm_contrast(e, C)
        crit <- adjust_crit(level, e$df, length(idx), nrow(C), adj)
        pt[[length(pt) + 1]] <- data.frame(effect = f, at = lab, comparison = pw$label, est = r$est, se = r$se,
          low = r$est - crit * r$se, high = r$est + crit * r$se, t = r$t, df = r$df,
          p = adjust_p(r$t, r$df, r$p, length(idx), adj), d = r$est / sigma, stringsAsFactors = FALSE)
      }
    }
    tab <- blank_rep(do.call(rbind, ft), "effect")
    out[[length(out) + 1]] <- result_table(tab,
      list(res_col("effect", T("Efecto de", "Effect of"), "text"), res_col("at", T("En", "At"), "text"),
           res_col("F", "*F*"), res_col("df1", T("*gl*~1~", "*df*~1~"), "integer"),
           res_col("df2", T("*gl*~2~", "*df*~2~"), "integer"), res_col("p", "*p*", "p")),
      title = T("Efectos simples (omnibus)", "Simple effects (omnibus)"),
      notes = T("Prueba conjunta de las diferencias entre los niveles de cada factor en cada nivel del otro, sobre las medias marginales estimadas.",
                "Joint test of the differences between the levels of each factor at each level of the other, on estimated marginal means."))
    tab <- blank_rep(do.call(rbind, pt), c("effect", "at"))
    out[[length(out) + 1]] <- result_table(tab,
      list(res_col("effect", T("Efecto de", "Effect of"), "text"), res_col("at", T("En", "At"), "text"),
           res_col("comparison", T("Comparaci\u00f3n", "Comparison"), "text"), res_col("est", T("Diferencia", "Difference")),
           res_col("se", T("*ET*", "*SE*")), res_col("ci", ci_title("ci"), "ci"),
           res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"), res_col("d", "*d*")),
      title = T("Efectos simples (por parejas)", "Simple effects (pairwise)"),
      notes = if (fdr_method(adj)) T(sprintf("*p* corregidos por %s dentro de cada efecto simple; IC sin corregir. *d* = diferencia / *DT* residual.", adj_name(adj)),
                sprintf("*p* corrected by %s within each simple effect; uncorrected CIs. *d* = difference / residual *SD*.", adj_name(adj))) else
        T(sprintf("*p* e IC corregidos por %s dentro de cada efecto simple. *d* = diferencia / *DT* residual.", adj_name(adj)),
          sprintf("*p* and CIs corrected by %s within each simple effect. *d* = difference / residual *SD*.", adj_name(adj))))
  }
  if (isTRUE(options$se_compare)) {
    A <- sf[1]; B <- sf[2]; Cf <- if (length(sf) > 2) sf[3] else NULL
    la <- uniq(A); lb <- uniq(B)
    pa <- utils::combn(length(la), 2); pb <- utils::combn(length(lb), 2)
    cadj <- options$se_compare_adjust
    rows <- list()
    for (ck in if (is.null(Cf)) "" else uniq(Cf)) {
      Cs <- list(); labs <- list()
      at <- function(a, b) which(combos[[A]] == a & combos[[B]] == b & (if (is.null(Cf)) TRUE else combos[[Cf]] == ck))
      for (jb in seq_len(ncol(pb))) for (ja in seq_len(ncol(pa))) {
        a1 <- la[pa[1, ja]]; a2 <- la[pa[2, ja]]; b1 <- lb[pb[1, jb]]; b2 <- lb[pb[2, jb]]
        v <- rep(0, nrow(combos))
        v[at(a1, b1)] <- 1; v[at(a2, b1)] <- -1; v[at(a1, b2)] <- -1; v[at(a2, b2)] <- 1
        Cs[[length(Cs) + 1]] <- v
        labs[[length(labs) + 1]] <- data.frame(a = paste(a1, "\u2212", a2), b = paste(b1, "\u2212", b2), stringsAsFactors = FALSE)
      }
      C <- do.call(rbind, Cs)
      r <- emm_contrast(e, C)
      padj <- if (cadj == "none") r$p else stats::p.adjust(r$p, c(holm = "holm", bonferroni = "bonferroni", bh = "BH", by = "BY")[[cadj]])
      crit <- if (cadj == "none" || fdr_method(cadj)) stats::qt((1 + level) / 2, e$df) else stats::qt(1 - (1 - level) / (2 * nrow(C)), e$df)
      row <- cbind(do.call(rbind, labs), data.frame(est = r$est, se = r$se, low = r$est - crit * r$se,
                                                    high = r$est + crit * r$se, t = r$t, df = r$df, p = padj))
      if (!is.null(Cf)) row <- cbind(stats::setNames(data.frame(rep(ck, nrow(row)), stringsAsFactors = FALSE), Cf), row)
      rows[[length(rows) + 1]] <- row
    }
    tab <- do.call(rbind, rows)
    if (!is.null(Cf)) tab <- blank_rep(tab, Cf)
    cols <- c(if (!is.null(Cf)) list(res_col(Cf, Cf, "text")),
              list(res_col("a", A, "text"), res_col("b", B, "text"), res_col("est", T("Estimaci\u00f3n", "Estimate")),
                   res_col("se", T("*ET*", "*SE*")), res_col("ci", ci_title("ci"), "ci"),
                   res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")))
    out[[length(out) + 1]] <- result_table(tab, cols,
      title = T("Comparaci\u00f3n entre efectos simples", "Comparison between simple effects"),
      notes = T(sprintf("Diferencia de diferencias: (%s~1~ \u2212 %s~2~ en %s~1~) \u2212 (%s~1~ \u2212 %s~2~ en %s~2~), con los niveles de cada fila. *p* e IC: %s.",
                        A, A, B, A, A, B, paste0(adj_name(cadj), if (fdr_method(cadj)) " (IC sin corregir)")),
                sprintf("Difference of differences: (%s~1~ \u2212 %s~2~ at %s~1~) \u2212 (%s~1~ \u2212 %s~2~ at %s~2~), with the levels in each row. *p* and CIs: %s.",
                        A, A, B, A, A, B, paste0(adj_name(cadj), if (fdr_method(cadj)) " (uncorrected CIs)"))))
  }
  out
}

anova_individual <- function(m, fs, wnames) {
  wf <- intersect(fs, wnames)
  bf <- intersect(fs, m$between)
  key <- do.call(paste, c(m$cells[wf], sep = "\u0001"))
  out <- lapply(unique(key), function(k) {
    cols <- which(key == k)
    lv <- m$cells[cols[1], wf, drop = FALSE]
    d <- data.frame(.id = seq_len(nrow(m$Y)), .y = rowMeans(m$Y[, cols, drop = FALSE]))
    for (f in wf) d[[f]] <- lv[[f]]
    for (b in bf) d[[b]] <- as.character(m$frame[[b]])
    d
  })
  do.call(rbind, out)
}

anova_plots <- function(options, m, factors, level, resid, T, lang) {
  items <- list()
  if (isTRUE(options$plot_means) && length(factors)) {
    x <- if (length(options$plot_x)) options$plot_x else factors[1]
    lines <- setdiff(options$plot_lines, x)
    panels <- setdiff(options$plot_panels, c(x, lines))
    fs <- c(x, lines, panels)
    g <- emm_grid(m, fs)
    e <- emm_estimates(m, g)
    se <- sqrt(diag(e$V))
    mult <- switch(options$plot_error, ci = stats::qt((1 + level) / 2, e$df), se = 1, none = 0)
    df <- cbind(g$combos, data.frame(m = e$est, low = e$est - mult * se, high = e$est + mult * se))
    # Barras intra-sujetos (Cousineau, 2005; Morey, 2008): puntuaciones sin las
    # diferencias individuales (restando la media de cada caso en las celdas
    # intra representadas y sumando la de su grupo), con la corrección
    # sqrt(J / (J - 1)), J = número de celdas intra.
    wnames0 <- vapply(m$within, `[[`, "", "name")
    morey <- FALSE
    if (options$plot_error != "none" && !identical(options$plot_ci_type, "between") && !length(options$covariates) &&
        length(intersect(fs, wnames0))) {
      ind0 <- anova_individual(m, fs, wnames0)
      wf <- intersect(fs, wnames0); bf <- intersect(fs, m$between)
      J <- length(unique(do.call(paste, c(ind0[wf], sep = "\u0001"))))
      if (J > 1) {
        morey <- TRUE
        sm <- stats::ave(ind0$.y, ind0$.id, FUN = mean)
        gk <- if (length(bf)) do.call(paste, c(ind0[bf], sep = "\u0001")) else rep("", nrow(ind0))
        ind0$.n <- ind0$.y - sm + stats::ave(sm, gk, FUN = mean)
        ck <- do.call(paste, c(ind0[fs], sep = "\u0001"))
        sdn <- tapply(ind0$.n, ck, stats::sd); nn <- tapply(ind0$.n, ck, length)
        key <- do.call(paste, c(lapply(g$combos[fs], as.character), sep = "\u0001"))
        half <- vapply(key, function(k) {
          ses <- sdn[[k]] / sqrt(nn[[k]]) * sqrt(J / (J - 1))
          switch(options$plot_error, ci = stats::qt((1 + level) / 2, nn[[k]] - 1) * ses, se = ses, 0)
        }, 0)
        df$low <- df$m - half; df$high <- df$m + half
      }
    }
    for (f in fs) df[[f]] <- factor(df[[f]], levels = unique(g$combos[[f]]))
    dodge <- ggplot2::position_dodge(width = if (length(lines)) 0.25 else 0)
    aes_l <- if (length(lines)) ggplot2::aes(x = .data[[x]], y = .data$m, group = .data[[lines]], shape = .data[[lines]],
                                              linetype = .data[[lines]], colour = .data[[lines]]) else ggplot2::aes(x = .data[[x]], y = .data$m, group = 1)
    p <- ggplot2::ggplot(df, aes_l)
    # Líneas individuales: perfil de cada caso a lo largo del factor intra del
    # eje (promediando las demás celdas intra no representadas).
    wnames <- vapply(m$within, `[[`, "", "name")
    if (isTRUE(options$plot_individual) && x %in% wnames) {
      ind <- anova_individual(m, fs, wnames)
      for (f in fs) ind[[f]] <- factor(ind[[f]], levels = levels(df[[f]]))
      grp <- if (length(lines)) interaction(ind$.id, ind[[lines]]) else ind$.id
      ind$.grp <- grp
      p <- p + ggplot2::geom_line(data = ind, ggplot2::aes(x = .data[[x]], y = .data$.y, group = .data$.grp),
                                  inherit.aes = FALSE, colour = "#9aa1aa", alpha = .35, linewidth = .3)
    }
    p <- p + ggplot2::geom_line(position = dodge, linewidth = .5)
    if (options$plot_error != "none") p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high),
                                                                      width = .12, linewidth = .5, position = dodge, linetype = "solid")
    p <- p + ggplot2::geom_point(position = dodge, size = 2.6, fill = "white", stroke = .8) +
      ggplot2::scale_shape_manual(values = c(21, 16, 22, 15, 24, 17)[seq_len(max(1, nlevels(df[[if (length(lines)) lines else x]])))]) +
      ggplot2::labs(x = x, y = T("Media marginal estimada", "Estimated marginal mean"), shape = lines, linetype = lines, colour = lines) + theme_apa()
    if (!length(lines)) p <- p + ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .8)
    if (length(panels)) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[panels]]))
    if (isTRUE(options$plot_y0)) p <- p + ggplot2::expand_limits(y = 0)
    lvl <- level_text(options$ci_level, lang)
    note_txt <- c(switch(options$plot_error,
      ci = T(sprintf("Las barras de error representan el IC %s %%.", lvl), sprintf("Error bars show the %s%% CI.", lvl)),
      se = T("Las barras de error representan \u00b11 error t\u00edpico.", "Error bars show \u00b11 standard error."), none = NULL),
      if (morey) T("Barras intra-sujetos (Cousineau-Morey): sin las diferencias individuales, como el ANOVA de medidas repetidas.",
                   "Within-subject bars (Cousineau-Morey): without individual differences, as the repeated-measures ANOVA."))
    if (length(note_txt)) note_txt <- paste(note_txt, collapse = " ")
    items[[length(items) + 1]] <- result_plot(p, title = T("Medias marginales estimadas", "Estimated marginal means"),
                                              note = note_txt, width = if (length(panels)) 7 else 5.5)
    items[[length(items)]]$values <- df
  }
  if (isTRUE(options$plot_qq)) {
    p <- ggplot2::ggplot(data.frame(r = c(resid)), ggplot2::aes(sample = .data$r)) +
      ggplot2::stat_qq_line(colour = style_accent(), linewidth = .7) +
      ggplot2::stat_qq(shape = 21, fill = "white", colour = "black", size = 1.6) +
      ggplot2::labs(x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"),
                    y = T("Residuos", "Residuals")) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), width = 4.5)
  }
  items
}
