# ANOVA ---------------------------------------------------------------------------------
#
# Un único análisis para diseños entre-sujetos, de medidas repetidas y mixtos,
# con covariables (ANCOVA). Los cálculos están en anova_engine.R.

anova_factor_names <- function(values, lang = "es") {
  wn <- if (length(values$rm_vars) >= 2) {
    tryCatch(vapply(parse_within(values$within, values$rm_vars, if (lang == "es") "Medida" else "Measure"),
                    `[[`, "", "name"), error = function(e) character(0))
  } else character(0)
  unique(c(values$between, wn))
}

analysis_anova <- function() {
  L <- function(es, en) list(es = es, en = en)
  factors <- function(values) anova_factor_names(values)
  between_factors <- function(values) values$between
  pick <- function(id, label, max = Inf, help = NULL, from = factors)
    opt_pick(id, label, of = c("between", "rm_vars", "within"), choices = from, max = max, help = help)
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
                      multiple = FALSE, required = FALSE,
                      help = L("En dise\u00f1os sin medidas repetidas.", "For designs without repeated measures.")),
        opt_variables("rm_vars", L("Medidas repetidas", "Repeated measures"), measures = "continuous", required = FALSE,
                      help = L("Una columna por condici\u00f3n intra-sujetos.", "One column per within-subjects condition.")),
        opt_text("within", L("Factores intra-sujetos", "Within-subjects factors"),
                 placeholder = L("tiempo(pre, post, seguimiento)", "time(pre, post, follow-up)"),
                 help = L(paste("Nombre y niveles entre par\u00e9ntesis; varios factores, separados por punto y coma:",
                                "tiempo(pre, post); tarea(A, B). Las columnas se ordenan con el \u00faltimo factor",
                                "cambiando m\u00e1s r\u00e1pido. Vac\u00edo: un factor con un nivel por columna."),
                          paste("Name and levels in brackets; several factors separated by semicolons:",
                                "time(pre, post); task(A, B). Columns are ordered with the last factor changing",
                                "fastest. Empty: one factor with one level per column."))),
        opt_variables("between", L("Factores entre-sujetos", "Between-subjects factors"),
                      measures = c("nominal", "ordinal"), required = FALSE),
        opt_variables("covariates", L("Covariables", "Covariates"), measures = "continuous", required = FALSE)
      ),
      opt_section("initial",
        opt_checkbox("descriptives", L("Descriptivos por celda", "Cell descriptives"), TRUE),
        opt_report()
      ),
      opt_section("hypothesis",
        opt_choice("ss_type", L("Sumas de cuadrados", "Sums of squares"),
                   list(`3` = L("Tipo III", "Type III"), `2` = L("Tipo II", "Type II"), `1` = L("Tipo I", "Type I"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1)
      ),
      opt_section("assumptions",
        opt_group(L("Comprobaci\u00f3n", "Checks"),
          opt_checkbox("normality", L("Normalidad de los residuos (Shapiro-Wilk)", "Normality of residuals (Shapiro-Wilk)"), TRUE),
          opt_checkbox("levene", L("Homogeneidad de varianzas (Levene)", "Equality of variances (Levene)"), TRUE),
          opt_checkbox("sphericity", L("Esfericidad (Mauchly)", "Sphericity (Mauchly)"), TRUE),
          opt_checkbox("slopes", L("Homogeneidad de pendientes (ANCOVA)", "Homogeneity of slopes (ANCOVA)"), TRUE),
          opt_choice("levene_center", L("Centro de la prueba de Levene", "Levene's test centre"),
                     list(mean = L("Media", "Mean"), median = L("Mediana (Brown-Forsythe)", "Median (Brown-Forsythe)")))
        ),
        opt_group(L("Correcci\u00f3n de esfericidad", "Sphericity correction"),
          opt_checkbox("sph_none", L("Ninguna", "None"), TRUE),
          opt_checkbox("sph_gg", L("Greenhouse-Geisser", "Greenhouse-Geisser"), TRUE),
          opt_checkbox("sph_hf", L("Huynh-Feldt", "Huynh-Feldt"), FALSE)
        ),
        opt_group(L("Alternativas", "Alternatives"),
          opt_checkbox("welch", L("*F* de Welch (un factor entre)", "Welch's *F* (one between factor)"), FALSE),
          opt_checkbox("brown_forsythe", L("*F* de Brown-Forsythe (un factor entre)", "Brown-Forsythe *F* (one between factor)"), FALSE),
          opt_checkbox("kruskal", L("Kruskal-Wallis (un factor entre)", "Kruskal-Wallis (one between factor)"), FALSE),
          opt_checkbox("friedman", L("Friedman (un factor intra)", "Friedman (one within factor)"), FALSE)
        )
      ),
      opt_section("effect",
        opt_checkbox("es_eta", "\u03b7\u00b2", FALSE),
        opt_checkbox("es_etap", "\u03b7\u00b2~p~", TRUE),
        opt_checkbox("es_etag", L("\u03b7\u00b2~G~ (generalizada)", "\u03b7\u00b2~G~ (generalized)"), FALSE),
        opt_checkbox("es_omega", "\u03c9\u00b2", FALSE),
        opt_checkbox("es_omegap", "\u03c9\u00b2~p~", FALSE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
      ),
      opt_section("custom", label = L("Medias marginales y contrastes", "Marginal means and contrasts"),
        pick("emm_terms", L("Medias marginales estimadas de", "Estimated marginal means of"),
             help = L("Con varios factores, se muestran las medias de cada combinaci\u00f3n.",
                      "With several factors, the means of each combination are shown.")),
        pick("contrast_factors", L("Contrastes planificados de", "Planned contrasts of")),
        opt_choice("contrast_type", L("Tipo de contraste", "Contrast type"),
                   list(simple = L("Simple (frente a la primera categor\u00eda)", "Simple (vs. first category)"),
                        deviation = L("Desviaci\u00f3n (frente a la media global)", "Deviation (vs. grand mean)"),
                        repeated = L("Repetido (categor\u00edas consecutivas)", "Repeated (consecutive categories)"),
                        helmert = L("Helmert (frente a las siguientes)", "Helmert (vs. subsequent)"),
                        difference = L("Diferencia (frente a las anteriores)", "Difference (vs. previous)"),
                        polynomial = L("Polin\u00f3mico", "Polynomial")))
      ),
      opt_section("custom", label = L("Comparaciones post hoc", "Post hoc comparisons"),
        pick("posthoc_terms", L("Factores", "Factors")),
        opt_group(L("Correcci\u00f3n", "Correction"),
          opt_checkbox("ph_tukey", "Tukey", TRUE),
          opt_checkbox("ph_bonferroni", "Bonferroni", FALSE),
          opt_checkbox("ph_holm", "Holm", FALSE),
          opt_checkbox("ph_scheffe", "Scheff\u00e9", FALSE),
          opt_checkbox("ph_none", L("Sin correcci\u00f3n", "No correction"), FALSE)
        ),
        opt_group(L("Otras pruebas", "Other tests"),
          opt_checkbox("ph_games", L("Games-Howell (un factor entre)", "Games-Howell (one between factor)"), FALSE),
          opt_checkbox("ph_dunn", L("Dunn (no param\u00e9trica, un factor entre)", "Dunn (non-parametric, one between factor)"), FALSE),
          opt_checkbox("ph_conover", L("Durbin-Conover (no param\u00e9trica, un factor intra)", "Durbin-Conover (non-parametric, one within factor)"), FALSE)
        ),
        opt_group(L("Mostrar", "Show"),
          opt_checkbox("ph_d", L("*d* de Cohen", "Cohen's *d*"), TRUE),
          opt_checkbox("ph_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)
        )
      ),
      opt_section("custom", label = L("Efectos simples", "Simple effects"),
        pick("se_factor", L("Efecto de", "Effect of"), max = 1),
        pick("se_moderators", L("En cada nivel de", "At each level of"), max = 2,
             help = L("Con dos factores, los contrastes de interacci\u00f3n se hacen sobre el primero, en cada nivel del segundo.",
                      "With two factors, interaction contrasts use the first one, at each level of the second.")),
        opt_checkbox("se_pairwise", L("Comparaciones por parejas en cada nivel", "Pairwise comparisons at each level"), TRUE),
        opt_checkbox("se_interaction", L("Contrastes de interacci\u00f3n (diferencias de diferencias)",
                                         "Interaction contrasts (differences of differences)"), TRUE),
        opt_choice("se_adjust", L("Correcci\u00f3n de las comparaciones", "Correction of comparisons"),
                   list(holm = "Holm", bonferroni = "Bonferroni", tukey = L("Tukey (solo por parejas)", "Tukey (pairwise only)"),
                        none = L("Sin correcci\u00f3n", "No correction")))
      ),
      opt_section("plots",
        opt_checkbox("plot_means", L("Gr\u00e1fico de medias marginales", "Marginal means plot"), FALSE),
        opt_checkbox("plot_qq", L("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), FALSE),
        pick("plot_x", L("Eje horizontal", "Horizontal axis"), max = 1),
        pick("plot_lines", L("L\u00edneas separadas", "Separate lines"), max = 1),
        pick("plot_panels", L("Gr\u00e1ficos separados", "Separate plots"), max = 1),
        opt_choice("plot_error", L("Barras de error", "Error bars"),
                   list(ci = L("Intervalo de confianza", "Confidence interval"), se = L("Error t\u00edpico", "Standard error"),
                        none = L("Ninguna", "None"))),
        opt_checkbox("plot_y0", L("Iniciar el eje Y en 0", "Start the Y axis at 0"), FALSE)
      )
    ),
    run = run_anova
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
  lvl_txt <- fnum(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1)
  ci_title <- function(side) T(sprintf("IC %s %% (%s)", lvl_txt, if (side == "low") "inf." else "sup."),
                               sprintf("%s%% CI (%s)", lvl_txt, if (side == "low") "lower" else "upper"))

  # Diseño ------------------------------------------------------------------
  rm_vars <- options$rm_vars
  dv <- options$dv
  if (length(rm_vars) == 1) return(err("Las medidas repetidas necesitan al menos dos columnas.",
                                       "Repeated measures need at least two columns."))
  if (length(rm_vars) >= 2 && length(dv))
    return(err("Elige una variable dependiente o medidas repetidas, no ambas.",
               "Choose either a dependent variable or repeated measures, not both."))
  if (!length(rm_vars) && !length(dv))
    return(err("Elige la variable dependiente o las medidas repetidas.", "Choose the dependent variable or the repeated measures."))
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
  ycols <- if (length(rm_vars)) rm_vars else dv
  used <- c(ycols, between, covariates)
  cc <- stats::complete.cases(data[used])
  d <- data[cc, , drop = FALSE]
  pre_notes <- character(0)
  if (any(!cc)) pre_notes <- c(pre_notes, T(
    sprintf("Se excluyen %d casos con valores perdidos en alguna variable del an\u00e1lisis.", sum(!cc)),
    sprintf("%d cases with missing values in any analysed variable are excluded.", sum(!cc))))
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
  m <- tryCatch(anova_model(Y, frame, between, covariates, within),
                comet_anova_rank = function(e) e, comet_anova_df = function(e) e)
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
  # Línea de diseño
  design <- paste(c(vapply(between, function(b) sprintf("%d (%s)", nlevels(frame[[b]]), b), ""),
                    vapply(within, function(f) sprintf("%d (%s)", length(f$levels), f$name), "")), collapse = " \u00d7 ")
  kind <- if (is_rm && length(between)) T("mixto", "mixed") else if (is_rm) T("de medidas repetidas", "repeated measures")
          else T("entre-sujetos", "between-subjects")
  dline <- paste0(T("Dise\u00f1o: ", "Design: "), if (nzchar(design)) paste0(design, " ") else "", kind,
                  if (length(covariates)) paste0(T("; covariables: ", "; covariates: "), paste(covariates, collapse = ", ")), "",
                  "; *N* = ", n, ".")
  if (is_rm) dline <- paste0(dline, " ", T("Medidas: ", "Measures: "),
    paste(vapply(seq_along(rm_vars), function(i) paste0(rm_vars[i], " = ", paste(unlist(m$cells[i, ]), collapse = ", ")), ""),
          collapse = "; "), ".")
  items[[1]] <- note(paste(c(dline, pre_notes), collapse = " "))

  # Descriptivos por celda -------------------------------------------------------
  if (isTRUE(options$descriptives)) items[[length(items) + 1]] <- anova_descriptives(d, frame, between, within, m, rm_vars, dv, T)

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
    chk <- if (options$levene_center == "median")
      T("Homogeneidad de varianzas (*F* de Levene, centrada en la mediana)", "Equality of variances (Levene's *F*, median-centred)") else
      T("Homogeneidad de varianzas (*F* de Levene)", "Equality of variances (Levene's *F*)")
    for (i in seq_along(ycols)) {
      l <- levene_test(Y[, i], cells, options$levene_center)
      arows[[length(arows) + 1]] <- assumption_row(chk, ycols[i], l$F, l$p,
        df = paste0(format_number(l$df1, 0, lang), "; ", format_number(l$df2, 0, lang)))
    }
  }
  if (isTRUE(options$sphericity) && is_rm) {
    chk <- T("Esfericidad (*W* de Mauchly)", "Sphericity (Mauchly's *W*)")
    for (stt in strata[-1]) if (stt$q > 1) arows[[length(arows) + 1]] <- assumption_row(chk, stt$name, stt$sph$W, stt$sph$p,
      df = format_number(stt$sph$df, 0, lang))
  }
  if (isTRUE(options$slopes) && length(covariates) && length(between)) {
    chk <- T("Homogeneidad de pendientes (*F*)", "Homogeneity of slopes (*F*)")
    sl <- anova_slopes(d, frame, between, covariates, Y)
    for (r in seq_len(nrow(sl))) arows[[length(arows) + 1]] <- assumption_row(chk, sl$effect[r], sl$F[r], sl$p[r],
      df = paste0(format_number(sl$df[r], 0, lang), "; ", format_number(sl$df_e[r], 0, lang)))
  }
  if (length(arows)) {
    an <- NULL
    if (isTRUE(options$slopes) && length(covariates) && length(between)) an <- T(
      "Homogeneidad de pendientes: interacciones de cada covariable con los factores entre-sujetos, a\u00f1adidas al modelo.",
      "Homogeneity of slopes: interactions of each covariate with the between-subjects factors, added to the model.")
    if (is_rm && isTRUE(options$normality)) an <- c(an, T("Residuos de cada medida repetida.", "Residuals of each repeated measure."))
    items[[length(items) + 1]] <- assumption_table(arows, lang, notes = an)
  }

  # Tablas ANOVA ------------------------------------------------------------------
  corr <- c(none = isTRUE(options$sph_none), gg = isTRUE(options$sph_gg), hf = isTRUE(options$sph_hf))
  corr <- names(corr)[corr]
  if (!length(corr)) corr <- "none"
  ss_note <- T(sprintf("Sumas de cuadrados de tipo %s.", c("I", "II", "III")[type]),
               sprintf("Type %s sums of squares.", c("I", "II", "III")[type]))
  cov_note <- if (length(covariates)) T("Covariables centradas en su media.", "Covariates centred at their mean.")
  report <- list()
  fmt_df <- function(x) if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else fnum(x)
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
            p = stats::pf(r$F, r$df * eps, stt$df_e * eps, lower.tail = FALSE), stringsAsFactors = FALSE)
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
          ms = stt$ss_e / (stt$df_e * eps), F = NA, p = NA, stringsAsFactors = FALSE)
      }
    }
    wt <- do.call(rbind, wrows)
    # Repeticiones del nombre del efecto en las filas de corrección.
    wt$effect[c(FALSE, wt$effect[-1] == wt$effect[-nrow(wt)])] <- ""
    cols <- list(res_col("effect", T("Efecto", "Effect"), "text"))
    if (any(wt$corr != "\u2014")) cols <- c(cols, list(res_col("corr", T("Correcci\u00f3n", "Correction"), "text")))
    cols <- c(cols, list(res_col("ss", T("*SC*", "*SS*")), res_col("df", T("*gl*", "*df*"), "text"),
                         res_col("ms", T("*MC*", "*MS*")), res_col("F", "*F*"), res_col("p", "*p*", "p")))
    sph_note <- if (any(c("gg", "hf") %in% corr) && any(vapply(strata[-1], `[[`, 0, "q") > 1)) T("Correcci\u00f3n de Huynh-Feldt con la f\u00f3rmula de Lecoutre (como R y car); \u00e9psilon m\u00e1ximo, 1.",
                                                   "Huynh-Feldt correction with Lecoutre's formula (as in R and car); maximum epsilon, 1.")
    items[[length(items) + 1]] <- result_table(wt, cols, title = T("Efectos intra-sujetos", "Within-subjects effects"),
                                               notes = c(ss_note, cov_note, sph_note))
  }
  bt <- strata[[1]]$rows
  if (nrow(bt) || !is_rm) {
    tab <- rbind(data.frame(effect = bt$effect, ss = bt$ss, df = bt$df, ms = bt$ms, F = bt$F, p = bt$p),
                 data.frame(effect = T("Residuos", "Residuals"), ss = strata[[1]]$ss_e, df = strata[[1]]$df_e,
                            ms = strata[[1]]$ms_e, F = NA, p = NA))
    for (i in seq_len(nrow(bt))) report[[bt$effect[i]]] <- anova_sentence(bt$effect[i], bt$F[i], bt$df[i], strata[[1]]$df_e, bt$p[i], s)
    cols <- list(res_col("effect", T("Efecto", "Effect"), "text"), res_col("ss", T("*SC*", "*SS*")),
                 res_col("df", T("*gl*", "*df*"), "integer"), res_col("ms", T("*MC*", "*MS*")),
                 res_col("F", "*F*"), res_col("p", "*p*", "p"))
    title <- if (is_rm) T("Efectos entre-sujetos", "Between-subjects effects") else if (length(covariates)) "ANCOVA" else "ANOVA"
    items[[length(items) + 1]] <- result_table(tab, cols, title = title, notes = c(ss_note, if (!is_rm) cov_note))
  }

  # Tamaños del efecto -----------------------------------------------------------
  es_sel <- c(eta2 = isTRUE(options$es_eta), eta2p = isTRUE(options$es_etap), eta2g = isTRUE(options$es_etag),
              omega2 = isTRUE(options$es_omega), omega2p = isTRUE(options$es_omegap))
  es_sel <- names(es_sel)[es_sel]
  es_tab <- anova_effect_sizes(strata, n, observed = covariates)
  if (length(es_sel)) {
    es_name <- c(eta2 = "\u03b7\u00b2", eta2p = "\u03b7\u00b2~p~", eta2g = "\u03b7\u00b2~G~", omega2 = "\u03c9\u00b2", omega2p = "\u03c9\u00b2~p~")
    rows <- list()
    for (i in seq_len(nrow(es_tab))) for (e in es_sel) {
      v <- es_tab[[e]][i]
      ci <- if (isTRUE(options$es_ci)) es_ci(v, es_tab$df[i], es_tab$df_e[i], level) else c(NA, NA)
      rows[[length(rows) + 1]] <- data.frame(effect = es_tab$effect[i], measure = es_name[[e]], value = v,
                                             low = ci[1], high = ci[2], stringsAsFactors = FALSE)
    }
    et <- do.call(rbind, rows)
    et$effect[c(FALSE, et$effect[-1] == et$effect[-nrow(et)])] <- ""
    cols <- list(res_col("effect", T("Efecto", "Effect"), "text"), res_col("measure", T("Medida", "Measure"), "text"),
                 res_col("value", T("Valor", "Value"), "number_nolead"))
    if (isTRUE(options$es_ci)) cols <- c(cols, list(res_col("low", ci_title("low"), "number_nolead"),
                                                    res_col("high", ci_title("high"), "number_nolead")))
    notes <- c(if ("eta2g" %in% es_sel) T(
      paste0("\u03b7\u00b2~G~ considera manipulados los factores", if (length(covariates)) " y medidas las covariables" else "", "."),
      paste0("\u03b7\u00b2~G~ treats factors as manipulated", if (length(covariates)) " and covariates as measured" else "", ".")),
      if (isTRUE(options$es_ci)) T("IC por la distribuci\u00f3n *F* no centrada (sin correcci\u00f3n de esfericidad).",
                                   "CIs from the noncentral *F* distribution (without sphericity correction)."))
    items[[length(items) + 1]] <- result_table(et, cols, title = T("Tama\u00f1os del efecto", "Effect sizes"), notes = notes)
    # Añade el tamaño del efecto principal (el primero elegido) al informe.
    first <- if ("eta2p" %in% es_sel) "eta2p" else es_sel[1]
    report <- vapply(names(report), function(eff) {
      i <- match(eff, es_tab$effect)
      v <- es_tab[[first]][i]
      if (is.na(v)) return(report[[eff]])
      ci <- if (isTRUE(options$es_ci)) es_ci(v, es_tab$df[i], es_tab$df_e[i], level) else NULL
      paste0(sub("\\.$", "", report[[eff]]), ", ", es_name[[first]], " = ", format_number(v, s$decimals, lang, leading_zero = FALSE),
             if (!is.null(ci)) paste0(T(paste0(", IC ", lvl_txt, " % ["), paste0(", ", lvl_txt, "% CI [")),
                                      format_number(ci[1], s$decimals, lang, leading_zero = FALSE), ", ",
                                      format_number(ci[2], s$decimals, lang, leading_zero = FALSE), "]"), ".")
    }, "")
  }
  if (length(report)) items[[length(items) + 1]] <- apa_report(unname(unlist(report)))

  # Alternativas -------------------------------------------------------------------
  items <- c(items, anova_alternatives(options, d, frame, between, covariates, within, Y, T, lang))

  # Medias marginales y contrastes -----------------------------------------------------
  if (length(options$emm_terms)) {
    g <- emm_grid(m, options$emm_terms)
    e <- emm_estimates(m, g)
    q <- stats::qt((1 + level) / 2, e$df)
    se <- sqrt(diag(e$V))
    tab <- cbind(g$combos, data.frame(mean = e$est, se = se, low = e$est - q * se, high = e$est + q * se))
    cols <- c(lapply(options$emm_terms, function(f) res_col(f, f, "text")),
              list(res_col("mean", "*M*"), res_col("se", T("*ET*", "*SE*")), res_col("low", ci_title("low")),
                   res_col("high", ci_title("high"))))
    items[[length(items) + 1]] <- result_table(tab, cols, title = T("Medias marginales estimadas", "Estimated marginal means"),
      notes = c(if (length(covariates)) T("Covariables en su media.", "Covariates at their mean."),
                if (length(setdiff(factors, options$emm_terms))) T("Promediadas sobre los dem\u00e1s factores (pesos iguales).",
                                                                   "Averaged over the other factors (equal weights).")))
  }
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
                 res_col("est", T("Estimaci\u00f3n", "Estimate")), res_col("se", T("*ET*", "*SE*")), res_col("t", "*t*"),
                 res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"),
                 res_col("low", ci_title("low")), res_col("high", ci_title("high")))
    items[[length(items) + 1]] <- result_table(tab, cols, title = T("Contrastes planificados", "Planned contrasts"),
      notes = c(if (options$contrast_type == "polynomial") T("Coeficientes polin\u00f3micos ortonormales.", "Orthonormal polynomial coefficients."),
                T("Sobre las medias marginales estimadas; *p* sin corregir.", "On estimated marginal means; uncorrected *p*.")))
  }

  # Post hoc ------------------------------------------------------------------------------
  items <- c(items, anova_posthoc(options, m, d, frame, between, covariates, within, Y, level, ci_title, T, lang))

  # Efectos simples ---------------------------------------------------------------------
  items <- c(items, anova_simple_effects(options, m, level, ci_title, T, lang))

  # Gráficos -------------------------------------------------------------------------------
  items <- c(items, anova_plots(options, m, factors, level, resid, T, lang))

  do.call(results, items)
}

anova_sentence <- function(effect, F, df1, df2, p, s) {
  lang <- s$lang
  fd <- function(x) if (abs(x - round(x)) < 1e-8) format_number(x, 0, lang) else format_number(x, s$decimals, lang)
  paste0(effect, ": *F*(", fd(df1), ", ", fd(df2), ") = ", format_number(F, s$decimals, lang), ", *p* ", p_text(p, s), ".")
}

# Pendientes homogéneas: interacciones covariable x factores, tipo III.
anova_slopes <- function(d, frame, between, covariates, Y) {
  bq <- function(x) paste0("`", x, "`")
  rhs <- c(bq(covariates), paste(bq(between), collapse = " * "),
           vapply(covariates, function(cv) paste0(bq(cv), ":(", paste(bq(between), collapse = " * "), ")"), ""))
  tt <- stats::terms(stats::as.formula(paste("~", paste(rhs, collapse = " + "))))
  X <- stats::model.matrix(tt, frame, contrasts.arg = stats::setNames(rep(list("contr.sum"), length(between)), between))
  y <- Y %*% rep(1 / sqrt(ncol(Y)), ncol(Y))
  m <- list(X = X, assign = attr(X, "assign"), labels = attr(tt, "term.labels"), factors = attr(tt, "factors"),
            XtXi = solve(crossprod(X)))
  sc <- term_sscp(m, y, 3)
  df_e <- nrow(X) - ncol(X)
  ms_e <- sc$E[1, 1] / df_e
  idx <- which(vapply(m$labels, function(l) grepl(":", l) && any(vapply(covariates, function(cv) grepl(cv, l, fixed = TRUE), TRUE)), TRUE))
  data.frame(effect = gsub("`", "", gsub(":", " \u00d7 ", m$labels[idx], fixed = TRUE)),
             F = vapply(idx, function(i) sc$H[[i + 1]][1, 1] / sc$df[i + 1] / ms_e, 0),
             df = sc$df[idx + 1], df_e = df_e,
             p = vapply(idx, function(i) stats::pf(sc$H[[i + 1]][1, 1] / sc$df[i + 1] / ms_e, sc$df[i + 1], df_e, lower.tail = FALSE), 0))
}

anova_descriptives <- function(d, frame, between, within, m, rm_vars, dv, T) {
  groups <- if (length(between)) interaction(frame[between], drop = TRUE, lex.order = TRUE, sep = "\u0001") else factor(rep("", nrow(d)))
  rows <- list()
  ycols <- if (length(rm_vars)) rm_vars else dv
  for (lv in levels(groups)) {
    idx <- groups == lv
    blabels <- if (length(between)) strsplit(lv, "\u0001", fixed = TRUE)[[1]] else character(0)
    for (j in seq_along(ycols)) {
      x <- d[[ycols[j]]][idx]
      r <- as.list(stats::setNames(blabels, between))
      if (length(within)) r <- c(r, as.list(stats::setNames(as.character(unlist(m$cells[j, ])), names(m$cells))))
      rows[[length(rows) + 1]] <- data.frame(r, n = length(x), mean = mean(x), sd = stats::sd(x),
                                             se = stats::sd(x) / sqrt(length(x)), check.names = FALSE, stringsAsFactors = FALSE)
    }
  }
  tab <- do.call(rbind, rows)
  fcols <- c(between, names(m$cells))
  cols <- c(lapply(fcols, function(f) res_col(f, f, "text")),
            list(res_col("n", "*n*", "integer"), res_col("mean", "*M*"), res_col("sd", T("*DT*", "*SD*")),
                 res_col("se", T("*ET*", "*SE*"))))
  result_table(tab, cols, title = T("Descriptivos por celda", "Cell descriptives"),
               notes = if (!length(rm_vars)) NULL else T("Medias observadas (sin ajustar).", "Observed (unadjusted) means."))
}

anova_alternatives <- function(options, d, frame, between, covariates, within, Y, T, lang) {
  rows <- list(); notes <- character(0)
  one_between <- length(between) == 1 && !length(covariates) && !length(within)
  one_within <- length(within) == 1 && !length(between) && !length(covariates)
  needs <- function(ok, what) {
    if (!ok) notes <<- c(notes, T(sprintf("%s requiere un \u00fanico factor %s, sin otros factores ni covariables.", what[1], what[2]),
                                  sprintf("%s requires a single %s factor, with no other factors or covariates.", what[1], what[3])))
    ok
  }
  y <- Y[, 1]
  if (isTRUE(options$welch) && needs(one_between, c("La *F* de Welch", "entre-sujetos", "between-subjects"))) {
    w <- stats::oneway.test(y ~ frame[[between]], var.equal = FALSE)
    rows[[length(rows) + 1]] <- data.frame(test = T("*F* de Welch", "Welch's *F*"), stat = unname(w$statistic),
      df = paste0(format_number(w$parameter[1], 0, lang), "; ", format_number(w$parameter[2], 2, lang)), p = w$p.value, es = NA, es_name = "")
  }
  if (isTRUE(options$brown_forsythe) && needs(one_between, c("La *F* de Brown-Forsythe", "entre-sujetos", "between-subjects"))) {
    b <- brown_forsythe_f(y, frame[[between]])
    rows[[length(rows) + 1]] <- data.frame(test = T("*F* de Brown-Forsythe", "Brown-Forsythe *F*"), stat = b$F,
      df = paste0(format_number(b$df1, 0, lang), "; ", format_number(b$df2, 2, lang)), p = b$p, es = NA, es_name = "")
  }
  if (isTRUE(options$kruskal) && needs(one_between, c("Kruskal-Wallis", "entre-sujetos", "between-subjects"))) {
    k <- stats::kruskal.test(y, frame[[between]])
    N <- length(y)
    rows[[length(rows) + 1]] <- data.frame(test = "Kruskal-Wallis (*H*)", stat = unname(k$statistic),
      df = format_number(k$parameter, 0, lang), p = k$p.value, es = unname(k$statistic) / ((N^2 - 1) / (N + 1)), es_name = "\u03b5\u00b2")
  }
  if (isTRUE(options$friedman) && needs(one_within, c("Friedman", "intra-sujetos", "within-subjects"))) {
    f <- stats::friedman.test(Y)
    rows[[length(rows) + 1]] <- data.frame(test = "Friedman (\u03c7\u00b2)", stat = unname(f$statistic),
      df = format_number(f$parameter, 0, lang), p = f$p.value,
      es = unname(f$statistic) / (nrow(Y) * (ncol(Y) - 1)), es_name = T("*W* de Kendall", "Kendall's *W*"))
  }
  out <- list()
  if (length(rows)) {
    tab <- do.call(rbind, rows)
    cols <- list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", T("Estad\u00edstico", "Statistic")),
                 res_col("df", T("*gl*", "*df*"), "text"), res_col("p", "*p*", "p"))
    if (any(!is.na(tab$es))) cols <- c(cols, list(res_col("es_name", T("Tama\u00f1o del efecto", "Effect size"), "text"),
                                                  res_col("es", T("Valor", "Value"), "number_nolead")))
    out[[1]] <- result_table(tab, cols, title = T("Pruebas alternativas", "Alternative tests"),
      notes = if (any(!is.na(tab$es))) T("\u03b5\u00b2 = *H* / ((*n*\u00b2 \u2212 1) / (*n* + 1)); *W* de Kendall = \u03c7\u00b2 / (*n*(*k* \u2212 1)).",
                                         "\u03b5\u00b2 = *H* / ((*n*\u00b2 \u2212 1) / (*n* + 1)); Kendall's *W* = \u03c7\u00b2 / (*n*(*k* \u2212 1))."))
  }
  if (length(notes)) out[[length(out) + 1]] <- note(paste(notes, collapse = " "))
  out
}

anova_posthoc <- function(options, m, d, frame, between, covariates, within, Y, level, ci_title, T, lang) {
  terms <- options$posthoc_terms
  if (!length(terms)) return(list())
  out <- list()
  methods <- c(tukey = isTRUE(options$ph_tukey), bonferroni = isTRUE(options$ph_bonferroni), holm = isTRUE(options$ph_holm),
               scheffe = isTRUE(options$ph_scheffe), none = isTRUE(options$ph_none))
  methods <- names(methods)[methods]
  mname <- c(tukey = "Tukey", bonferroni = "Bonferroni", holm = "Holm", scheffe = "Scheff\u00e9", none = T("sin corregir", "uncorrected"))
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
    if (isTRUE(options$ph_ci)) cols <- c(cols, list(res_col("low", ci_title("low")), res_col("high", ci_title("high"))))
    cols <- c(cols, list(res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer")))
    if (isTRUE(options$ph_d)) cols <- c(cols, list(res_col("d", "*d*")))
    cols <- c(cols, lapply(methods, function(mt) res_col(paste0("p_", mt), paste0("*p*~", mname[[mt]], "~"), "p")))
    notes <- c(T("Diferencias entre medias marginales estimadas.", "Differences between estimated marginal means."),
               if (isTRUE(options$ph_ci)) T(sprintf("IC ajustados por %s.", mname[[methods[1]]]), sprintf("CIs adjusted by %s.", mname[[methods[1]]])),
               if (isTRUE(options$ph_d)) T("*d* = diferencia / DT residual (ra\u00edz de la media de las varianzas residuales de las celdas).",
                                           "*d* = difference / residual SD (square root of the mean residual variance of the cells)."))
    out[[1]] <- result_table(tab, cols, title = T("Comparaciones post hoc", "Post hoc comparisons"), notes = notes)
  }
  one_between <- length(between) == 1 && !length(covariates) && !length(within)
  one_within <- length(within) == 1 && !length(between) && !length(covariates)
  skipped <- character(0)
  if (isTRUE(options$ph_games)) {
    if (one_between) {
      gh <- games_howell(Y[, 1], frame[[between]], level)
      cols <- list(res_col("label", T("Comparaci\u00f3n", "Comparison"), "text"), res_col("est", T("Diferencia", "Difference")),
                   res_col("se", T("*ET*", "*SE*")), res_col("low", ci_title("low")), res_col("high", ci_title("high")),
                   res_col("t", "*t*"), res_col("df", T("*gl*", "*df*")), res_col("p", "*p*", "p"))
      out[[length(out) + 1]] <- result_table(gh, cols, title = T(paste("Games-Howell:", between), paste("Games-Howell:", between)),
        notes = T("Sin suponer varianzas iguales; *p* e IC ajustados.", "Without assuming equal variances; adjusted *p* and CIs."))
    } else skipped <- c(skipped, "Games-Howell")
  }
  if (isTRUE(options$ph_dunn)) {
    if (one_between) {
      dn <- dunn_test(Y[, 1], frame[[between]])
      cols <- list(res_col("label", T("Comparaci\u00f3n", "Comparison"), "text"), res_col("z", "*z*"), res_col("p", "*p*", "p"),
                   res_col("p_bonferroni", "*p*~Bonferroni~", "p"), res_col("p_holm", "*p*~Holm~", "p"))
      out[[length(out) + 1]] <- result_table(dn, cols, title = paste("Dunn:", between),
        notes = T("Rangos promedio, con correcci\u00f3n por empates.", "Mean ranks, with tie correction."))
    } else skipped <- c(skipped, "Dunn")
  }
  if (isTRUE(options$ph_conover)) {
    if (one_within) {
      cv <- conover_friedman(Y, within[[1]]$levels)
      cols <- list(res_col("label", T("Comparaci\u00f3n", "Comparison"), "text"), res_col("t", "*t*"),
                   res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"),
                   res_col("p_bonferroni", "*p*~Bonferroni~", "p"), res_col("p_holm", "*p*~Holm~", "p"))
      out[[length(out) + 1]] <- result_table(cv, cols, title = paste("Durbin-Conover:", within[[1]]$name),
        notes = T("Sobre los rangos de Friedman (Conover, 1999).", "On Friedman ranks (Conover, 1999)."))
    } else skipped <- c(skipped, "Durbin-Conover")
  }
  if (length(skipped)) out[[length(out) + 1]] <- note(T(
    sprintf("%s: solo con un \u00fanico factor (entre-sujetos para Games-Howell y Dunn; intra para Durbin-Conover), sin otros factores ni covariables.", paste(skipped, collapse = ", ")),
    sprintf("%s: only with a single factor (between-subjects for Games-Howell and Dunn; within for Durbin-Conover), with no other factors or covariates.", paste(skipped, collapse = ", "))))
  out
}

anova_simple_effects <- function(options, m, level, ci_title, T, lang) {
  f <- options$se_factor
  mods <- setdiff(options$se_moderators, f)
  if (!length(f) || !length(mods)) return(list())
  out <- list()
  adj <- options$se_adjust
  g <- emm_grid(m, c(f, mods))
  e <- emm_estimates(m, g)
  combos <- g$combos
  modkey <- do.call(paste, c(combos[mods], sep = "\u0001"))
  keys <- unique(modkey)
  flev <- unique(combos[[f]])
  sigma <- sqrt(mean(diag(m$E / m$df_e)))
  se_rows <- list(); pw_rows <- list()
  for (k in keys) {
    idx <- which(modkey == k)
    lab <- combos[idx[1], mods, drop = FALSE]
    # F conjunta del efecto de f en este nivel.
    Cm <- matrix(0, length(idx) - 1, nrow(combos))
    for (i in seq_len(length(idx) - 1)) { Cm[i, idx[i]] <- 1; Cm[i, idx[i + 1]] <- -1 }
    j <- emm_joint(e, Cm)
    se_rows[[length(se_rows) + 1]] <- data.frame(lab, F = j$F, df1 = j$df1, df2 = j$df2, p = j$p, check.names = FALSE,
                                                 stringsAsFactors = FALSE)
    if (isTRUE(options$se_pairwise)) {
      pw <- pairwise_matrix(combos[[f]][idx])
      C <- matrix(0, nrow(pw$C), nrow(combos)); C[, idx] <- pw$C
      r <- emm_contrast(e, C)
      mm <- length(idx)
      crit <- adjust_crit(level, e$df, mm, nrow(C), adj)
      pw_rows[[length(pw_rows) + 1]] <- data.frame(lab[rep(1, nrow(r)), , drop = FALSE], comparison = pw$label, est = r$est,
        se = r$se, low = r$est - crit * r$se, high = r$est + crit * r$se, t = r$t, df = r$df,
        p = adjust_p(r$t, r$df, r$p, mm, adj), d = r$est / sigma, check.names = FALSE, stringsAsFactors = FALSE)
    }
  }
  rep_blank <- function(tab, cols) {
    for (cl in cols) { keep <- tab[[cl]]; tab[[cl]][c(FALSE, keep[-1] == keep[-length(keep)])] <- "" }
    tab
  }
  st <- do.call(rbind, se_rows)
  cols <- c(lapply(mods, function(x) res_col(x, x, "text")),
            list(res_col("F", "*F*"), res_col("df1", T("*gl*~1~", "*df*~1~"), "integer"),
                 res_col("df2", T("*gl*~2~", "*df*~2~"), "integer"), res_col("p", "*p*", "p")))
  out[[1]] <- result_table(st, cols, title = T(sprintf("Efectos simples de %s", f), sprintf("Simple effects of %s", f)),
    notes = T(sprintf("Prueba conjunta de las diferencias entre los niveles de %s en cada nivel de %s, sobre las medias marginales estimadas.",
                      f, paste(mods, collapse = " \u00d7 ")),
              sprintf("Joint test of the differences between the levels of %s at each level of %s, on estimated marginal means.",
                      f, paste(mods, collapse = " \u00d7 "))))
  adj_name <- c(holm = "Holm", bonferroni = "Bonferroni", tukey = "Tukey", none = T("sin corregir", "uncorrected"))[[adj]]
  if (length(pw_rows)) {
    pt <- rep_blank(do.call(rbind, pw_rows), mods)
    cols <- c(lapply(mods, function(x) res_col(x, x, "text")),
              list(res_col("comparison", T("Comparaci\u00f3n", "Comparison"), "text"), res_col("est", T("Diferencia", "Difference")),
                   res_col("se", T("*ET*", "*SE*")), res_col("low", ci_title("low")), res_col("high", ci_title("high")),
                   res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"), res_col("d", "*d*")))
    out[[length(out) + 1]] <- result_table(pt, cols, title = T(sprintf("Comparaciones de %s en cada nivel", f), sprintf("Comparisons of %s at each level", f)),
      notes = T(sprintf("*p* e IC corregidos por %s dentro de cada nivel.", adj_name), sprintf("*p* and CIs corrected by %s within each level.", adj_name)))
  }
  # Contrastes de interacción: diferencias entre niveles de f, comparadas entre
  # niveles del primer moderador (en cada nivel del segundo, si lo hay).
  if (isTRUE(options$se_interaction)) {
    m1 <- mods[1]; m2 <- if (length(mods) > 1) mods[2] else NULL
    l1 <- unique(combos[[m1]])
    fpairs <- utils::combn(length(flev), 2); mpairs <- utils::combn(length(l1), 2)
    outer_keys <- if (is.null(m2)) "" else unique(combos[[m2]])
    rows <- list()
    for (ok in outer_keys) {
      Cs <- list(); labs <- list()
      for (a in seq_len(ncol(fpairs))) for (b in seq_len(ncol(mpairs))) {
        cvec <- rep(0, nrow(combos))
        at <- function(fl, ml) which(combos[[f]] == fl & combos[[m1]] == ml & (if (is.null(m2)) TRUE else combos[[m2]] == ok))
        fi <- flev[fpairs[1, a]]; fj <- flev[fpairs[2, a]]; mk <- l1[mpairs[1, b]]; ml <- l1[mpairs[2, b]]
        cvec[at(fi, mk)] <- 1; cvec[at(fj, mk)] <- -1; cvec[at(fi, ml)] <- -1; cvec[at(fj, ml)] <- 1
        Cs[[length(Cs) + 1]] <- cvec
        labs[[length(labs) + 1]] <- data.frame(diff = paste(fi, "\u2212", fj), between = paste(mk, "\u2212", ml), stringsAsFactors = FALSE)
      }
      C <- do.call(rbind, Cs)
      r <- emm_contrast(e, C)
      padj <- if (adj %in% c("holm", "bonferroni")) stats::p.adjust(r$p, adj) else r$p
      crit <- if (adj %in% c("holm", "bonferroni")) stats::qt(1 - (1 - level) / (2 * nrow(C)), e$df) else stats::qt((1 + level) / 2, e$df)
      row <- cbind(do.call(rbind, labs), data.frame(est = r$est, se = r$se, low = r$est - crit * r$se, high = r$est + crit * r$se,
                                                    t = r$t, df = r$df, p = padj))
      if (!is.null(m2)) row <- cbind(stats::setNames(data.frame(rep(ok, nrow(row)), stringsAsFactors = FALSE), m2), row)
      rows[[length(rows) + 1]] <- row
    }
    it <- do.call(rbind, rows)
    if (!is.null(m2)) it <- rep_blank(it, m2)
    it <- rep_blank(it, "diff")
    cols <- c(if (!is.null(m2)) list(res_col(m2, m2, "text")),
              list(res_col("diff", f, "text"), res_col("between", m1, "text"),
                   res_col("est", T("Estimaci\u00f3n", "Estimate")), res_col("se", T("*ET*", "*SE*")),
                   res_col("low", ci_title("low")), res_col("high", ci_title("high")),
                   res_col("t", "*t*"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")))
    cn <- if (adj %in% c("holm", "bonferroni")) adj_name else T("sin corregir", "uncorrected")
    out[[length(out) + 1]] <- result_table(it, cols, title = T("Contrastes de interacci\u00f3n", "Interaction contrasts"),
      notes = T(sprintf("Diferencia de diferencias: la diferencia entre los niveles de %s indicados se compara entre los dos niveles de %s indicados (el primero menos el segundo). *p* e IC: %s.",
                        f, m1, cn),
                sprintf("Difference of differences: the difference between the indicated levels of %s is compared between the two indicated levels of %s (first minus second). *p* and CIs: %s.",
                        f, m1, cn)))
  }
  out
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
    for (f in fs) df[[f]] <- factor(df[[f]], levels = unique(g$combos[[f]]))
    dodge <- ggplot2::position_dodge(width = if (length(lines)) 0.25 else 0)
    aes_l <- if (length(lines)) ggplot2::aes(x = .data[[x]], y = .data$m, group = .data[[lines]], shape = .data[[lines]],
                                              linetype = .data[[lines]]) else ggplot2::aes(x = .data[[x]], y = .data$m, group = 1)
    p <- ggplot2::ggplot(df, aes_l) + ggplot2::geom_line(position = dodge, linewidth = .5)
    if (options$plot_error != "none") p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high),
                                                                      width = .12, linewidth = .5, position = dodge, linetype = "solid")
    p <- p + ggplot2::geom_point(position = dodge, size = 2.6, fill = "white", stroke = .8) +
      ggplot2::scale_shape_manual(values = c(21, 16, 22, 15, 24, 17)[seq_len(max(1, nlevels(df[[if (length(lines)) lines else x]])))]) +
      ggplot2::labs(x = x, y = T("Media marginal estimada", "Estimated marginal mean"), shape = lines, linetype = lines) + theme_apa()
    if (!length(lines)) p <- p + ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .8)
    if (length(panels)) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[panels]]))
    if (isTRUE(options$plot_y0)) p <- p + ggplot2::expand_limits(y = 0)
    lvl <- format_number(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1, lang)
    note_txt <- switch(options$plot_error,
      ci = T(sprintf("Las barras de error representan el IC %s %%.", lvl), sprintf("Error bars show the %s%% CI.", lvl)),
      se = T("Las barras de error representan \u00b11 error t\u00edpico.", "Error bars show \u00b11 standard error."), none = NULL)
    items[[length(items) + 1]] <- result_plot(p, title = T("Medias marginales estimadas", "Estimated marginal means"),
                                              note = note_txt, width = if (length(panels)) 7 else 5.5)
  }
  if (isTRUE(options$plot_qq)) {
    p <- ggplot2::ggplot(data.frame(r = c(resid)), ggplot2::aes(sample = .data$r)) +
      ggplot2::stat_qq_line(colour = "#b37a00", linewidth = .7) +
      ggplot2::stat_qq(shape = 21, fill = "white", colour = "black", size = 1.6) +
      ggplot2::labs(x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"),
                    y = T("Residuos", "Residuals")) + theme_apa()
    items[[length(items) + 1]] <- result_plot(p, title = T("Gr\u00e1fico Q-Q de los residuos", "Q-Q plot of residuals"), width = 4.5)
  }
  items
}
