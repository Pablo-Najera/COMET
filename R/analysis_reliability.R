# Análisis de fiabilidad -----------------------------------------------------------------
#
# Coeficientes de consistencia interna de una escala o de cada subescala y
# del total (con α estratificado), y estadísticos de los ítems dentro de su
# (sub)escala. Las fórmulas están en psychometrics.R.

analysis_reliability <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "reliability", menu = "psychometrics", order = 4,
    title = L("An\u00e1lisis de fiabilidad", "Reliability analysis"),
    keywords = kw(c("alfa de cronbach", "omega de mcdonald", "consistencia interna", "kr-20", "dos mitades", "spearman-brown",
                    "guttman", "lambda 2", "lambda 6", "alfa ordinal", "alfa estratificado", "correlacion item-total",
                    "si se elimina el item", "subescalas"),
                  c("cronbach's alpha", "mcdonald's omega", "internal consistency", "kr-20", "split-half", "spearman-brown",
                    "guttman", "lambda 2", "lambda 6", "ordinal alpha", "stratified alpha", "item-total correlation",
                    "if item dropped", "subscales")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal"))),
      opt_section("initial",
        psy_subscales_option(L),
        psy_reverse_options(L)[[1]], psy_reverse_options(L)[[2]], psy_reverse_options(L)[[3]],
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("custom", label = L("Coeficientes", "Coefficients"), open = TRUE,
        opt_checkbox("alpha", L("\u03b1 de Cronbach", "Cronbach's \u03b1"), TRUE),
        opt_checkbox("alpha_ci", L("IC de \u03b1 (Feldt)", "CI for \u03b1 (Feldt)"), TRUE),
        opt_checkbox("omega", L("\u03c9 de McDonald", "McDonald's \u03c9"), TRUE),
        opt_checkbox("alpha_ord", L("\u03b1 ordinal", "Ordinal \u03b1"), FALSE),
        opt_checkbox("kr20", L("KR-20 (\u00edtems dicot\u00f3micos)", "KR-20 (dichotomous items)"), FALSE),
        opt_checkbox("lambda2", L("\u03bb~2~ de Guttman", "Guttman's \u03bb~2~"), FALSE),
        opt_checkbox("lambda6", L("\u03bb~6~ de Guttman", "Guttman's \u03bb~6~"), FALSE),
        opt_checkbox("split", L("Dos mitades", "Split-half"), FALSE),
        opt_checkbox("mean_r", L("Correlaci\u00f3n media entre \u00edtems", "Mean inter-item correlation"), FALSE),
        opt_checkbox("scale_desc", L("Media y DT de la puntuaci\u00f3n", "Mean and SD of the score"), FALSE)),
      opt_section("custom", label = L("Estad\u00edsticos de los \u00edtems", "Item statistics"),
        opt_checkbox("item_desc", L("Media y desviaci\u00f3n t\u00edpica", "Mean and standard deviation"), TRUE),
        opt_checkbox("item_rest", L("Correlaci\u00f3n \u00edtem-resto", "Item-rest correlation"), TRUE),
        opt_checkbox("alpha_drop", L("\u03b1 si se elimina el \u00edtem", "\u03b1 if item dropped"), TRUE),
        opt_checkbox("omega_drop", L("\u03c9 si se elimina el \u00edtem", "\u03c9 if item dropped"), FALSE))
    ),
    run = run_reliability
  )
}

run_reliability <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = FALSE) format_number(x, d, lang, leading_zero = lead)
  items <- options$items
  if (length(items) < 2) return(results(error_message(T("Elige al menos dos \u00edtems.", "Choose at least two items."))))
  sc <- check_subscales(options$subscales, items, lang)
  if (!is.null(sc$error)) return(results(error_message(sc$error)))
  level <- options$ci_level / 100
  lvl_txt <- format_number(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1, lang)

  X <- item_matrix(data, items, ctx$dataset)
  cc <- stats::complete.cases(X)
  X <- X[cc, , drop = FALSE]
  n <- nrow(X)
  if (n < 3) return(results(error_message(T("No hay suficientes casos completos.", "There are not enough complete cases."))))
  rng <- scale_range(X, options$scale_min, options$scale_max)
  if (length(options$reversed)) X <- reverse_items(X, options$reversed, rng[1], rng[2])
  dich <- all(X %in% c(0, 1))
  if (any(apply(X, 2, stats::sd) == 0))
    return(results(error_message(T("Alg\u00fan \u00edtem no var\u00eda (todas las respuestas son iguales).",
                                   "Some item has no variance (all responses are equal)."))))

  # Coeficientes por (sub)escala --------------------------------------------------------
  scales <- lapply(sc$subs, function(su) list(name = if (sc$multi) paste0(su$name, " (", su$letter, ")") else T("Escala", "Scale"),
                                              items = su$items))
  if (sc$multi) scales[[length(scales) + 1]] <- list(name = T("Total", "Total"), items = items, total = TRUE)
  ord_fail <- FALSE
  rows <- lapply(scales, function(sl) {
    Xs <- X[, sl$items, drop = FALSE]
    S <- stats::cov(Xs)
    k <- ncol(Xs)
    tot <- rowSums(Xs)
    a <- rel_alpha(S)
    ci <- feldt_ci(a, n, k, level)
    sp <- if (k >= 2) rel_split(Xs) else c(r = NA, sb = NA, guttman = NA)
    ao <- if (isTRUE(options$alpha_ord)) rel_alpha_ordinal(Xs) else NA_real_
    if (isTRUE(options$alpha_ord) && is.na(ao)) ord_fail <<- TRUE
    strat <- NA_real_
    if (isTRUE(sl$total)) {
      err <- sum(vapply(sc$subs, function(su) {
        Ss <- stats::cov(X[, su$items, drop = FALSE])
        sum(Ss) * (1 - rel_alpha(Ss))
      }, 0))
      strat <- 1 - err / sum(S)
    }
    data.frame(scale = sl$name, k = k, mean = mean(tot), sd = stats::sd(tot), alpha = a, low = ci[1], high = ci[2],
               omega = if (isTRUE(options$omega) && !isTRUE(sl$total)) rel_omega(Xs) else NA_real_,
               alpha_ord = ao, kr20 = if (dich) a else NA_real_,
               lambda2 = rel_lambda2(S), lambda6 = rel_lambda6(S), split_r = sp[["r"]], split_sb = sp[["sb"]],
               split_g = sp[["guttman"]], mean_r = rel_mean_r(Xs), strat = strat, stringsAsFactors = FALSE)
  })
  rt <- do.call(rbind, rows)
  rt$alpha_txt <- lapply(seq_len(nrow(rt)), function(i)
    format_est_ci(rt$alpha[i], if (isTRUE(options$alpha_ci)) rt$low[i] else NA, if (isTRUE(options$alpha_ci)) rt$high[i] else NA,
                  s$decimals, lang, leading_zero = FALSE))
  show_kr20 <- isTRUE(options$kr20) && dich
  cols <- c(list(res_col("scale", T("Escala", "Scale"), "text"), res_col("k", T("\u00cdtems", "Items"), "integer")),
            if (isTRUE(options$scale_desc)) list(res_col("mean", "*M*", "number"), res_col("sd", T("*DT*", "*SD*"), "number")),
            if (isTRUE(options$alpha)) list(res_col("alpha_txt", if (isTRUE(options$alpha_ci)) T(sprintf("\u03b1 [IC %s %%]", lvl_txt), sprintf("\u03b1 [%s%% CI]", lvl_txt)) else "\u03b1", "number")),
            if (sc$multi && isTRUE(options$alpha)) list(res_col("strat", T("\u03b1 estratificado", "Stratified \u03b1"), "number_nolead")),
            if (isTRUE(options$omega)) list(res_col("omega", "\u03c9", "number_nolead")),
            if (isTRUE(options$alpha_ord)) list(res_col("alpha_ord", T("\u03b1 ordinal", "Ordinal \u03b1"), "number_nolead")),
            if (show_kr20) list(res_col("kr20", "KR-20", "number_nolead")),
            if (isTRUE(options$lambda2)) list(res_col("lambda2", "\u03bb~2~", "number_nolead")),
            if (isTRUE(options$lambda6)) list(res_col("lambda6", "\u03bb~6~", "number_nolead")),
            if (isTRUE(options$split)) list(res_col("split_r", T("*r* entre mitades", "*r* between halves"), "number_nolead"),
                                            res_col("split_sb", "Spearman-Brown", "number_nolead"),
                                            res_col("split_g", "Guttman", "number_nolead")),
            if (isTRUE(options$mean_r)) list(res_col("mean_r", T("*r* media", "Mean *r*"), "number_nolead")))
  attr(rt, "values") <- rt
  out <- list()
  if (length(cols) > 2) {
    out[[length(out) + 1]] <- result_table(rt, cols, title = T("Coeficientes de fiabilidad", "Reliability coefficients"), notes = c(
      T(sprintf("*N* = %d.", n), sprintf("*N* = %d.", n)),
      if (any(!cc)) T(sprintf("Se excluyen %d casos con alg\u00fan valor perdido.", sum(!cc)), sprintf("%d cases with any missing value are excluded.", sum(!cc))),
      if (length(options$reversed)) T(paste0("\u00cdtems invertidos: ", paste(options$reversed, collapse = ", "), "."),
                                      paste0("Reversed items: ", paste(options$reversed, collapse = ", "), ".")),
      if (isTRUE(options$alpha) && isTRUE(options$alpha_ci)) T("IC de Feldt.", "Feldt CI."),
      if (isTRUE(options$omega)) T("\u03c9 total de un modelo de un factor (minres).", "Total \u03c9 from a one-factor model (minres)."),
      if (isTRUE(options$omega) && any(rt$k[!grepl("^Total$", rt$scale)] < 3))
        T("\u03c9 necesita al menos tres \u00edtems en la escala.", "\u03c9 needs at least three items in the scale."),
      if (isTRUE(options$omega) && sc$multi) T(paste("No se da \u03c9 del total, porque con subescalas requiere un modelo multidimensional",
                                                     "(v\u00e9ase An\u00e1lisis factorial)."),
                                               paste("\u03c9 is not given for the total, since with subscales it requires a multidimensional model",
                                                     "(see Factor analysis).")),
      if (sc$multi && isTRUE(options$alpha)) T("\u03b1 estratificado: combina el \u03b1 de cada subescala.", "Stratified \u03b1: combines the \u03b1 of each subscale."),
      if (isTRUE(options$alpha_ord)) T("\u03b1 ordinal: con la matriz de correlaciones polic\u00f3ricas.", "Ordinal \u03b1: with the polychoric correlation matrix."),
      if (ord_fail) T("No se pudieron estimar las correlaciones polic\u00f3ricas en alguna escala.", "Polychoric correlations could not be estimated for some scale."),
      if (isTRUE(options$kr20) && !dich) T("KR-20 solo se calcula con \u00edtems dicot\u00f3micos (0/1).", "KR-20 is only computed with dichotomous (0/1) items."),
      if (show_kr20) T("Con \u00edtems dicot\u00f3micos, KR-20 coincide con \u03b1.", "With dichotomous items, KR-20 equals \u03b1."),
      if (isTRUE(options$split)) T("Dos mitades: \u00edtems impares y pares.", "Split-half: odd and even items.")
    ))
  }

  # Estadísticos de los ítems ----------------------------------------------------------------
  st <- data.frame(item = item_label(items, sc), mean = colMeans(X), sd = apply(X, 2, stats::sd),
                   rest = NA_real_, adrop = NA_real_, odrop = NA_real_, stringsAsFactors = FALSE)
  rownames(st) <- items
  for (su in sc$subs) {
    Xs <- X[, su$items, drop = FALSE]
    st[su$items, "rest"] <- item_rest(Xs)
    st[su$items, "adrop"] <- alpha_drop(stats::cov(Xs))
    if (isTRUE(options$omega_drop)) st[su$items, "odrop"] <- omega_drop(Xs)
  }
  icols <- c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
             if (isTRUE(options$item_desc)) list(res_col("mean", "*M*", "number"), res_col("sd", T("*DT*", "*SD*"), "number")),
             if (isTRUE(options$item_rest)) list(res_col("rest", T("*r* \u00edtem-resto", "Item-rest *r*"), "number_nolead")),
             if (isTRUE(options$alpha_drop)) list(res_col("adrop", T("\u03b1 si se elimina", "\u03b1 if dropped"), "number_nolead")),
             if (isTRUE(options$omega_drop)) list(res_col("odrop", T("\u03c9 si se elimina", "\u03c9 if dropped"), "number_nolead")))
  if (length(icols) > 1) {
    attr(st, "values") <- st
    out[[length(out) + 1]] <- result_table(st, icols, title = T("Estad\u00edsticos de los \u00edtems", "Item statistics"), notes = c(
      subscale_note(sc, lang),
      if (sc$multi && (isTRUE(options$item_rest) || isTRUE(options$alpha_drop) || isTRUE(options$omega_drop)))
        T("La correlaci\u00f3n \u00edtem-resto y los coeficientes si se elimina el \u00edtem se calculan dentro de su subescala.",
          "Item-rest correlations and coefficients if the item is dropped are computed within its subscale."),
      if (isTRUE(options$omega_drop) && any(vapply(sc$subs, function(su) length(su$items) <= 3, TRUE)))
        T("\u03c9 si se elimina necesita al menos cuatro \u00edtems en la escala.", "\u03c9 if dropped needs at least four items in the scale.")
    ))
  }

  # Informe APA
  report <- vapply(seq_len(nrow(rt)), function(i) {
    parts <- c(if (isTRUE(options$alpha)) paste0("\u03b1 = ", fnum(rt$alpha[i]),
                 if (isTRUE(options$alpha_ci)) paste0(", ", T(paste0("IC ", lvl_txt, " % "), paste0(lvl_txt, "% CI ")),
                                                      format_ci(rt$low[i], rt$high[i], s$decimals, lang, leading_zero = FALSE))),
               if (isTRUE(options$omega) && !is.na(rt$omega[i])) paste0("\u03c9 = ", fnum(rt$omega[i])),
               if (sc$multi && !is.na(rt$strat[i]) && isTRUE(options$alpha)) paste0(T("\u03b1 estratificado = ", "stratified \u03b1 = "), fnum(rt$strat[i])))
    if (!length(parts)) return("")
    paste0(if (sc$multi) paste0(sub(" \\([a-z]\\)$", "", rt$scale[i]), " (", T("*k* = ", "*k* = "), rt$k[i], "): ")
           else paste0(T("Fiabilidad de la escala (*k* = ", "Scale reliability (*k* = "), rt$k[i], "): "),
           paste(parts, collapse = "; "), ".")
  }, "")
  out[[length(out) + 1]] <- apa_report(report[nzchar(report)])
  if (!length(out) || all(vapply(out, is.null, TRUE)))
    out <- list(note(T("Elige alg\u00fan coeficiente o estad\u00edstico.", "Choose some coefficient or statistic.")))
  do.call(results, out)
}
