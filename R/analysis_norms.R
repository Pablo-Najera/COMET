# Baremos ------------------------------------------------------------------------------------
#
# Tabla de equivalencias entre las puntuaciones directas observadas y las
# puntuaciones derivadas, para puntuaciones ya calculadas o para la
# puntuación total (y de cada subescala) de unos ítems. Se puede separar por
# grupos (un baremo por grupo).
#
# Fórmulas:
# - Percentil: rango percentil del punto medio, 100 (F_menores + f/2) / n,
#   redondeado y limitado a 1–99.
# - Lineal: z = (X − M) / DT (DT con n − 1). Normalizada: z = Φ⁻¹(rango
#   percentil / 100), con el rango sin redondear.
# - T = 50 + 10z; CI = 100 + 15z; eneatipos (equivalen a los estaninos):
#   2z + 5, de 1 a 9; decatipos: 2z + 5,5, de 1 a 10 (redondeados).

analysis_norms <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "norms", menu = "psychometrics", order = 5, title = L("Baremos", "Norms"),
    keywords = kw(c("baremacion", "percentiles", "puntuaciones tipicas", "puntuaciones t", "eneatipos", "decatipos", "estaninos",
                    "cociente intelectual", "normalizacion", "grupo normativo", "rango percentil"),
                  c("norming", "percentiles", "standard scores", "t scores", "stanines", "stens", "iq scores", "normalization",
                    "normative group", "percentile rank")),
    options = list(
      opt_section("variables",
        opt_variables("scores", L("Puntuaciones", "Scores"), measures = c("continuous", "ordinal"), required = FALSE,
                      help = L("Puntuaciones ya calculadas (p. ej., la total de una prueba).",
                               "Already computed scores (e.g., a test total).")),
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal"), required = FALSE,
                      help = L("Alternativa a las puntuaciones: se bareman la suma de los \u00edtems y, si se definen, la de cada subescala.",
                               "Alternative to scores: the sum of the items and, if defined, of each subscale are normed.")),
        opt_variables("group", L("Separar por", "Split by"), measures = c("nominal", "ordinal"), multiple = FALSE, required = FALSE)),
      opt_section("initial",
        opt_choice("method", L("Puntuaciones t\u00edpicas", "Standard scores"),
                   list(linear = L("Lineales", "Linear"), normalized = L("Normalizadas", "Normalized"))),
        psy_subscales_option(L),
        psy_reverse_options(L)[[1]], psy_reverse_options(L)[[2]], psy_reverse_options(L)[[3]],
        opt_report()),
      opt_section("custom", label = L("Puntuaciones derivadas", "Derived scores"),
        opt_checkbox("pct", L("Percentiles", "Percentiles"), TRUE),
        opt_checkbox("z", L("Puntuaciones *z*", "*z* scores"), TRUE),
        opt_checkbox("t", L("Puntuaciones *T*", "*T* scores"), TRUE),
        opt_checkbox("iq", L("Escala CI (100, 15)", "IQ scale (100, 15)"), FALSE),
        opt_checkbox("stanine", L("Eneatipos (estaninos)", "Stanines"), TRUE),
        opt_checkbox("sten", L("Decatipos", "Stens"), FALSE)),
      opt_section("advanced",
        opt_checkbox("desc", L("Descriptivos del grupo normativo", "Normative group descriptives"), TRUE),
        opt_checkbox("freq", L("Frecuencias en la tabla", "Frequencies in the table"), FALSE)),
      opt_section("save",
        opt_checkbox("save", L("Puntuaciones derivadas elegidas", "Chosen derived scores"), FALSE))
    ),
    run = run_norms,
    conditions = list(
      subscales = function(v) length(v$items) > 0 || !length(v$scores),
      reversed = function(v) length(v$items) > 0 || !length(v$scores),
      scale_min = function(v) length(v$items) > 0 || !length(v$scores),
      scale_max = function(v) length(v$items) > 0 || !length(v$scores))
  )
}

# Puntuaciones derivadas de un vector (sin perdidos).
norm_scores <- function(x, method = "linear") {
  n <- length(x)
  vals <- sort(unique(x))
  f <- as.numeric(table(factor(x, levels = vals)))
  below <- cumsum(f) - f
  pr <- 100 * (below + f / 2) / n
  z <- if (method == "normalized") stats::qnorm(pr / 100) else (vals - mean(x)) / stats::sd(x)
  data.frame(value = vals, f = f, pr = pr, pct = pmin(99, pmax(1, round(pr))), z = z, t = round(50 + 10 * z),
             iq = round(100 + 15 * z), stanine = pmin(9, pmax(1, round(2 * z + 5))),
             sten = pmin(10, pmax(1, round(2 * z + 5.5))))
}

run_norms <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  n_all <- nrow(data)
  scores <- list()
  for (v in options$scores) scores[[length(scores) + 1]] <- list(name = v, x = item_scores(data[[v]], ctx$dataset$vars[[v]]), source = v)
  sc <- NULL
  range_txt <- character(0)
  if (length(options$items)) {
    items <- options$items
    if (length(items) < 2) return(results(error_message(T("Elige al menos dos \u00edtems.", "Choose at least two items."))))
    sc <- check_subscales(options$subscales, items, lang)
    if (!is.null(sc$error)) return(results(error_message(sc$error)))
    X <- item_matrix(data, items, ctx$dataset)
    range_txt <- range_notes(X[stats::complete.cases(X), , drop = FALSE], options$scale_min, options$scale_max, options$reversed, lang)
    rng <- scale_range(X, options$scale_min, options$scale_max)
    if (length(options$reversed)) X <- reverse_matrix(X, options$reversed, rng[1], rng[2])
    if (sc$multi) for (su in sc$subs) scores[[length(scores) + 1]] <- list(name = su$name, x = rowSums(X[, su$items, drop = FALSE]),
                                                                          save = save_name(su$name))
    scores[[length(scores) + 1]] <- list(name = T("Total", "Total"), x = rowSums(X), save = "total")
  }
  if (!length(scores)) return(results(note(T("Elige las puntuaciones o los \u00edtems que se bareman.",
                                             "Choose the scores or the items to be normed."))))
  g <- if (length(options$group)) data[[options$group]] else NULL
  glevels <- if (is.null(g)) NA else levels(droplevels(as.factor(g)))
  method <- options$method
  shown <- c(pct = isTRUE(options$pct), z = isTRUE(options$z), t = isTRUE(options$t), iq = isTRUE(options$iq),
             stanine = isTRUE(options$stanine), sten = isTRUE(options$sten))
  shown <- names(shown)[shown]
  titles <- c(pct = T("Percentil", "Percentile"), z = "*z*", t = "*T*", iq = T("CI", "IQ"), stanine = T("Eneatipo", "Stanine"),
              sten = T("Decatipo", "Sten"))
  fmts <- c(pct = "integer", z = "number", t = "integer", iq = "integer", stanine = "integer", sten = "integer")

  out <- list(); desc <- list(); report <- character(0); skipped <- character(0)
  save <- NULL
  saved <- list()
  method_note <- if (method == "linear") T("Puntuaciones t\u00edpicas lineales: *z* = (*X* \u2212 *M*) / *DT*.",
                                           "Linear standard scores: *z* = (*X* \u2212 *M*) / *SD*.")
                 else T("Puntuaciones t\u00edpicas normalizadas: *z* correspondiente al rango percentil en la distribuci\u00f3n normal.",
                        "Normalized standard scores: *z* corresponding to the percentile rank in the normal distribution.")
  derived_note <- c(
    if ("pct" %in% shown) T("Percentil: rango percentil del punto medio, redondeado (entre 1 y 99).",
                            "Percentile: midpoint percentile rank, rounded (between 1 and 99)."),
    if (any(c("t", "iq", "stanine", "sten") %in% shown))
      T(paste0(paste(c(if ("t" %in% shown) "*T* = 50 + 10*z*", if ("iq" %in% shown) "CI = 100 + 15*z*",
                       if ("stanine" %in% shown) "eneatipo = 2*z* + 5 (1\u20139)", if ("sten" %in% shown) paste0("decatipo = 2*z* + ", format_number(5.5, 1, lang), " (1\u201310)")),
                     collapse = "; "), ", redondeados."),
        paste0(paste(c(if ("t" %in% shown) "*T* = 50 + 10*z*", if ("iq" %in% shown) "IQ = 100 + 15*z*",
                       if ("stanine" %in% shown) "stanine = 2*z* + 5 (1\u20139)", if ("sten" %in% shown) "sten = 2*z* + 5.5 (1\u201310)"),
                     collapse = "; "), ", rounded.")))

  for (sco in scores) {
    vals_all <- list()
    for (gl in glevels) {
      sel <- !is.na(sco$x) & (if (is.na(gl)) TRUE else (!is.na(g) & as.character(g) == gl))
      x <- sco$x[sel]
      gname <- if (is.na(gl)) "" else gl
      if (length(x) < 2) {
        skipped <- c(skipped, paste0(sco$name, if (nzchar(gname)) paste0(" (", options$group, " = ", gname, ")")))
        next
      }
      sh <- desc_shape(x)
      desc[[length(desc) + 1]] <- data.frame(score = sco$name, group = gname, n = length(x), mean = mean(x), sd = stats::sd(x),
                                             min = min(x), max = max(x), skew = sh$skew, kurt = sh$kurt, stringsAsFactors = FALSE)
      nt <- norm_scores(x, method)
      vals_all[[length(vals_all) + 1]] <- list(sel = sel, x = x, table = nt)
      if (length(shown)) {
        tab <- nt
        attr(tab, "values") <- nt
        cols <- c(list(res_col("value", T("Puntuaci\u00f3n directa", "Raw score"), "number")),
                  if (isTRUE(options$freq)) list(res_col("f", "*f*", "integer")),
                  lapply(shown, function(k) res_col(k, titles[[k]], fmts[[k]])))
        if (all(nt$value == round(nt$value))) cols[[1]]$format <- "integer"
        out[[length(out) + 1]] <- result_table(tab, cols,
          title = paste0(T("Baremo: ", "Norms: "), sco$name, if (nzchar(gname)) paste0(" (", options$group, " = ", gname, ")")),
          notes = c(T(sprintf("*n* = %d; *M* = %s; *DT* = %s.", length(x), fnum(mean(x)), fnum(stats::sd(x))),
                      sprintf("*n* = %d; *M* = %s; *SD* = %s.", length(x), fnum(mean(x)), fnum(stats::sd(x)))),
                    if (any(c("z", "t", "iq", "stanine", "sten") %in% shown)) method_note, derived_note))
      }
      report <- c(report, paste0(sco$name, if (nzchar(gname)) paste0(" (", gname, ")"), ": *n* = ", length(x), ", *M* = ", fnum(mean(x)),
                                 T(", *DT* = ", ", *SD* = "), fnum(stats::sd(x)), "."))
    }
    # Puntuaciones derivadas de cada caso (en su grupo).
    if (isTRUE(options$save) && length(vals_all)) {
      for (k in shown) {
        v <- rep(NA_real_, n_all)
        for (va in vals_all) v[va$sel] <- va$table[[k]][match(va$x, va$table$value)]
        prefix <- c(pct = "pc_", z = "z_", t = "T_", iq = "ci_", stanine = "en_", sten = "dec_")[[k]]
        lab <- paste0(gsub("[*]", "", titles[[k]]), T(" de ", " of "), sco$name)
        if (!is.null(sco$source)) save[[paste0(prefix, sco$source)]] <- list(values = v, measure = "continuous", label = lab,
                                                                          source = sco$source, prefix = prefix)
        else save[[paste0(prefix, sco$save)]] <- list(values = v, measure = "continuous", label = lab)
      }
    }
  }
  if (isTRUE(options$desc) && length(desc)) {
    dt <- do.call(rbind, desc)
    dt$score[c(FALSE, dt$score[-1] == dt$score[-nrow(dt)])] <- ""
    attr(dt, "values") <- dt
    cols <- c(list(res_col("score", T("Puntuaci\u00f3n", "Score"), "text")),
              if (!is.null(g)) list(res_col("group", options$group, "text")),
              list(res_col("n", "*n*", "integer"), res_col("mean", "*M*", "number"), res_col("sd", T("*DT*", "*SD*"), "number"),
                   res_col("min", T("M\u00edn.", "Min."), "number"), res_col("max", T("M\u00e1x.", "Max."), "number"),
                   res_col("skew", T("Asimetr\u00eda", "Skewness"), "number"), res_col("kurt", T("Curtosis", "Kurtosis"), "number")))
    out <- c(list(result_table(dt, cols, title = T("Descriptivos del grupo normativo", "Normative group descriptives"),
                               notes = c(subscale_note_norms(sc, lang),
                                         if (length(options$items) && length(options$reversed))
                                           T(paste0("\u00cdtems invertidos: ", paste(options$reversed, collapse = ", "), "."),
                                             paste0("Reversed items: ", paste(options$reversed, collapse = ", "), ".")),
                                         range_txt,
                                         if (length(options$items)) T("Puntuaciones de los \u00edtems: suma, con los casos que responden a todos los \u00edtems de la escala.",
                                                                      "Item scores: sum, with cases answering every item of the scale.")))),
             out)
  }
  # Las puntuaciones (o los grupos) con menos de dos casos no se bareman.
  if (!length(desc)) return(results(error_message(T(
    "No hay casos suficientes: cada baremo necesita al menos dos casos con puntuaci\u00f3n.",
    "Not enough cases: each norm table needs at least two cases with a score."))))
  if (length(skipped)) out[[length(out) + 1]] <- note(T(
    paste0("Sin baremo por tener menos de dos casos: ", paste(skipped, collapse = "; "), "."),
    paste0("No norms for fewer than two cases: ", paste(skipped, collapse = "; "), ".")))
  out[[length(out) + 1]] <- apa_report(report)
  if (!length(shown)) out <- c(out, list(note(T("Elige alguna puntuaci\u00f3n derivada.", "Choose some derived score."))))
  do.call(results, c(out, list(save = save)))
}

subscale_note_norms <- function(sc, lang) {
  if (is.null(sc) || !sc$multi) return(NULL)
  T <- function(es, en) if (lang == "es") es else en
  paste0(T("Subescalas: ", "Subscales: "), paste(vapply(sc$subs, function(s) paste0(s$name, " (", paste(s$items, collapse = ", "), ")"), ""),
                                                 collapse = "; "), ".")
}
