# Análisis factorial (exploratorio y confirmatorio) --------------------------------------------
#
# Un único análisis con lavaan: el exploratorio se estima con bloques efa()
# (rotación con GPArotation) y el confirmatorio con el modelo definido con el
# control de factores e ítems o con sintaxis de lavaan. Los dos comparten la
# entrada, los estimadores, las correlaciones entre errores y la salida.
#
# Estimadores: ML, MLR, ULS, ULSM, ULSMV, WLS, WLSM, WLSMV. Automático: ML con
# ítems cuantitativos; ULSMV (ULS con correcciones robustas) si alguno es
# ordinal, con correlaciones policóricas. Los índices de calidad de las
# puntuaciones y de fiabilidad están en factor_indices.R.

analysis_factor <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "factor", menu = "psychometrics", order = 3,
    title = L("An\u00e1lisis factorial", "Factor analysis"),
    keywords = kw(c("exploratorio", "confirmatorio", "afe", "afc", "cargas factoriales", "kmo", "bartlett", "rotacion", "oblimin",
                    "geomin", "promax", "varimax", "target", "procrustes", "indices de modificacion", "fdi", "determinacion",
                    "omega", "orion", "estructura interna", "validez", "lavaan", "cfi", "rmsea", "srmr", "gfi", "haberman",
                    "puntuaciones factoriales"),
                  c("exploratory", "confirmatory", "efa", "cfa", "factor loadings", "kmo", "bartlett", "rotation", "oblimin",
                    "geomin", "promax", "varimax", "target", "procrustes", "modification indices", "fdi", "determinacy",
                    "omega", "orion", "internal structure", "validity", "lavaan", "cfi", "rmsea", "srmr", "gfi", "haberman",
                    "factor scores")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal"))),
      opt_section("initial",
        opt_choice("model", L("Tipo de an\u00e1lisis", "Type of analysis"),
                   list(efa = L("Exploratorio (AFE)", "Exploratory (EFA)"), cfa = L("Confirmatorio (AFC)", "Confirmatory (CFA)"))),
        opt_number("n_factors", L("N\u00famero de factores (AFE)", "Number of factors (EFA)"), 1, min = 1, max = 20, step = 1),
        opt_subscales("factors", L("Factores y sus \u00edtems (AFC y rotaci\u00f3n target)", "Factors and their items (CFA and target rotation)"),
                      of = "items", add_label = L("A\u00f1adir factor", "Add factor"),
                      help = L(paste("En el AFC, el modelo: cada factor con sus \u00edtems. En el AFE con rotaci\u00f3n target o Procrustes,",
                                     "la matriz objetivo: cada \u00edtem deber\u00eda cargar en su factor y no en los dem\u00e1s."),
                               paste("In CFA, the model: each factor with its items. In EFA with target or Procrustes rotation,",
                                     "the target matrix: each item should load on its factor and not on the others."))),
        opt_text("syntax", L("Sintaxis de lavaan (AFC, opcional)", "lavaan syntax (CFA, optional)"), rows = 4,
                 placeholder = L("F1 =~ item1 + item2 + item3", "F1 =~ item1 + item2 + item3"),
                 help = L(paste("Si se escribe, sustituye a los factores definidos arriba. Se aplica al salir del cuadro o con Ctrl + Intro.",
                                "Usa los nombres de las variables."),
                          paste("If written, it replaces the factors defined above. It is applied on leaving the box or with Ctrl + Enter.",
                                "Use the variable names."))),
        opt_choice("estimator", L("Estimador", "Estimator"),
                   list(auto = L("Autom\u00e1tico", "Automatic"), ML = "ML", MLR = "MLR", ULS = "ULS", ULSM = "ULSM", ULSMV = "ULSMV",
                        WLS = "WLS", WLSM = "WLSM", WLSMV = "WLSMV"),
                   help = L("Autom\u00e1tico: ML con \u00edtems cuantitativos; ULSMV (correlaciones polic\u00f3ricas) si alguno es ordinal.",
                            "Automatic: ML with quantitative items; ULSMV (polychoric correlations) if any is ordinal.")),
        opt_choice("missing", L("Valores perdidos", "Missing values"),
                   list(listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"),
                        fiml = L("M\u00e1xima verosimilitud con informaci\u00f3n completa (ML y MLR)", "Full-information maximum likelihood (ML and MLR)"))),
        opt_pick("error_cors", L("Correlaciones entre errores", "Error correlations"), of = "items",
                 choices = function(values) {
                   v <- as.character(values$items)
                   if (length(v) < 2) return(character(0))
                   cb <- utils::combn(v, 2)
                   paste(cb[1, ], cb[2, ], sep = " \u2013 ")
                 }, placeholder = L("Parejas de \u00edtems\u2026", "Pairs of items\u2026")),
        opt_report()),
      opt_section("custom", label = L("Rotaci\u00f3n (AFE)", "Rotation (EFA)"),
        opt_choice("rotation", L("Rotaci\u00f3n", "Rotation"),
                   list(oblimin = L("Oblimin (cuartim\u00edn)", "Oblimin (quartimin)"), geomin = L("Geom\u00edn", "Geomin"),
                        promax = "Promax", target = L("Target (parcialmente especificada)", "Target (partially specified)"),
                        procrustes = "Procrustes",
                        varimax = L("(Varimax)", "(Varimax)"), quartimax = L("(Cuartimax)", "(Quartimax)"),
                        geomin_orth = L("(Geom\u00edn ortogonal)", "(Orthogonal geomin)"),
                        target_orth = L("(Target ortogonal)", "(Orthogonal target)"),
                        procrustes_orth = L("(Procrustes ortogonal)", "(Orthogonal Procrustes)"),
                        none = L("Sin rotar", "Unrotated")),
                   help = L("Primero las oblicuas; entre par\u00e9ntesis, las ortogonales.", "Oblique first; orthogonal ones in parentheses."))),
      opt_section("custom", label = L("Resultados", "Results"), open = TRUE,
        opt_group(L("Adecuaci\u00f3n de los datos", "Data adequacy"),
          opt_checkbox("kmo", L("KMO global", "Overall KMO"), TRUE),
          opt_checkbox("kmo_items", L("KMO de cada \u00edtem", "KMO of each item"), FALSE),
          opt_checkbox("bartlett", L("Prueba de esfericidad de Bartlett", "Bartlett's test of sphericity"), TRUE)),
        opt_group(L("Ajuste", "Fit"),
          opt_checkbox("fit", L("\u00cdndices de ajuste (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)", "Fit indices (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)"), TRUE),
          opt_checkbox("usrmr", L("SRMR insesgado (con IC)", "Unbiased SRMR (with CI)"), FALSE),
          opt_checkbox("fit_trad", L("\u00cdndices tradicionales (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)", "Traditional indices (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)"), FALSE),
          opt_checkbox("fit_info", L("AIC y BIC (ML y MLR)", "AIC and BIC (ML and MLR)"), FALSE),
          opt_checkbox("residuals", L("Correlaciones residuales", "Residual correlations"), FALSE),
          opt_checkbox("mod_indices", L("\u00cdndices de modificaci\u00f3n (los 10 mayores)", "Modification indices (top 10)"), FALSE)),
        opt_group(L("Soluci\u00f3n", "Solution"),
          opt_checkbox("variance", L("Varianza explicada", "Explained variance"), TRUE),
          opt_checkbox("color", L("Colorear las cargas", "Colour the loadings"), FALSE),
          opt_checkbox("unstd", L("Soluci\u00f3n sin estandarizar", "Unstandardized solution"), FALSE),
          opt_checkbox("factor_cor", L("Correlaciones entre factores", "Factor correlations"), TRUE),
          opt_checkbox("simplicity", L("\u00cdndice de simplicidad de Bentler (AFE)", "Bentler's simplicity index (EFA)"), FALSE))),
      opt_section("custom", label = L("Fiabilidad y puntuaciones", "Reliability and scores"),
        opt_checkbox("rel_alpha", L("\u03b1 de Cronbach", "Cronbach's \u03b1"), TRUE),
        opt_checkbox("rel_omega", L("\u03c9 de McDonald", "McDonald's \u03c9"), TRUE),
        opt_checkbox("rel_h", L("*H* de Hancock y Mueller", "Hancock and Mueller's *H*"), TRUE),
        opt_checkbox("rel_fdi", L("FDI\u00b2 (ORION)", "FDI\u00b2 (ORION)"), TRUE),
        opt_checkbox("rel_sr", L("SR (sensitivity ratio)", "SR (sensitivity ratio)"), FALSE),
        opt_checkbox("rel_eptd", L("EPTD (% esperado de diferencias verdaderas)", "EPTD (expected % of true differences)"), FALSE),
        opt_checkbox("haberman", L("Valor a\u00f1adido de las subpuntuaciones (Haberman; AFC)", "Added value of subscores (Haberman; CFA)"), FALSE)),
      opt_section("save",
        opt_checkbox("save_scores", L("Puntuaciones factoriales", "Factor scores"), FALSE),
        opt_choice("score_method", L("M\u00e9todo de las puntuaciones", "Score method"),
                   list(regression = L("Regresi\u00f3n", "Regression"), bartlett = "Bartlett")))
    ),
    run = run_factor
  )
}

# Preparación y estimación --------------------------------------------------------------------

fa_estimator <- function(est, any_ordinal) {
  if (est == "auto") est <- if (any_ordinal) "ULSMV" else "ML"
  est
}

fa_rotation <- function(rot) {
  switch(rot,
    oblimin = list(rotation = "oblimin", orthogonal = FALSE), geomin = list(rotation = "geomin", orthogonal = FALSE),
    promax = list(rotation = "promax", orthogonal = FALSE), target = list(rotation = "pst", orthogonal = FALSE),
    procrustes = list(rotation = "target", orthogonal = FALSE), varimax = list(rotation = "varimax", orthogonal = TRUE),
    quartimax = list(rotation = "quartimax", orthogonal = TRUE), geomin_orth = list(rotation = "geomin", orthogonal = TRUE),
    target_orth = list(rotation = "pst", orthogonal = TRUE), procrustes_orth = list(rotation = "target", orthogonal = TRUE),
    none = list(rotation = "none", orthogonal = TRUE))
}

# Sintaxis del modelo con alias (v1, v2... y F1, F2...).
fa_syntax <- function(model, alias, k, groups, errors) {
  lines <- if (model == "efa") {
    paste0(paste0('efa("efa")*F', seq_len(k), collapse = " + "), " =~ ", paste(alias, collapse = " + "))
  } else {
    vapply(seq_along(groups), function(f) paste0("F", f, " =~ ", paste(alias[groups[[f]]], collapse = " + ")), "")
  }
  c(lines, if (nrow(errors)) paste(alias[errors[, 1]], "~~", alias[errors[, 2]]))
}

fa_fit <- function(syntax, data, estimator, ordered, missing, rot = NULL, target = NULL) {
  args <- list(model = syntax, data = data, estimator = estimator)
  if (length(ordered)) args$ordered <- ordered
  if (missing == "fiml") args$missing <- "ml"
  if (!is.null(rot)) {
    args$rotation <- rot$rotation
    ra <- list(orthogonal = rot$orthogonal)
    if (!is.null(target)) ra$target <- target
    args$rotation.args <- ra
  }
  warns <- character(0)
  fit <- withCallingHandlers(do.call(lavaan::cfa, args), warning = function(w) {
    warns <<- c(warns, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(fit = fit, warnings = warns)
}

# Extrae de lavaan lo que necesita la salida, como matrices con los nombres
# de los ítems y de los factores.
fa_extract <- function(fit, item_names, factor_names) {
  std <- lavaan::lavInspect(fit, "std")
  est <- lavaan::lavInspect(fit, "est")
  Ls <- unclass(std$lambda); Lu <- unclass(est$lambda)
  Phi <- unclass(std$psi); Theta <- unclass(std$theta)
  ov <- rownames(Ls)
  # Factores con la mayoría de las cargas positivas.
  sgn <- ifelse(colSums(Ls) < 0, -1, 1)
  Ls <- sweep(Ls, 2, sgn, "*"); Lu <- sweep(Lu, 2, sgn, "*")
  Phi <- Phi * outer(sgn, sgn)
  Phi_u <- unclass(est$psi) * outer(sgn, sgn); Theta_u <- unclass(est$theta)
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)
  list(L = Ls, Lu = Lu, Phi = Phi, Theta = Theta, Phi_u = Phi_u, Theta_u = Theta_u, sign = sgn, ov = ov, items = item_names[match(ov, names(item_names))],
       factors = factor_names, pe = pe, fm = lavaan::fitMeasures(fit), n = lavaan::lavInspect(fit, "nobs"),
       S = unclass(lavaan::lavInspect(fit, "sampstat")$cov), implied = unclass(lavaan::lavInspect(fit, "implied")$cov),
       converged = lavaan::lavInspect(fit, "converged"), case_idx = lavaan::lavInspect(fit, "case.idx"))
}

# Ejecución -----------------------------------------------------------------------------------

run_factor <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) format_number(x, d, lang, leading_zero = lead)
  if (!requireNamespace("lavaan", quietly = TRUE))
    return(results(error_message(T("El an\u00e1lisis factorial necesita el paquete lavaan: install.packages(\"lavaan\").",
                                   "Factor analysis needs the lavaan package: install.packages(\"lavaan\")."))))
  items <- options$items
  if (length(items) < 3) return(results(error_message(T("Elige al menos tres \u00edtems.", "Choose at least three items."))))
  model <- options$model
  ds <- ctx$dataset
  ordinal <- items[vapply(items, function(v) is.factor(data[[v]]), TRUE)]
  estimator <- fa_estimator(options$estimator, length(ordinal) > 0)
  categorical <- estimator %in% c("ULS", "ULSM", "ULSMV", "WLS", "WLSM", "WLSMV") && length(ordinal) > 0
  notes_pre <- character(0)
  if (length(ordinal) && !categorical)
    notes_pre <- c(notes_pre, T("Con este estimador, los \u00edtems ordinales se tratan como cuantitativos.",
                                "With this estimator, ordinal items are treated as quantitative."))
  X <- as.data.frame(item_matrix(data, items, ds))
  alias <- paste0("v", seq_along(items)); names(alias) <- items
  names(X) <- alias
  if (options$missing == "listwise" || categorical || !estimator %in% c("ML", "MLR")) {
    if (options$missing == "fiml" && !(estimator %in% c("ML", "MLR") && !categorical))
      notes_pre <- c(notes_pre, T("FIML solo est\u00e1 disponible con ML y MLR; se excluyen los casos con alg\u00fan valor perdido.",
                                  "FIML is only available with ML and MLR; cases with any missing value are excluded."))
    keep <- stats::complete.cases(X)
    miss <- "listwise"
  } else {
    keep <- rowSums(!is.na(X)) > 0
    miss <- "fiml"
  }
  Xf <- X[keep, , drop = FALSE]
  if (any(!keep)) notes_pre <- c(notes_pre, T(sprintf("Se excluyen %d casos.", sum(!keep)), sprintf("%d cases are excluded.", sum(!keep))))
  if (nrow(Xf) <= length(items)) return(results(error_message(T("Hay menos casos que \u00edtems.", "There are fewer cases than items."))))
  ordered <- if (categorical) alias[ordinal] else character(0)

  # Correlaciones entre errores.
  ep <- strsplit(options$error_cors, " \u2013 ", fixed = TRUE)
  errors <- if (length(ep)) do.call(rbind, lapply(ep, function(x) match(x, items))) else matrix(integer(0), 0, 2)
  errors <- errors[stats::complete.cases(errors), , drop = FALSE]

  # Modelo.
  sc <- check_subscales(options$factors, items, lang)
  use_syntax <- model == "cfa" && nzchar(trimws(options$syntax))
  rot <- NULL; target <- NULL; groups <- NULL
  if (model == "efa") {
    k <- options$n_factors
    rot <- fa_rotation(options$rotation)
    if (options$rotation %in% c("target", "procrustes", "target_orth", "procrustes_orth")) {
      if (!length(options$factors))
        return(results(error_message(T("Para la rotaci\u00f3n target o Procrustes, define los factores y sus \u00edtems.",
                                       "For target or Procrustes rotation, define the factors and their items."))))
      subs <- options$factors
      k <- length(subs)
      target <- matrix(if (rot$rotation == "pst") NA_real_ else 0, length(items), k)
      if (rot$rotation == "pst") target[] <- 0
      for (f in seq_len(k)) {
        rows <- match(subs[[f]]$items, items)
        target[rows, f] <- if (rot$rotation == "pst") NA_real_ else 1
      }
      if (rot$rotation == "pst") {
        unassigned <- which(rowSums(is.na(target)) == 0)
        target[unassigned, ] <- NA_real_
      }
    }
    if (efa_df(length(items), k) < 0)
      return(results(error_message(T("Demasiados factores para el n\u00famero de \u00edtems.", "Too many factors for the number of items."))))
    factor_names <- paste0(T("Factor ", "Factor "), seq_len(k))
    syntax <- fa_syntax("efa", alias, k, NULL, errors)
  } else if (use_syntax) {
    syntax <- options$syntax
    lat <- tryCatch(lavaan::lavaanify(syntax), error = function(e) NULL)
    if (is.null(lat)) return(results(error_message(T("La sintaxis de lavaan no es v\u00e1lida.", "The lavaan syntax is not valid."))))
    used <- unique(lat$rhs[lat$op == "=~"])
    missing_vars <- setdiff(used, c(items, unique(lat$lhs[lat$op == "=~"])))
    if (length(missing_vars)) return(results(error_message(T(
      paste0("La sintaxis usa variables que no est\u00e1n entre los \u00edtems: ", paste(missing_vars, collapse = ", "), "."),
      paste0("The syntax uses variables that are not among the items: ", paste(missing_vars, collapse = ", "), ".")))))
    names(Xf) <- items
    alias <- stats::setNames(items, items)
    if (length(ordered)) ordered <- ordinal
    factor_names <- unique(lat$lhs[lat$op == "=~"])
    syntax <- c(syntax, if (nrow(errors)) paste(items[errors[, 1]], "~~", items[errors[, 2]]))
  } else {
    if (!length(options$factors))
      return(results(note(T("Define los factores y sus \u00edtems (o escribe la sintaxis de lavaan).",
                            "Define the factors and their items (or write the lavaan syntax)."))))
    if (!is.null(sc$error)) return(results(error_message(sc$error)))
    groups <- lapply(sc$subs, function(su) match(su$items, items))
    factor_names <- vapply(sc$subs, `[[`, "", "name")
    syntax <- fa_syntax("cfa", alias, length(groups), groups, errors)
  }
  syntax <- paste(syntax, collapse = "\n")

  ff <- tryCatch(cached("lavaan", list(syntax, Xf, estimator, ordered, miss, rot, target),
                        fa_fit(syntax, Xf, estimator, ordered, miss, rot, target)),
                 error = function(e) e)
  if (inherits(ff, "error")) return(results(error_message(paste(T("lavaan no pudo estimar el modelo:", "lavaan could not fit the model:"),
                                                                 conditionMessage(ff)))))
  fit <- ff$fit
  fa_warnings <- ff$warnings
  inames <- stats::setNames(items, alias)
  fx <- fa_extract(fit, inames, factor_names)
  if (!use_syntax || model == "efa") colnames(fx$L) <- colnames(fx$Lu) <- factor_names
  dimnames(fx$Phi) <- list(colnames(fx$L), colnames(fx$L))
  rownames(fx$L) <- rownames(fx$Lu) <- fx$items
  dimnames(fx$Theta) <- list(fx$items, fx$items)
  k <- ncol(fx$L)
  n <- fx$n
  robust <- estimator %in% c("MLR", "ULSM", "ULSMV", "WLSM", "WLSMV")
  est_txt <- paste0(T("Estimador: ", "Estimator: "), estimator, if (categorical) T(" (correlaciones polic\u00f3ricas)", " (polychoric correlations)"), ".")
  rot_txt <- if (model == "efa" && k > 1) paste0(T("Rotaci\u00f3n: ", "Rotation: "),
    (localize(list(es = c(oblimin = "oblimin (cuartim\u00edn)", geomin = "geom\u00edn", promax = "promax",
                                         target = "target parcialmente especificada", procrustes = "Procrustes", varimax = "varimax",
                                         quartimax = "cuartimax", geomin_orth = "geom\u00edn ortogonal", target_orth = "target ortogonal",
                                         procrustes_orth = "Procrustes ortogonal", none = "sin rotar")[[options$rotation]],
                                   en = c(oblimin = "oblimin (quartimin)", geomin = "geomin", promax = "promax",
                                          target = "partially specified target", procrustes = "Procrustes", varimax = "varimax",
                                          quartimax = "quartimax", geomin_orth = "orthogonal geomin", target_orth = "orthogonal target",
                                          procrustes_orth = "orthogonal Procrustes", none = "unrotated")[[options$rotation]]), lang)), ".")
  base_note <- c(T(sprintf("*N* = %d.", n), sprintf("*N* = %d.", n)), est_txt, rot_txt, notes_pre,
                 if (!isTRUE(fx$converged)) T("El modelo no convergi\u00f3: interpreta los resultados con cautela.",
                                              "The model did not converge: interpret the results with caution."))
  out <- list(); report <- character(0)
  fm <- fx$fm
  g <- function(nm) if (nm %in% names(fm)) unname(fm[[nm]]) else NA_real_
  pick <- function(base) { v <- if (robust) g(paste0(base, ".robust")) else NA; if (is.na(v) && robust) v <- g(paste0(base, ".scaled")); if (is.na(v)) v <- g(base); v }

  # Adecuación de los datos (con la matriz de correlaciones muestral).
  R <- stats::cov2cor(fx$S); dimnames(R) <- list(fx$items, fx$items)
  if (isTRUE(options$kmo) || isTRUE(options$kmo_items) || isTRUE(options$bartlett)) {
    km <- tryCatch(psych::KMO(R), error = function(e) NULL)
    bt <- tryCatch(suppressWarnings(psych::cortest.bartlett(R, n = n)), error = function(e) NULL)
    rows <- list()
    if (isTRUE(options$kmo) && !is.null(km)) rows[[length(rows) + 1]] <- data.frame(test = T("KMO global", "Overall KMO"), value = km$MSA, df = NA, p = NA)
    if (isTRUE(options$bartlett) && !is.null(bt)) rows[[length(rows) + 1]] <- data.frame(test = T("Bartlett (\u03c7\u00b2)", "Bartlett (\u03c7\u00b2)"),
                                                                                       value = bt$chisq, df = bt$df, p = bt$p.value)
    if (length(rows)) {
      ad <- do.call(rbind, rows); attr(ad, "values") <- ad
      ad$value <- lapply(seq_len(nrow(ad)), function(i) if (grepl("KMO", ad$test[i])) fnum(ad$value[i], lead = FALSE) else ad$value[i])
      out[[length(out) + 1]] <- result_table(ad, list(res_col("test", T("Prueba", "Test"), "text"), res_col("value", T("Valor", "Value"), "number"),
                                                      res_col("df", T("gl", "df"), "integer"), res_col("p", "*p*", "p")),
        title = T("Adecuaci\u00f3n de los datos", "Data adequacy"),
        notes = c(if (categorical) T("Con la matriz de correlaciones polic\u00f3ricas.", "With the polychoric correlation matrix."),
                  T("Bartlett: la hip\u00f3tesis nula es que la matriz de correlaciones es la identidad.", "Bartlett: the null hypothesis is that the correlation matrix is the identity.")))
    }
    if (isTRUE(options$kmo_items) && !is.null(km)) {
      ki <- data.frame(item = fx$items, msa = unname(km$MSAi)); attr(ki, "values") <- ki
      out[[length(out) + 1]] <- result_table(ki, list(res_col("item", T("\u00cdtem", "Item"), "text"), res_col("msa", "KMO", "number_nolead")),
                                             title = T("KMO de cada \u00edtem", "KMO of each item"))
    }
  }

  # Varianza explicada (AFE).
  L <- if (isTRUE(options$unstd)) fx$Lu else fx$L
  if (isTRUE(options$variance) && model == "efa") {
    ss <- colSums(fx$L^2)
    vt <- data.frame(factor = colnames(fx$L), ss = ss, pct = 100 * ss / nrow(fx$L), cum = cumsum(100 * ss / nrow(fx$L)))
    oblique <- k > 1 && any(abs(fx$Phi[upper.tri(fx$Phi)]) > 1e-8)
    attr(vt, "values") <- vt
    out[[length(out) + 1]] <- result_table(vt, c(list(res_col("factor", T("Factor", "Factor"), "text"),
                                                      res_col("ss", T("Suma de cargas al cuadrado", "Sum of squared loadings"), "number"),
                                                      res_col("pct", T("% de varianza", "% of variance"), "number")),
                                                 if (!oblique) list(res_col("cum", T("% acumulado", "Cumulative %"), "number"))),
      title = T("Varianza explicada", "Explained variance"),
      notes = c(T(sprintf("Comunalidad media: %s.", fnum(mean(rowSums((fx$L %*% fx$Phi) * fx$L)), lead = FALSE)),
                  sprintf("Mean communality: %s.", fnum(mean(rowSums((fx$L %*% fx$Phi) * fx$L)), lead = FALSE))),
                if (oblique) T("Con factores correlacionados, la varianza de cada factor (cargas de configuraci\u00f3n) no se suma.",
                               "With correlated factors, the variance of each factor (pattern loadings) does not add up.")))
  }

  # Ajuste.
  if (isTRUE(options$fit) || isTRUE(options$usrmr) || isTRUE(options$fit_trad) || isTRUE(options$fit_info)) {
    rows <- list()
    add <- function(index, value, ci = "") rows[[length(rows) + 1]] <<- data.frame(index = index, value = value, ci = ci, stringsAsFactors = FALSE)
    ci_txt <- function(lo, hi) if (is.na(lo) || is.na(hi)) "" else format_ci(lo, hi, s$decimals + 1, lang, leading_zero = FALSE)
    chisq <- if (robust) g("chisq.scaled") else g("chisq"); df <- g("df"); pv <- if (robust) g("pvalue.scaled") else g("pvalue")
    if (isTRUE(options$fit)) {
      add(T(paste0("\u03c7\u00b2", if (robust) " (escalado)"), paste0("\u03c7\u00b2", if (robust) " (scaled)")), chisq)
      add(T("gl", "df"), df)
      add("*p*", pv)
      add("CFI", pick("cfi")); add("TLI", pick("tli"))
      rm_suffix <- if (robust && !is.na(g("rmsea.robust"))) ".robust" else if (robust) ".scaled" else ""
      add("RMSEA", g(paste0("rmsea", rm_suffix)), ci_txt(g(paste0("rmsea.ci.lower", rm_suffix)), g(paste0("rmsea.ci.upper", rm_suffix))))
      add("SRMR", g("srmr"))
      report <- c(report, paste0("\u03c7\u00b2(", fnum(df, 0), ") = ", fnum(chisq), ", *p* ", p_text(pv, s), ", CFI = ", fnum(pick("cfi"), lead = FALSE),
                                 ", TLI = ", fnum(pick("tli"), lead = FALSE), ", RMSEA = ", fnum(g(paste0("rmsea", rm_suffix)), s$decimals + 1, lead = FALSE),
                                 ", SRMR = ", fnum(g("srmr"), s$decimals + 1, lead = FALSE), "."))
    }
    us <- NULL
    if (isTRUE(options$usrmr)) {
      us <- tryCatch(lavaan::lavResiduals(fit)$summary, error = function(e) NULL)
      if (!is.null(us)) {
        u <- us[, 1]; names(u) <- rownames(us)
        add(T("SRMR insesgado", "Unbiased SRMR"), u[["usrmr"]], ci_txt(u[["usrmr.ci.lower"]], u[["usrmr.ci.upper"]]))
      }
    }
    if (isTRUE(options$fit_trad)) {
      add("GFI", g("gfi_lisrel")); add("AGFI", g("agfi_lisrel"))
      for (ix in c("nfi", "ifi", "rfi", "pnfi")) add(toupper(ix), if (robust && !is.na(g(paste0(ix, ".scaled")))) g(paste0(ix, ".scaled")) else g(ix))
      add("PGFI", g("pgfi"))
    }
    if (isTRUE(options$fit_info)) {
      if (!is.na(g("aic"))) { add("AIC", g("aic")); add("BIC", g("bic")); add(T("BIC ajustado por el tama\u00f1o", "Sample-size adjusted BIC"), g("bic2")) }
    }
    ft <- do.call(rbind, rows)
    ft$value_txt <- lapply(seq_len(nrow(ft)), function(i) {
      v <- ft$value[i]; ix <- ft$index[i]
      if (is.na(v)) "\u2014" else if (ix %in% c("gl", "df")) fnum(v, 0) else if (ix == "*p*") format_p(v, s$p_decimals, lang)
      else if (grepl("^(AIC|BIC)", ix)) fnum(v) else if (grepl("\u03c7", ix)) fnum(v)
      else fnum(v, if (grepl("RMSEA|SRMR", ix)) s$decimals + 1 else s$decimals, lead = FALSE)
    })
    attr(ft, "values") <- ft
    out[[length(out) + 1]] <- result_table(ft, c(list(res_col("index", T("\u00cdndice", "Index"), "text"), res_col("value_txt", T("Valor", "Value"), "text")),
                                                 if (any(nzchar(ft$ci))) list(res_col("ci", T("IC 90 %", "90% CI"), "text"))),
      title = T("Ajuste del modelo", "Model fit"),
      notes = c(if (robust) T("Con correcciones robustas (escaladas o robustas, seg\u00fan el \u00edndice).", "With robust corrections (scaled or robust, depending on the index)."),
                if (isTRUE(options$usrmr) && !is.null(us)) T(sprintf("SRMR insesgado (Maydeu-Olivares, 2017), con IC 90 %%; contraste de ajuste aproximado (H~0~: SRMR \u2264 %s): *p* %s.", format_number(.05, 2, lang, leading_zero = FALSE),
                                                                   p_text(us["usrmr.closefit.pvalue", 1], s)),
                                                                 sprintf("Unbiased SRMR (Maydeu-Olivares, 2017), with 90%% CI; close-fit test (H~0~: SRMR \u2264 %s): *p* %s.", format_number(.05, 2, lang, leading_zero = FALSE),
                                                                   p_text(us["usrmr.closefit.pvalue", 1], s))),
                if (isTRUE(options$fit_trad)) T("GFI y AGFI como en LISREL.", "GFI and AGFI as in LISREL."),
                if (isTRUE(options$fit_info) && is.na(g("aic"))) T("AIC y BIC solo con ML y MLR.", "AIC and BIC only with ML and MLR.")))
  }

  # Correlaciones residuales.
  if (isTRUE(options$residuals)) {
    Rimp <- stats::cov2cor(fx$implied); res <- R - Rimp
    kk <- nrow(res)
    tab <- data.frame(item = paste0(seq_len(kk), ". ", fx$items), stringsAsFactors = FALSE)
    for (j in seq_len(kk - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(kk), function(i) if (j >= i) "" else res[i, j])
    attr(tab, "values") <- res
    off <- res[lower.tri(res)]
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
                                                  lapply(seq_len(kk - 1), function(j) res_col(paste0("c", j), as.character(j), "number_nolead"))),
      title = T("Correlaciones residuales", "Residual correlations"),
      notes = T(sprintf("Diferencia entre las correlaciones observadas y las del modelo. Media de los valores absolutos: %s; m\u00e1ximo: %s.",
                        fnum(mean(abs(off)), 3, FALSE), fnum(max(abs(off)), 3, FALSE)),
                sprintf("Difference between observed and model correlations. Mean absolute value: %s; maximum: %s.",
                        fnum(mean(abs(off)), 3, FALSE), fnum(max(abs(off)), 3, FALSE))))
  }

  # Cargas.
  h2 <- rowSums((fx$L %*% fx$Phi) * fx$L)
  if (model == "efa") {
    lt <- data.frame(item = fx$items, stringsAsFactors = FALSE)
    for (j in seq_len(k)) lt[[paste0("f", j)]] <- L[, j]
    lt$h2 <- h2
    attr(lt, "values") <- lt
    out[[length(out) + 1]] <- result_table(lt, c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
                                                 lapply(seq_len(k), function(j) res_col(paste0("f", j), colnames(L)[j], if (isTRUE(options$unstd)) "number" else "number_nolead", heat = isTRUE(options$color))),
                                                 list(res_col("h2", "*h*\u00b2", "number_nolead"))),
      title = T("Cargas factoriales", "Factor loadings"),
      notes = c(base_note, if (isTRUE(options$unstd)) T("Cargas sin estandarizar; *h*\u00b2, con la soluci\u00f3n estandarizada.",
                                                        "Unstandardized loadings; *h*\u00b2 from the standardized solution.")
                           else T("Soluci\u00f3n estandarizada (cargas de configuraci\u00f3n).", "Standardized solution (pattern loadings)."),
                T("*h*\u00b2: comunalidad.", "*h*\u00b2: communality.")))
  } else {
    pe <- fx$pe[fx$pe$op == "=~", ]
    lab_f <- if (use_syntax) pe$lhs else factor_names[as.integer(sub("^F", "", pe$lhs))]
    lab_i <- if (use_syntax) pe$rhs else unname(inames[pe$rhs])
    ct <- data.frame(factor = lab_f, item = lab_i, std = pe$std.all, est = pe$est, se = pe$se, z = pe$z, p = pe$pvalue,
                     r2 = h2[match(lab_i, fx$items)], stringsAsFactors = FALSE)
    attr(ct, "values") <- ct
    ct$factor[c(FALSE, ct$factor[-1] == ct$factor[-nrow(ct)])] <- ""
    out[[length(out) + 1]] <- result_table(ct, list(
      res_col("factor", T("Factor", "Factor"), "text"), res_col("item", T("\u00cdtem", "Item"), "text"),
      res_col("std", "\u03bb", "number_nolead", heat = isTRUE(options$color)), res_col("est", "*B*", "number"), res_col("se", T("*ET*", "*SE*"), "number"),
      res_col("z", "*z*", "number"), res_col("p", "*p*", "p"), res_col("r2", "*R*\u00b2", "number_nolead")),
      title = T("Cargas factoriales", "Factor loadings"),
      notes = c(base_note, T("\u03bb: carga estandarizada; *B*: sin estandarizar (la primera de cada factor, fijada en 1). *R*\u00b2: varianza del \u00edtem explicada.",
                             "\u03bb: standardized loading; *B*: unstandardized (the first of each factor, fixed at 1). *R*\u00b2: item variance explained.")))
    report <- c(report, paste0(T("Cargas estandarizadas entre ", "Standardized loadings between "), fnum(min(pe$std.all), lead = FALSE),
                               T(" y ", " and "), fnum(max(pe$std.all), lead = FALSE), "."))
  }
  # Correlaciones entre errores estimadas.
  if (nrow(errors)) {
    pe <- fx$pe[fx$pe$op == "~~" & fx$pe$lhs != fx$pe$rhs & fx$pe$lhs %in% fx$ov, ]
    if (nrow(pe)) {
      et <- data.frame(pair = paste(unname(inames[pe$lhs]), unname(inames[pe$rhs]), sep = " \u2013 "), r = pe$std.all, p = pe$pvalue)
      if (use_syntax) et$pair <- paste(pe$lhs, pe$rhs, sep = " \u2013 ")
      attr(et, "values") <- et
      out[[length(out) + 1]] <- result_table(et, list(res_col("pair", T("Errores", "Errors"), "text"), res_col("r", "*r*", "number_nolead"),
                                                      res_col("p", "*p*", "p")),
                                             title = T("Correlaciones entre errores", "Error correlations"))
    }
  }
  # Correlaciones entre factores.
  if (isTRUE(options$factor_cor) && k > 1) {
    P <- fx$Phi
    tab <- data.frame(factor = paste0(seq_len(k), ". ", colnames(P)), stringsAsFactors = FALSE)
    for (j in seq_len(k - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(k), function(i) if (j >= i) "" else P[i, j])
    attr(tab, "values") <- P
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("factor", T("Factor", "Factor"), "text")),
                                                  lapply(seq_len(k - 1), function(j) res_col(paste0("c", j), as.character(j), "number_nolead"))),
                                           title = T("Correlaciones entre factores", "Factor correlations"))
  }
  if (isTRUE(options$simplicity) && model == "efa" && k > 1) {
    out[[length(out) + 1]] <- note(T(paste0("\u00cdndice de simplicidad de Bentler (1977): ", fnum(bentler_simplicity(fx$L), 3, FALSE),
                                            " (1 = estructura simple perfecta)."),
                                     paste0("Bentler's (1977) simplicity index: ", fnum(bentler_simplicity(fx$L), 3, FALSE),
                                            " (1 = perfect simple structure).")))
  }

  # Fiabilidad y calidad de las puntuaciones.
  rel_on <- any(vapply(c("rel_alpha", "rel_omega", "rel_h", "rel_fdi", "rel_sr", "rel_eptd"), function(o) isTRUE(options[[o]]), TRUE))
  if (rel_on) {
    fd <- tryCatch(fdi2(fx$L, fx$Phi, fx$Theta), error = function(e) rep(NA_real_, k))
    Xn <- as.matrix(Xf)[, fx$ov, drop = FALSE]; Xn <- Xn[stats::complete.cases(Xn), , drop = FALSE]
    item_groups <- if (model == "cfa") lapply(seq_len(k), function(j) which(abs(fx$L[, j]) > 1e-8)) else NULL
    rt <- data.frame(factor = colnames(fx$L), stringsAsFactors = FALSE)
    rt$alpha <- if (!is.null(item_groups)) vapply(item_groups, function(ix) if (length(ix) > 1) rel_alpha(stats::cov(Xn[, ix, drop = FALSE])) else NA, 0) else NA
    rt$omega <- if (!is.null(item_groups)) vapply(seq_len(k), function(j) {
      ix <- item_groups[[j]]
      omega_factor(fx$Lu[ix, j], fx$Theta_u[ix, ix, drop = FALSE], fx$Phi_u[j, j])
    }, 0) else NA
    rt$h <- vapply(seq_len(k), function(j) hancock_h(fx$L[abs(fx$L[, j]) > 1e-8, j]), 0)
    rt$fdi <- fd; rt$sr <- score_sr(fd); rt$eptd <- score_eptd(fd)
    total <- data.frame(factor = T("Total", "Total"), alpha = rel_alpha(stats::cov(Xn)), omega = omega_total(fx$Lu, fx$Phi_u, fx$Theta_u),
                        h = NA, fdi = NA, sr = NA, eptd = NA)
    rt <- rbind(rt, total)
    attr(rt, "values") <- rt
    cols <- c(list(res_col("factor", T("Factor", "Factor"), "text")),
              if (isTRUE(options$rel_alpha)) list(res_col("alpha", "\u03b1", "number_nolead")),
              if (isTRUE(options$rel_omega)) list(res_col("omega", "\u03c9", "number_nolead")),
              if (isTRUE(options$rel_h)) list(res_col("h", "*H*", "number_nolead")),
              if (isTRUE(options$rel_fdi)) list(res_col("fdi", "FDI\u00b2", "number_nolead")),
              if (isTRUE(options$rel_sr)) list(res_col("sr", "SR", "number")),
              if (isTRUE(options$rel_eptd)) list(res_col("eptd", "EPTD (%)", "number")))
    out[[length(out) + 1]] <- result_table(rt, cols, title = T("Fiabilidad y calidad de las puntuaciones", "Reliability and score quality"), notes = c(
      if (model == "efa" && (isTRUE(options$rel_alpha) || isTRUE(options$rel_omega)))
        T("En el AFE, \u03b1 y \u03c9 se dan para la puntuaci\u00f3n total (\u03c9 con el modelo estimado).",
          "In EFA, \u03b1 and \u03c9 are given for the total score (\u03c9 with the estimated model)."),
      if (isTRUE(options$rel_omega)) T("\u03c9 de la puntuaci\u00f3n suma de los \u00edtems de cada factor (con las covarianzas entre sus errores) y de todos los \u00edtems (total).",
                                       "\u03c9 of the sum score of each factor's items (with the covariances among their errors) and of all items (total)."),
      if (isTRUE(options$rel_fdi)) T("FDI\u00b2: fiabilidad de las puntuaciones factoriales (Beauducel, 2011; Ferrando y Lorenzo-Seva, 2018); en el modelo lineal coincide con ORION.",
                                     "FDI\u00b2: reliability of the factor scores (Beauducel, 2011; Ferrando and Lorenzo-Seva, 2018); in the linear model it equals ORION."),
      if (isTRUE(options$rel_sr) || isTRUE(options$rel_eptd)) T("SR y EPTD, a partir de FDI\u00b2 (Ferrando y Lorenzo-Seva, 2018).", "SR and EPTD, from FDI\u00b2 (Ferrando and Lorenzo-Seva, 2018)."),
      if (categorical) T("Con \u00edtems ordinales, \u03c9, *H* y FDI\u00b2 se refieren a las variables de respuesta latentes; \u03b1, a los c\u00f3digos.",
                         "With ordinal items, \u03c9, *H* and FDI\u00b2 refer to the latent response variables; \u03b1, to the codes.")))
  }
  if (isTRUE(options$haberman)) {
    if (model != "cfa" || k < 2) {
      out[[length(out) + 1]] <- note(T("El valor a\u00f1adido de las subpuntuaciones se calcula en el AFC con dos o m\u00e1s factores.",
                                       "The added value of subscores is computed in CFA with two or more factors."))
    } else {
      grp <- lapply(seq_len(k), function(j) which(abs(fx$L[, j]) > 1e-8))
      if (anyDuplicated(unlist(grp))) {
        out[[length(out) + 1]] <- note(T("Haberman necesita que cada \u00edtem cargue en un solo factor.", "Haberman needs each item to load on a single factor."))
      } else {
        Xn <- as.matrix(Xf)[, fx$ov, drop = FALSE]; Xn <- Xn[stats::complete.cases(Xn), , drop = FALSE]
        hb <- haberman(Xn, grp)
        hb <- cbind(factor = colnames(fx$L), hb, added = ifelse(hb$prmse_s > hb$prmse_x, T("S\u00ed", "Yes"), "No"))
        attr(hb, "values") <- hb
        out[[length(out) + 1]] <- result_table(hb, list(
          res_col("factor", T("Subpuntuaci\u00f3n", "Subscore"), "text"), res_col("prmse_s", "PRMSE~s~", "number_nolead"),
          res_col("prmse_x", "PRMSE~x~", "number_nolead"), res_col("var", T("Cociente", "Ratio"), "number"),
          res_col("added", T("Valor a\u00f1adido", "Added value"), "text")),
          title = T("Valor a\u00f1adido de las subpuntuaciones (Haberman)", "Added value of subscores (Haberman)"),
          notes = T(paste("Subpuntuaciones: sumas de los \u00edtems de cada factor. PRMSE~s~: fiabilidad (\u03b1) de la subpuntuaci\u00f3n;",
                          "PRMSE~x~: de la puntuaci\u00f3n total como predictora de la subpuntuaci\u00f3n verdadera. Aporta valor si PRMSE~s~ > PRMSE~x~."),
                    paste("Subscores: sums of the items of each factor. PRMSE~s~: reliability (\u03b1) of the subscore;",
                          "PRMSE~x~: of the total score as a predictor of the true subscore. It adds value if PRMSE~s~ > PRMSE~x~.")))
      }
    }
  }

  # Índices de modificación.
  if (isTRUE(options$mod_indices)) {
    mi <- tryCatch(lavaan::modindices(fit, sort. = TRUE), error = function(e) NULL)
    if (!is.null(mi) && nrow(mi)) {
      mi <- mi[mi$op %in% c("=~", "~~") & mi$lhs != mi$rhs, ]
      mi <- utils::head(mi, 10)
      nm <- function(x) ifelse(x %in% names(inames), unname(inames[x]),
                               ifelse(grepl("^F[0-9]+$", x) & !use_syntax, factor_names[suppressWarnings(as.integer(sub("^F", "", x)))], x))
      mt <- data.frame(param = paste(nm(mi$lhs), ifelse(mi$op == "=~", "\u2192", "\u2194"), nm(mi$rhs)), mi = mi$mi, epc = mi$sepc.all)
      attr(mt, "values") <- mt
      out[[length(out) + 1]] <- result_table(mt, list(res_col("param", T("Par\u00e1metro", "Parameter"), "text"), res_col("mi", "IM", "number"),
                                                      res_col("epc", T("Cambio esperado (estandarizado)", "Expected change (standardized)"), "number")),
        title = T("\u00cdndices de modificaci\u00f3n", "Modification indices"),
        notes = T("Los 10 mayores. Factor \u2192 \u00edtem: carga; \u00edtem \u2194 \u00edtem: correlaci\u00f3n entre errores.",
                  "The 10 largest. Factor \u2192 item: loading; item \u2194 item: error correlation."))
    } else {
      out[[length(out) + 1]] <- note(T("No hay \u00edndices de modificaci\u00f3n para este modelo.", "There are no modification indices for this model."))
    }
  }
  if (length(fa_warnings)) out[[length(out) + 1]] <- note(paste(T("Avisos de lavaan:", "lavaan warnings:"), paste(unique(fa_warnings), collapse = " ")))
  out[[length(out) + 1]] <- apa_report(report)

  # Puntuaciones factoriales.
  save <- NULL
  if (isTRUE(options$save_scores)) {
    method <- if (categorical) (if (options$score_method == "bartlett") "ML" else "EBM") else (if (options$score_method == "bartlett") "Bartlett" else "regression")
    sc_ <- tryCatch(lavaan::lavPredict(fit, method = method), error = function(e) NULL)
    if (!is.null(sc_)) {
      sc_ <- sweep(as.matrix(sc_), 2, fx$sign, "*")
      rows_used <- which(keep)[fx$case_idx]
      for (j in seq_len(k)) {
        v <- rep(NA_real_, nrow(data)); v[rows_used] <- sc_[, j]
        nm <- if (model == "efa") paste0("fac", j) else paste0("fac_", save_name(colnames(fx$L)[j]))
        save[[nm]] <- list(values = v, measure = "continuous",
                           label = paste0(T("Puntuaci\u00f3n factorial: ", "Factor score: "), colnames(fx$L)[j]))
      }
    }
  }
  do.call(results, c(out, list(save = save)))
}
