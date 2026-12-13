# Modelos de ecuaciones estructurales (SEM) ----------------------------------
#
# Modelo de medida (variables latentes con sus indicadores, como en el AFC) y
# modelo estructural (variables con papel exógena, mediadora o endógena, y
# efectos directos y covarianzas entre ellas). El diagrama y la comprobación
# de identificación se actualizan con cada cambio; el modelo solo se estima al
# pulsar «Estimar» (opción `estimate`, que guarda la clave de la
# especificación estimada: ver sem_key()).

analysis_sem <- function() {
  L <- function(es, en) list(es = es, en = en)
  role_choices <- function(exclude) function(v) {
    vars <- sem_structural_vars(v)
    taken <- unlist(v[setdiff(c("exogenous", "mediators", "endogenous"), exclude)])
    setdiff(vars, taken)
  }
  comet_analysis(
    id = "sem", menu = "sem", order = 1,
    title = L("Modelos de ecuaciones estructurales (SEM)", "Structural equation modeling (SEM)"),
    keywords = kw(c("sem", "ecuaciones estructurales", "path analysis", "analisis de rutas", "mediacion", "moderacion",
                    "efecto indirecto", "variables latentes", "modelo de medida", "modelo estructural", "lavaan", "bootstrap"),
                  c("sem", "structural equation", "path analysis", "mediation", "moderation", "indirect effect",
                    "latent variables", "measurement model", "structural model", "lavaan", "bootstrap")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("Indicadores de las variables latentes", "Indicators of the latent variables"),
                      measures = c("continuous", "ordinal"), required = FALSE,
                      help = L("Los \u00edtems que miden las variables latentes. Se reparten en el modelo de medida.",
                               "The items that measure the latent variables. They are assigned in the measurement model.")),
        opt_variables("observed", L("Variables observadas del modelo estructural", "Observed variables of the structural model"),
                      measures = c("continuous", "ordinal"), required = FALSE,
                      help = L("Variables que entran en el modelo estructural tal cual, sin variable latente (*path analysis*).",
                               "Variables that enter the structural model as they are, without a latent variable (path analysis)."))),
      opt_section("initial",
        opt_choice("estimator", L("Estimador", "Estimator"),
                   list(auto = L("Autom\u00e1tico", "Automatic"), ML = "ML", MLR = "MLR", ULSMV = "ULSMV", WLSMV = "WLSMV"),
                   help = L("Autom\u00e1tico: ML; ULSMV (correlaciones polic\u00f3ricas) si alg\u00fan indicador u otra variable es ordinal.",
                            "Automatic: ML; ULSMV (polychoric correlations) if any indicator or other variable is ordinal.")),
        opt_choice("missing", L("Valores perdidos", "Missing values"),
                   list(listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"),
                        fiml = L("M\u00e1xima verosimilitud con informaci\u00f3n completa (ML y MLR)", "Full-information maximum likelihood (ML and MLR)"))),
        opt_number("ci_level", L("Nivel de confianza", "Confidence level"), .95, min = .5, max = .999, step = .01),
        opt_report()),
      opt_section("custom", label = L("Modelo de medida", "Measurement model"),
        opt_subscales("factors", L("Variables latentes y sus indicadores", "Latent variables and their indicators"),
                      of = "items", add_label = L("A\u00f1adir variable latente", "Add latent variable"),
                      help = L("Cada variable latente con sus indicadores. Despu\u00e9s se le da un papel en el modelo estructural.",
                               "Each latent variable with its indicators. It is then given a role in the structural model.")),
        opt_pick("error_cors", L("Correlaciones entre errores", "Error correlations"), of = "items",
                 choices = function(values) {
                   v <- as.character(values$items)
                   if (length(v) < 2) return(character(0))
                   cb <- utils::combn(v, 2)
                   paste(cb[1, ], cb[2, ], sep = " \u2013 ")
                 }, placeholder = L("Parejas de indicadores\u2026", "Pairs of indicators\u2026")),
        opt_choice("latent_scale", L("Escala de las variables latentes", "Scale of the latent variables"),
                   list(first = L("Primera carga fijada en 1", "First loading fixed at 1"),
                        var = L("Varianza fijada en 1", "Variance fixed at 1")),
                   help = L("Con la varianza fijada en 1, solo en las latentes ex\u00f3genas tiene sentido; en las dem\u00e1s se fija la varianza residual.",
                            "With the variance fixed at 1; for the other latent variables, the residual variance is fixed."))),
      opt_section("custom", label = L("Modelo estructural", "Structural model"),
        opt_pick("exogenous", L("Ex\u00f3genas (solo producen efectos)", "Exogenous (only produce effects)"),
                 of = c("factors", "observed", "mediators", "endogenous"), choices = role_choices("exogenous"),
                 placeholder = L("Variables latentes u observadas\u2026", "Latent or observed variables\u2026")),
        opt_pick("mediators", L("Mediadoras (reciben y producen efectos)", "Mediators (receive and produce effects)"),
                 of = c("factors", "observed", "exogenous", "endogenous"), choices = role_choices("mediators"),
                 placeholder = L("Variables latentes u observadas\u2026", "Latent or observed variables\u2026")),
        opt_pick("endogenous", L("End\u00f3genas (solo reciben efectos)", "Endogenous (only receive effects)"),
                 of = c("factors", "observed", "exogenous", "mediators"), choices = role_choices("endogenous"),
                 placeholder = L("Variables latentes u observadas\u2026", "Latent or observed variables\u2026")),
        opt_paths("paths", L("Efectos y covarianzas", "Effects and covariances"),
                  of = c("exogenous", "mediators", "endogenous"),
                  help = L(paste("Elige uno o varios or\u00edgenes y destinos y pulsa A\u00f1adir. Tambi\u00e9n se a\u00f1aden arrastrando de una variable",
                                 "a otra en el diagrama. Con varios efectos marcados, \u00abIgualar\u00bb los estima iguales."),
                           paste("Choose one or more sources and targets and press Add. They can also be added by dragging from one",
                                 "variable to another in the diagram. With several effects selected, \u00abEqual\u00bb estimates them as equal."))),
        opt_checkbox("exo_cov", L("Covarianzas libres entre las ex\u00f3genas", "Free covariances among the exogenous variables"), TRUE),
        opt_checkbox("show_items", L("Mostrar los indicadores en el diagrama", "Show the indicators in the diagram"), TRUE),
        opt_estimate("estimate", L("Estimar", "Estimate"))),
      opt_section("custom", label = L("Resultados", "Results"),
        opt_group(L("Ajuste", "Fit"),
          opt_checkbox("fit", L("\u00cdndices de ajuste (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)", "Fit indices (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)"), TRUE),
          opt_checkbox("usrmr", L("SRMR insesgado (con IC)", "Unbiased SRMR (with CI)"), FALSE),
          opt_checkbox("fit_trad", L("\u00cdndices tradicionales (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)", "Traditional indices (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)"), FALSE),
          opt_checkbox("fit_info", L("AIC y BIC", "AIC and BIC"), FALSE),
          opt_checkbox("mod_indices", L("\u00cdndices de modificaci\u00f3n", "Modification indices"), FALSE),
          opt_number("mi_min", L("Mostrar los \u00edndices de modificaci\u00f3n mayores o iguales que", "Show modification indices greater than or equal to"), 10.83,
                     min = 0, step = .01, help = L("10,83: \u03c7\u00b2 con 1 gl para *p* = ,001.", "10.83: \u03c7\u00b2 with 1 df for *p* = .001."),
                     show_if = function(v) isTRUE(v$mod_indices))),
        opt_group(L("Estimaciones", "Estimates"),
          opt_checkbox("measurement", L("Modelo de medida (cargas)", "Measurement model (loadings)"), TRUE),
          opt_checkbox("reliability", L("Fiabilidad de las variables latentes (\u03c9)", "Reliability of the latent variables (\u03c9)"), TRUE),
          opt_checkbox("direct", L("Efectos directos", "Direct effects"), TRUE),
          opt_checkbox("r2", L("*R*\u00b2 de las mediadoras y end\u00f3genas", "*R*\u00b2 of the mediators and endogenous variables"), TRUE),
          opt_checkbox("indirect", L("Efectos indirectos y totales", "Indirect and total effects"), TRUE),
          opt_checkbox("covariances", L("Covarianzas y varianzas residuales", "Covariances and residual variances"), FALSE),
          opt_checkbox("syntax_out", L("Sintaxis de lavaan", "lavaan syntax"), FALSE)),
        opt_choice("diagram_coef", L("Coeficientes en el diagrama", "Coefficients in the diagram"),
                   list(std = L("Estandarizados", "Standardized"), unstd = L("Sin estandarizar", "Unstandardized"),
                        none = L("Ninguno", "None")))),
      opt_section("advanced",
        opt_checkbox("boot", L("IC *bootstrap* de los efectos indirectos", "Bootstrap CIs of the indirect effects"), TRUE,
                     help = L("Si hay efectos indirectos, los IC de todos los efectos se calculan por *bootstrap*.",
                              "If there are indirect effects, the CIs of all effects are computed by bootstrap.")),
        opt_number("n_boot", L("R\u00e9plicas *bootstrap*", "Bootstrap replicates"), 1000, min = 100, max = 20000, step = 100,
                   show_if = function(v) isTRUE(v$boot)),
        opt_choice("boot_type", L("Tipo de IC *bootstrap*", "Type of bootstrap CI"),
                   list(perc = L("Percentil", "Percentile"), bca = L("BCa (corregido por sesgo)", "BCa (bias-corrected)")),
                   show_if = function(v) isTRUE(v$boot)),
        opt_number("seed", L("Semilla", "Seed"), 1234, min = 1, max = 1e9, step = 1, show_if = function(v) isTRUE(v$boot)))
    ),
    run = run_sem
  )
}

# Ejecución ------------------------------------------------------------------

run_sem <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) if (is.na(x)) "\u2014" else format_number(x, d, lang, leading_zero = lead)
  spec <- sem_spec(options)
  spec$exo_cov <- isTRUE(options$exo_cov)
  out <- list()
  latents <- spec$latents
  # Comprobaciones de la especificación.
  clash <- intersect(names(latents), names(data))
  if (length(clash))
    return(results(error_message(T(sprintf("La variable latente \u00ab%s\u00bb se llama como una variable de los datos: c\u00e1mbiale el nombre.", clash[1]),
                                   sprintf("The latent variable \u00ab%s\u00bb has the name of a variable in the data: rename it.", clash[1])))))
  if (!length(spec$vars)) {
    return(results(note(T(paste("Define las variables latentes en el modelo de medida (o elige variables observadas) y dale a cada variable",
                                "un papel en el modelo estructural: ex\u00f3gena, mediadora o end\u00f3gena."),
                          paste("Define the latent variables in the measurement model (or choose observed variables) and give each variable",
                                "a role in the structural model: exogenous, mediator or endogenous.")))))
  }
  both <- intersect(spec$observed[spec$observed %in% spec$vars], unlist(latents[intersect(names(latents), spec$vars)]))
  if (length(both))
    return(results(error_message(T(sprintf("\u00ab%s\u00bb es a la vez indicador de una variable latente y variable observada del modelo estructural.", both[1]),
                                   sprintf("\u00ab%s\u00bb is both an indicator of a latent variable and an observed variable of the structural model.", both[1])))))
  cyc <- sem_cycle(spec)
  if (!is.null(cyc))
    return(results(error_message(T(paste0("Los efectos forman un ciclo (", paste(cyc, collapse = " \u2192 "), "). Los modelos con ciclos (no recursivos) no est\u00e1n disponibles."),
                                   paste0("The effects form a cycle (", paste(cyc, collapse = " \u2192 "), "). Models with cycles (non-recursive) are not available.")))))
  al <- sem_aliases(spec)
  sx <- sem_syntax(spec, al, options$latent_scale, spec$exo_cov)
  inv <- c(al$ov, al$lv); back <- stats::setNames(names(inv), inv)
  ident <- cached("sem_ident", list(sx$syntax, options$latent_scale), sem_identification(sx$syntax, options$latent_scale))
  # Parámetros no identificados: claves del diagrama y descripciones.
  bad <- character(0); bad_nodes <- character(0); bad_txt <- character(0)
  if (!is.null(ident) && nrow(ident$bad)) {
    for (r in seq_len(nrow(ident$bad))) {
      l <- back[[ident$bad$lhs[r]]]; h <- back[[ident$bad$rhs[r]]]; op <- ident$bad$op[r]
      if (op == "=~") { bad <- c(bad, paste0("load:", l, ">", h)); bad_txt <- c(bad_txt, T(paste0("carga de ", h, " en ", l), paste0("loading of ", h, " on ", l))) }
      else if (op == "~") { bad <- c(bad, paste0("reg:", h, ">", l)); bad_txt <- c(bad_txt, paste0(h, " \u2192 ", l)) }
      else if (l == h) { bad_nodes <- c(bad_nodes, l); bad_txt <- c(bad_txt, T(paste0("varianza de ", l), paste0("variance of ", l))) }
      else { bad <- c(bad, paste0("cov:", paste(sort(c(l, h)), collapse = "|"))); bad_txt <- c(bad_txt, paste0(l, " \u2194 ", h)) }
    }
    bad_nodes <- intersect(bad_nodes, spec$vars)
  }
  identified <- is.null(ident) || isTRUE(ident$identified)
  estimated <- identical(options$estimate, sem_key(ctx$raw_options %||% options)) && identified

  est <- NULL
  if (estimated) {
    est <- sem_estimate(data, options, spec, al, sx, ctx)
    if (!is.null(est$error)) return(results(error_message(est$error)))
  }
  # Diagrama.
  coef <- list(); r2 <- list()
  if (!is.null(est) && options$diagram_coef != "none") {
    pe <- est$pe
    stars <- function(p) if (is.na(p)) "" else if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
    val <- function(r) {
      x <- if (options$diagram_coef == "std") pe$std.all[r] else pe$est[r]
      paste0(fnum(x, s$decimals, lead = options$diagram_coef != "std"), stars(pe$pvalue[r]))
    }
    for (r in seq_len(nrow(pe))) {
      op <- pe$op[r]; l <- back[pe$lhs[r]]; h <- back[pe$rhs[r]]
      if (is.na(l) || (op != ":=" && is.na(h))) next
      if (op == "=~") coef[[paste0("load:", l, ">", h)]] <- val(r)
      else if (op == "~") coef[[paste0("reg:", h, ">", l)]] <- val(r)
      else if (op == "~~" && l != h) coef[[paste0("cov:", paste(sort(c(l, h)), collapse = "|"))]] <- val(r)
    }
    for (v in c(spec$roles$med, spec$roles$endo)) {
      a <- inv[[v]]
      if (!is.null(est$r2[[a]])) r2[[v]] <- paste0("*R*\u00b2 = ", fnum(est$r2[[a]], s$decimals, FALSE))
    }
    r2 <- lapply(r2, function(x) gsub("*", "", x, fixed = TRUE))
  }
  dia <- sem_diagram(spec, isTRUE(options$show_items), coef, r2, bad, bad_nodes, lang)
  # Variables con papel que no intervienen en ningún efecto: no entran en el modelo.
  used <- unique(unlist(lapply(spec$paths, function(p) c(p$from, p$to))))
  if (length(spec$roles$exo) > 1 && isTRUE(options$exo_cov)) used <- unique(c(used, spec$roles$exo[spec$roles$exo %in% names(latents)]))
  loose <- setdiff(spec$vars, used)
  loose_note <- if (length(loose)) T(sprintf("Sin ning\u00fan efecto (no entran en el modelo): %s.", paste(loose, collapse = ", ")),
                                     sprintf("Without any effect (they do not enter the model): %s.", paste(loose, collapse = ", ")))
  dia_note <- c(
    if (!is.null(ident)) T(sprintf("%d momentos (varianzas y covarianzas) y %d par\u00e1metros libres: %d grados de libertad.", ident$pstar, ident$q, ident$df),
                           sprintf("%d moments (variances and covariances) and %d free parameters: %d degrees of freedom.", ident$pstar, ident$q, ident$df)),
    if (!is.null(est) && options$diagram_coef == "std") T("Coeficientes estandarizados.", "Standardized coefficients."),
    if (!is.null(est) && options$diagram_coef != "none")
      paste0("\\* *p* < ", fnum(.05, 2, FALSE), ". \\*\\* *p* < ", fnum(.01, 2, FALSE), ". \\*\\*\\* *p* < ", fnum(.001, 3, FALSE), "."))
  if (!is.null(dia)) {
    it <- result_plot(dia$plot, title = T("Diagrama del modelo", "Model diagram"), note = paste(dia_note, collapse = " "),
                      width = dia$width, height = dia$height)
    it$sem <- list(nodes = dia$nodes, roles = spec$roles)
    out <- c(out, list(it))
  }
  if (!is.null(loose_note)) out <- c(out, list(note(loose_note)))
  if (!identified) {
    cause <- character(0)
    lat_in <- intersect(names(latents), spec$vars)
    few <- lat_in[vapply(latents[lat_in], length, 1L) < 3]
    if (length(few)) cause <- c(cause, T(sprintf("variables latentes con menos de tres indicadores (%s), que necesitan relacionarse con otras variables",
                                                 paste(few, collapse = ", ")),
                                         sprintf("latent variables with fewer than three indicators (%s), which need to be related to other variables",
                                                 paste(few, collapse = ", "))))
    if (!is.null(ident) && ident$df < 0) cause <- c(cause, T("m\u00e1s par\u00e1metros que informaci\u00f3n (grados de libertad negativos)",
                                                         "more parameters than information (negative degrees of freedom)"))
    out <- c(out, list(error_message(paste0(
      T(sprintf("El modelo no est\u00e1 identificado (le faltan %d restricciones). Par\u00e1metros afectados, en rojo en el diagrama: %s.",
                ident$deficient, paste(unique(bad_txt), collapse = "; ")),
        sprintf("The model is not identified (it lacks %d constraints). Affected parameters, in red in the diagram: %s.",
                ident$deficient, paste(unique(bad_txt), collapse = "; "))),
      if (length(cause)) paste0(" ", T("Causa probable: ", "Probable cause: "), paste(cause, collapse = T("; ", "; ")), ".")))))
    return(do.call(results, out))
  }
  if (is.null(est)) {
    out <- c(out, list(note(T("Pulsa \u00abEstimar\u00bb (o Ctrl + Intro en las opciones) para estimar el modelo.",
                              "Press \u00abEstimate\u00bb (or Ctrl + Enter in the options) to estimate the model."))))
    if (isTRUE(options$syntax_out)) out <- c(out, list(sem_syntax_item(sx$syntax, al, T)))
    return(do.call(results, out))
  }
  out <- c(out, sem_output(est, spec, al, sx, options, ctx))
  do.call(results, out)
}

# Estimación con lavaan (con caché: cambiar solo la salida no vuelve a estimar).
sem_estimate <- function(data, options, spec, al, sx, ctx) {
  lang <- ctx$lang
  T <- function(es, en) if (lang == "es") es else en
  ov <- names(al$ov)
  miss_vars <- setdiff(ov, names(data))
  if (length(miss_vars)) return(list(error = T(paste("Falta la variable", miss_vars[1]), paste("Missing variable", miss_vars[1]))))
  X <- as.data.frame(item_matrix(data, ov, ctx$dataset))
  names(X) <- al$ov[ov]
  ordinal <- ov[vapply(ov, function(v) is.factor(data[[v]]), TRUE)]
  estimator <- if (options$estimator == "auto") (if (length(ordinal)) "ULSMV" else "ML") else options$estimator
  categorical <- estimator %in% c("ULSMV", "WLSMV") && length(ordinal) > 0
  notes <- character(0)
  if (length(ordinal) && !categorical)
    notes <- c(notes, T("Con este estimador, las variables ordinales se tratan como cuantitativas.",
                        "With this estimator, ordinal variables are treated as quantitative."))
  fiml <- options$missing == "fiml" && estimator %in% c("ML", "MLR") && !categorical
  if (options$missing == "fiml" && !fiml)
    notes <- c(notes, T("FIML solo est\u00e1 disponible con ML y MLR; se excluyen los casos con alg\u00fan valor perdido.",
                        "FIML is only available with ML and MLR; cases with any missing value are excluded."))
  keep <- if (fiml) rowSums(!is.na(X)) > 0 else stats::complete.cases(X)
  X <- X[keep, , drop = FALSE]
  if (any(!keep)) notes <- c(notes, T(sprintf("Se excluyen %d casos.", sum(!keep)), sprintf("%d cases are excluded.", sum(!keep))))
  if (nrow(X) <= length(ov)) return(list(error = T("Hay menos casos que variables observadas.", "There are fewer cases than observed variables.")))
  boot <- isTRUE(options$boot) && length(sx$defined) > 0
  args <- list(model = sx$syntax, data = X, estimator = estimator, auto.cov.y = FALSE,
               fixed.x = if (isTRUE(options$exo_cov)) "default" else FALSE)
  if (identical(args$fixed.x, "default")) args$fixed.x <- NULL
  if (options$latent_scale == "var") args$std.lv <- FALSE
  if (categorical) args$ordered <- al$ov[ordinal]
  if (fiml) args$missing <- "ml"
  if (boot) { args$se <- "bootstrap"; args$bootstrap <- options$n_boot; args$iseed <- options$seed }
  key <- list(sx$syntax, X, args[setdiff(names(args), "data")])
  res <- cached("sem_fit", key, {
    warns <- character(0)
    fit <- tryCatch(withCallingHandlers(do.call(lavaan::sem, args), warning = function(w) {
      warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning")
    }), error = function(e) e)
    list(fit = fit, warnings = warns)
  })
  fit <- res$fit
  if (inherits(fit, "error")) return(list(error = T(paste("lavaan no pudo estimar el modelo:", conditionMessage(fit)),
                                                     paste("lavaan could not fit the model:", conditionMessage(fit)))))
  converged <- lavaan::lavInspect(fit, "converged")
  if (!converged) notes <- c(notes, T("El modelo no converge: los resultados no son fiables.", "The model does not converge: the results are not reliable."))
  pe_warn <- character(0)
  pe <- withCallingHandlers(lavaan::parameterEstimates(fit, standardized = TRUE, level = options$ci_level,
                                                       boot.ci.type = if (boot && options$boot_type == "bca") "bca.simple" else "perc"),
                            warning = function(w) { pe_warn <<- c(pe_warn, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (any(grepl("ambiguous", pe_warn)))
    notes <- c(notes, T(paste("Con efectos igualados, los efectos sin estandarizar son iguales, pero los estandarizados pueden no serlo:",
                              "el \u03b2 de los efectos indirectos que los usan se calcula con el primero de ellos (como lavaan)."),
                        paste("With equal effects, the unstandardized effects are equal, but the standardized ones may not be:",
                              "the \u03b2 of the indirect effects that use them is computed with the first one (as lavaan does).")))
  r2 <- tryCatch(as.list(lavaan::lavInspect(fit, "rsquare")), error = function(e) list())
  fm <- tryCatch(lavaan::fitMeasures(fit), error = function(e) c(npar = NA_real_))
  warn_txt <- unique(res$warnings)
  if (any(grepl("not positive definite|negative variances", warn_txt)))
    notes <- c(notes, T("lavaan avisa de varianzas negativas o de una matriz no definida positiva: revisa el modelo (puede no estar identificado emp\u00edricamente).",
                        "lavaan warns of negative variances or a non-positive-definite matrix: check the model (it may not be empirically identified)."))
  list(fit = fit, pe = pe, r2 = r2, fm = fm, estimator = estimator, boot = boot, notes = notes, n = nrow(X),
       robust = estimator %in% c("MLR", "ULSMV", "WLSMV"))
}

sem_syntax_item <- function(syntax, al, T) {
  inv <- c(al$ov, al$lv)
  legend <- paste(paste0(inv, " = ", names(inv)), collapse = "; ")
  code_block(paste0("# ", legend, "\n", syntax), title = T("Sintaxis de lavaan (con alias)", "lavaan syntax (with aliases)"))
}

# Tablas de resultados.
sem_output <- function(est, spec, al, sx, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) if (is.na(x)) "\u2014" else format_number(x, d, lang, leading_zero = lead)
  inv <- c(al$ov, al$lv); back <- stats::setNames(names(inv), inv)
  pe <- est$pe
  nm <- function(a) unname(ifelse(a %in% names(back), back[a], a))
  ci_col <- T(sprintf("IC %s %%", format_number(100 * options$ci_level, 0, lang)), sprintf("%s%% CI", format_number(100 * options$ci_level, 0, lang)))
  ci_note <- if (est$boot) T(sprintf("IC *bootstrap* (%s, %d r\u00e9plicas).", if (options$boot_type == "bca") "BCa" else T("percentil", "percentile"), options$n_boot),
                             sprintf("Bootstrap CIs (%s, %d replicates).", if (options$boot_type == "bca") "BCa" else "percentile", options$n_boot)) else NULL
  out <- list(); report <- character(0)
  if (length(est$notes)) out <- c(out, list(note(paste(est$notes, collapse = " "))))
  # Ajuste.
  if (isTRUE(options$fit) || isTRUE(options$usrmr) || isTRUE(options$fit_trad) || isTRUE(options$fit_info)) {
    ft <- fa_fit_table(list(list(label = "", fm = est$fm)), options, est$robust, "sem", est$fit, s, lang)
    ft$table$notes <- c(ft$table$notes, T(sprintf("*N* = %d. Estimador: %s.", est$n, est$estimator), sprintf("*N* = %d. Estimator: %s.", est$n, est$estimator)))
    out <- c(out, list(ft$table)); report <- c(report, ft$report)
  }
  est_row <- function(r, label) list(label = label, b = pe$est[r], se = pe$se[r], z = pe$z[r], p = pe$pvalue[r],
                                     ci = if (is.na(pe$ci.lower[r])) "\u2014" else format_ci(pe$ci.lower[r], pe$ci.upper[r], s$decimals, lang),
                                     beta = pe$std.all[r])
  est_cols <- function(first) list(
    res_col("label", first, "text"), res_col("b", "*B*", "number"), res_col("se", T("*ET*", "*SE*"), "number"),
    res_col("z", "*z*", "number"), res_col("p", "*p*", "p"), res_col("ci", ci_col, "text"), res_col("beta", "\u03b2", "number"))
  as_df <- function(rows) do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  # Modelo de medida.
  lat_in <- names(al$lv)
  if (isTRUE(options$measurement) && length(lat_in)) {
    rows <- list()
    for (r in which(pe$op == "=~")) rows[[length(rows) + 1]] <- c(list(factor = nm(pe$lhs[r])), est_row(r, nm(pe$rhs[r])))
    tab <- as_df(rows)
    cols <- c(list(res_col("factor", T("Variable latente", "Latent variable"), "text")), est_cols(T("Indicador", "Indicator")))
    cols[[length(cols)]]$title <- "\u03bb"
    out <- c(out, list(result_table(tab, cols, title = T("Modelo de medida", "Measurement model"),
                                    notes = c(T("\u03bb: carga estandarizada.", "\u03bb: standardized loading."), ci_note))))
  }
  if (isTRUE(options$reliability) && length(lat_in)) {
    om <- tryCatch(sem_omega(est$fit), error = function(e) NULL)
    if (!is.null(om)) {
      tab <- data.frame(factor = nm(names(om)), omega = as.numeric(om), stringsAsFactors = FALSE)
      out <- c(out, list(result_table(tab, list(res_col("factor", T("Variable latente", "Latent variable"), "text"),
                                                res_col("omega", "\u03c9", "number_nolead")),
                                      title = T("Fiabilidad de las variables latentes", "Reliability of the latent variables"),
                                      notes = T(paste("\u03c9 = (\u03a3\u03bb)\u00b2 Var(*F*) / Var(suma de los indicadores), con la varianza implicada por el modelo",
                                                          "(incluye las correlaciones entre errores) y la varianza total de la variable latente."),
                                                    paste("\u03c9 = (\u03a3\u03bb)\u00b2 Var(*F*) / Var(sum of the indicators), with the variance implied by the model",
                                                          "(including the error correlations) and the total variance of the latent variable.")))))
    }
  }
  # Efectos directos.
  reg_rows <- which(pe$op == "~")
  if (isTRUE(options$direct) && length(reg_rows)) {
    rows <- lapply(reg_rows, function(r) est_row(r, paste0(nm(pe$rhs[r]), " \u2192 ", nm(pe$lhs[r]))))
    eq <- vapply(reg_rows, function(r) grepl("^e_", pe$label[r]), TRUE)
    if (any(eq)) for (j in which(eq)) rows[[j]]$label <- paste0(rows[[j]]$label, " (", sub("^e_", "", pe$label[reg_rows[j]]), ")")
    out <- c(out, list(result_table(as_df(rows), est_cols(T("Efecto", "Effect")), title = T("Efectos directos", "Direct effects"),
                                    notes = c(T("\u03b2: coeficiente estandarizado.", "\u03b2: standardized coefficient."),
                                              if (any(eq)) T("Los efectos con la misma letra se estiman iguales.", "Effects with the same letter are estimated as equal."),
                                              ci_note))))
    sig <- Filter(function(r) !is.na(pe$pvalue[r]) && pe$pvalue[r] < .05, reg_rows)
    if (length(sig)) report <- c(report, paste0(T("Efectos directos significativos: ", "Significant direct effects: "),
      paste(vapply(sig, function(r) paste0(nm(pe$rhs[r]), " \u2192 ", nm(pe$lhs[r]), " (\u03b2 = ", fnum(pe$std.all[r], lead = FALSE),
                                          ", *p* ", p_text(pe$pvalue[r], s), ")"), ""), collapse = "; "), "."))
  }
  if (isTRUE(options$r2)) {
    dv <- c(spec$roles$med, spec$roles$endo)
    vals <- vapply(dv, function(v) { a <- inv[[v]]; if (is.null(est$r2[[a]])) NA_real_ else est$r2[[a]] }, 1)
    if (length(dv) && any(!is.na(vals))) {
      out <- c(out, list(result_table(data.frame(var = dv, r2 = vals, stringsAsFactors = FALSE),
                                      list(res_col("var", T("Variable", "Variable"), "text"), res_col("r2", "*R*\u00b2", "number_nolead")),
                                      title = T("Varianza explicada", "Explained variance"))))
    }
  }
  # Efectos indirectos y totales.
  if (isTRUE(options$indirect) && length(sx$defined)) {
    rows <- list()
    for (d in sx$defined) {
      r <- which(pe$op == ":=" & pe$lhs == d$name)
      if (!length(r)) next
      lab <- switch(d$kind,
        indirect = paste(d$path, collapse = " \u2192 "),
        total_indirect = paste0(T("Indirecto total: ", "Total indirect: "), d$path[1], " \u2192 ", d$path[2]),
        total = paste0(T("Total: ", "Total: "), d$path[1], " \u2192 ", d$path[2]))
      rows[[length(rows) + 1]] <- est_row(r, lab)
    }
    if (length(rows)) {
      out <- c(out, list(result_table(as_df(rows), est_cols(T("Efecto", "Effect")), title = T("Efectos indirectos y totales", "Indirect and total effects"),
                                      notes = c(T("Indirecto: producto de los efectos directos del camino. Total: directo m\u00e1s indirectos.",
                                                  "Indirect: product of the direct effects of the path. Total: direct plus indirect effects."),
                                                if (is.null(ci_note)) T("*ET* por el m\u00e9todo delta.", "*SE* by the delta method.") else ci_note))))
      for (d in Filter(function(d) d$kind == "indirect", sx$defined)) {
        r <- which(pe$op == ":=" & pe$lhs == d$name)
        report <- c(report, paste0(T("Efecto indirecto ", "Indirect effect "), paste(d$path, collapse = " \u2192 "), ": *B* = ", fnum(pe$est[r]),
                                   ", ", ci_col, " ", format_ci(pe$ci.lower[r], pe$ci.upper[r], s$decimals, lang), "."))
      }
    }
  }
  if (isTRUE(options$covariances)) {
    rows <- list()
    for (r in which(pe$op == "~~" & pe$lhs %in% c(al$lv, al$ov[spec$observed[spec$observed %in% names(al$ov)]]))) {
      l <- nm(pe$lhs[r]); h <- nm(pe$rhs[r])
      rows[[length(rows) + 1]] <- est_row(r, if (l == h) T(paste0("Varianza de ", l), paste0("Variance of ", l)) else paste0(l, " \u2194 ", h))
    }
    if (length(rows)) {
      cols <- est_cols(T("Par\u00e1metro", "Parameter")); cols[[length(cols)]]$title <- T("Estandarizado", "Standardized")
      out <- c(out, list(result_table(as_df(rows), cols, title = T("Covarianzas y varianzas", "Covariances and variances"),
                                      notes = T("Varianzas residuales en las mediadoras y end\u00f3genas.", "Residual variances in the mediators and endogenous variables."))))
    }
  }
  if (isTRUE(options$mod_indices)) {
    mi <- tryCatch(lavaan::modindices(est$fit, sort. = TRUE), error = function(e) NULL)
    if (!is.null(mi)) {
      mi <- mi[mi$mi >= options$mi_min, , drop = FALSE]
      if (nrow(mi)) {
        lab <- vapply(seq_len(nrow(mi)), function(i) {
          l <- nm(mi$lhs[i]); h <- nm(mi$rhs[i])
          switch(mi$op[i], "=~" = paste0(l, " \u2192 ", h, T(" (carga)", " (loading)")), "~" = paste0(h, " \u2192 ", l), paste0(l, " \u2194 ", h))
        }, "")
        tab <- data.frame(label = lab, mi = mi$mi, epc = mi$sepc.all, stringsAsFactors = FALSE)
        out <- c(out, list(result_table(tab, list(res_col("label", T("Par\u00e1metro", "Parameter"), "text"), res_col("mi", T("\u00cdndice", "Index"), "number"),
                                                  res_col("epc", T("Cambio esperado (estandarizado)", "Expected change (standardized)"), "number")),
                                        title = T("\u00cdndices de modificaci\u00f3n", "Modification indices"),
                                        notes = T(sprintf("Los mayores o iguales que %s, de mayor a menor.", fnum(options$mi_min)),
                                                  sprintf("Those greater than or equal to %s, from largest to smallest.", fnum(options$mi_min))))))
      } else out <- c(out, list(note(T(sprintf("Ning\u00fan \u00edndice de modificaci\u00f3n llega a %s.", fnum(options$mi_min)),
                                       sprintf("No modification index reaches %s.", fnum(options$mi_min))))))
    }
  }
  if (isTRUE(options$syntax_out)) out <- c(out, list(sem_syntax_item(sx$syntax, al, T)))
  if (length(report)) out <- c(out, list(apa_report(report)))
  out
}

# ω de cada variable latente: (Σλ)² Var(F) / Var(suma de sus indicadores), con
# la matriz implicada por el modelo y la varianza total de la latente (en las
# mediadoras y endógenas, no la residual).
sem_omega <- function(fit) {
  est <- lavaan::lavInspect(fit, "est")
  if (is.list(est) && !is.null(est$lambda)) lam <- unclass(est$lambda) else return(NULL)
  covlv <- unclass(lavaan::lavInspect(fit, "cov.lv"))
  imp <- unclass(lavaan::lavInspect(fit, "implied")$cov)
  out <- c()
  for (f in colnames(lam)) {
    it <- rownames(lam)[abs(lam[, f]) > 0]
    if (length(it) < 2) next
    num <- sum(lam[it, f])^2 * covlv[f, f]
    den <- sum(imp[it, it])
    out[[f]] <- num / den
  }
  unlist(out)
}
