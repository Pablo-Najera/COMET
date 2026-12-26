# Análisis de la dimensionalidad ------------------------------------------------------------------
#
# Número de dimensiones (factores) de un conjunto de ítems según varios
# métodos, con una tabla de resumen y el detalle de cada uno. Los métodos
# están en dimensionality.R. Sin el criterio de Kaiser (decisión de Pablo).

analysis_dimensionality <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "dimensionality", menu = "psychometrics", order = 2,
    title = L("An\u00e1lisis de la dimensionalidad", "Dimensionality analysis"),
    keywords = kw(c("numero de factores", "analisis paralelo", "empirical kaiser criterion", "map de velicer", "exploratory graph analysis",
                    "ega", "bootega", "hull", "comparison data", "nest", "unidimensionalidad", "sedimentacion", "autovalores",
                    "estructura interna", "redes"),
                  c("number of factors", "parallel analysis", "empirical kaiser criterion", "velicer's map", "exploratory graph analysis",
                    "ega", "bootega", "hull", "comparison data", "nest", "unidimensionality", "scree", "eigenvalues",
                    "internal structure", "networks")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal"))),
      opt_section("initial",
        opt_choice("cor_type", L("Correlaciones", "Correlations"),
                   list(auto = L("Autom\u00e1ticas", "Automatic"), pearson = L("Pearson", "Pearson"),
                        polychoric = L("Polic\u00f3ricas", "Polychoric")),
                   help = L("Autom\u00e1ticas: polic\u00f3ricas si todos los \u00edtems tienen 7 categor\u00edas o menos; si no, Pearson.",
                            "Automatic: polychoric if every item has 7 or fewer categories; otherwise, Pearson.")),
        opt_number("max_dims", L("M\u00e1ximo de dimensiones que se eval\u00faan", "Maximum number of dimensions evaluated"), 6, min = 1, max = 50, step = 1,
                   help = L("Si el n\u00famero de \u00edtems no permite tantos factores, se eval\u00faan menos.",
                            "If the number of items does not allow that many factors, fewer are evaluated.")),
        opt_number("seed", L("Semilla (m\u00e9todos con simulaci\u00f3n)", "Seed (simulation-based methods)"), 1234, min = 1, max = 1e9, step = 1),
        opt_checkbox("show_spec", L("Columna de detalles en la tabla de resumen", "Details column in the summary table"), TRUE),
        opt_report()),
      opt_section("custom", label = L("M\u00e9todos", "Methods"),
        opt_checkbox("pa", L("An\u00e1lisis paralelo", "Parallel analysis"), TRUE),
        opt_checkbox("map", L("MAP de Velicer", "Velicer's MAP"), TRUE),
        opt_checkbox("ekc", L("Empirical Kaiser criterion", "Empirical Kaiser criterion"), TRUE),
        opt_checkbox("hull", L("Hull", "Hull"), TRUE),
        opt_checkbox("cd", L("Comparison data", "Comparison data"), FALSE),
        opt_checkbox("nest", "NEST", FALSE),
        opt_checkbox("ega", L("Exploratory graph analysis (EGA)", "Exploratory graph analysis (EGA)"), TRUE),
        opt_checkbox("boot_ega", "bootEGA", FALSE),
        opt_checkbox("details", L("Detalle de cada m\u00e9todo", "Details of each method"), FALSE)),
      opt_section("custom", label = L("Opciones de los m\u00e9todos", "Method options"),
        opt_group(L("An\u00e1lisis paralelo", "Parallel analysis"),
          opt_choice("pa_base", L("Autovalores", "Eigenvalues"),
                     list(components = L("De componentes (matriz de correlaciones)", "Of components (correlation matrix)"),
                          factors = L("De factores (matriz reducida)", "Of factors (reduced matrix)"))),
          opt_choice("pa_crit", L("Referencia", "Reference"),
                     list(auto = L("Autom\u00e1tica: media con polic\u00f3ricas; percentil 95 con Pearson",
                                   "Automatic: mean with polychoric; 95th percentile with Pearson"),
                          p95 = L("Percentil 95", "95th percentile"), mean = L("Media", "Mean")),
                     help = L(paste("Con \u00edtems ordinales (polic\u00f3ricas), la media de los autovalores de referencia recupera mejor el",
                                    "n\u00famero de factores que el percentil 95, que tiende a subestimarlo (Garrido, Abad y Ponsoda, 2013)."),
                              paste("With ordinal items (polychoric), the mean of the reference eigenvalues recovers the number of factors",
                                    "better than the 95th percentile, which tends to underestimate it (Garrido, Abad & Ponsoda, 2013)."))),
          opt_choice("pa_data", L("Datos de referencia", "Reference data"),
                     list(permutation = L("Permutaciones de los datos", "Permutations of the data"),
                          normal = L("Normales simulados", "Simulated normal"))),
          opt_number("pa_reps", L("R\u00e9plicas", "Replications"), NA, min = 10, max = 10000, step = 10,
                     auto = function(v, ds) dim_auto_reps(v, ds),
                     help = L(paste("Por defecto, 500 r\u00e9plicas con correlaciones de Pearson y 100 con polic\u00f3ricas (cada r\u00e9plica es mucho m\u00e1s lenta); el n\u00famero que se usar\u00e1 aparece en la caja.",
                                    "M\u00e1s r\u00e9plicas dan un percentil 95 m\u00e1s estable, pero tardan m\u00e1s."),
                              paste("By default, 500 replications with Pearson correlations and 100 with polychoric ones (each replication is much slower); the number that will be used is shown in the box.",
                                    "More replications give a more stable 95th percentile but take longer.")))),
        opt_group(L("Hull", "Hull"),
          opt_choice("hull_fit", L("\u00cdndice de ajuste", "Fit index"),
                     list(caf = L("CAF (ULS)", "CAF (ULS)"), cfi = L("CFI (ML)", "CFI (ML)")))),
        opt_group(L("EGA y bootEGA", "EGA and bootEGA"),
          opt_choice("ega_algorithm", L("Algoritmo de comunidades", "Community algorithm"),
                     list(walktrap = "Walktrap", louvain = "Louvain")),
          opt_choice("boot_type", L("Remuestreo de bootEGA", "bootEGA resampling"),
                     list(parametric = L("Param\u00e9trico (normal)", "Parametric (normal)"), resampling = L("De los casos", "Of cases"))),
          opt_number("boot_reps", L("R\u00e9plicas de bootEGA", "bootEGA replications"), 500, min = 10, max = 10000, step = 10))),
      opt_section("plots",
        opt_checkbox("plot_scree", L("Gr\u00e1fico de sedimentaci\u00f3n (con el an\u00e1lisis paralelo)", "Scree plot (with parallel analysis)"), TRUE),
        opt_checkbox("plot_hull", L("Gr\u00e1fico de Hull", "Hull plot"), FALSE),
        opt_checkbox("plot_network", L("Red de EGA", "EGA network"), FALSE))
    ),
    run = run_dimensionality,
    conditions = list(
      seed = function(v) isTRUE(v$pa) || isTRUE(v$cd) || isTRUE(v$nest) || isTRUE(v$boot_ega),
      pa_base = function(v) isTRUE(v$pa), pa_crit = function(v) isTRUE(v$pa),
      pa_data = function(v) isTRUE(v$pa), pa_reps = function(v) isTRUE(v$pa),
      hull_fit = function(v) isTRUE(v$hull),
      ega_algorithm = function(v) isTRUE(v$ega) || isTRUE(v$boot_ega),
      boot_type = function(v) isTRUE(v$boot_ega), boot_reps = function(v) isTRUE(v$boot_ega),
      plot_hull = function(v) isTRUE(v$hull),
      plot_network = function(v) isTRUE(v$ega))
  )
}

# Tipo de correlación: el elegido o, en automático, policóricas si todos los
# ítems tienen 7 categorías o menos.
dim_resolve_type <- function(X, cor_type) {
  if (!identical(cor_type, "auto")) return(cor_type)
  if (all(apply(X, 2, function(x) { x <- x[!is.na(x)]; all(x == round(x)) && length(unique(x)) <= 7 }))) "polychoric" else "pearson"
}

# Réplicas del análisis paralelo si se deja la caja vacía.
dim_auto_reps <- function(v, ds) {
  type <- v$cor_type %||% "auto"
  if (identical(type, "auto")) {
    items <- intersect(v$items, names(ds$data))
    if (!length(items)) return(NA)
    X <- item_matrix(ds$data, items, ds)
    type <- dim_resolve_type(X, "auto")
  }
  if (identical(type, "polychoric")) 100 else 500
}

run_dimensionality <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  items <- options$items
  if (length(items) < 3) return(results(error_message(T("Elige al menos tres \u00edtems.", "Choose at least three items."))))
  X <- item_matrix(data, items, ctx$dataset)
  cc <- stats::complete.cases(X)
  X <- X[cc, , drop = FALSE]
  n <- nrow(X); p <- ncol(X)
  if (n <= p) return(results(error_message(T("Hay menos casos completos que \u00edtems.", "There are fewer complete cases than items."))))
  if (any(apply(X, 2, stats::sd) == 0)) return(results(error_message(T("Alg\u00fan \u00edtem no var\u00eda.", "Some item has no variance."))))

  # Semilla fija (y se restaura el estado aleatorio al terminar).
  old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (is.null(old_seed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  set.seed(options$seed)

  of <- T("de", "of")
  type <- dim_resolve_type(X, options$cor_type)
  R <- cached("cor", list(X, type), dim_cor(X, type))
  dimnames(R) <- list(items, items)
  pd <- min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) > 0
  if (!pd) R <- psych::cor.smooth(R)
  max_m <- if (is.finite(options$max_dims)) options$max_dims else 6
  max_m <- min(max_m, max(which(efa_df(p, 0:p) >= 0)) - 1, p - 1)
  type_txt <- if (type == "polychoric") T("polic\u00f3ricas", "polychoric") else T("de Pearson", "Pearson")
  out <- list(); summ <- list(); report <- character(0); details <- list(); plots <- list()
  add <- function(method, k, crit) summ[[length(summ) + 1]] <<- data.frame(method = method, n = k, crit = crit, stringsAsFactors = FALSE)

  pa <- NULL
  if (is.null(options$pa_reps) || is.na(options$pa_reps)) options$pa_reps <- if (type == "polychoric") 100 else 500
  if (is.null(options$pa_crit) || options$pa_crit == "auto") options$pa_crit <- if (type == "polychoric") "mean" else "p95"
  if (isTRUE(options$pa) || isTRUE(options$hull) || isTRUE(options$plot_scree)) {
    pa <- cached("pa", list(X, R, type, options$pa_base, options$pa_crit, options$pa_reps, options$pa_data, options$seed), {
      set.seed(options$seed)
      parallel_analysis(X, R, type, options$pa_base, options$pa_crit, options$pa_reps, options$pa_data,
                        progress = make_progress(T("an\u00e1lisis paralelo", "parallel analysis"), of))
    })
  }
  if (isTRUE(options$pa)) {
    add(T("An\u00e1lisis paralelo", "Parallel analysis"), pa$n,
        paste0(if (options$pa_base == "components") T("Componentes", "Components") else T("Factores", "Factors"), ", ",
               if (options$pa_crit == "p95") T("percentil 95", "95th percentile") else T("media", "mean"), ", ",
               if (options$pa_data == "permutation") T("permutaciones", "permutations") else T("datos normales", "normal data"),
               " (", options$pa_reps, T(" r\u00e9plicas)", " replications)")))
    if (isTRUE(options$details)) {
      k <- min(p, max_m + 2)
      tb <- data.frame(dim = seq_len(k), obs = pa$obs[seq_len(k)], ref = pa$ref[seq_len(k)])
      attr(tb, "values") <- tb
      details[[length(details) + 1]] <- result_table(tb, list(
        res_col("dim", T("Dimensi\u00f3n", "Dimension"), "integer"), res_col("obs", T("Autovalor observado", "Observed eigenvalue"), "number"),
        res_col("ref", if (options$pa_crit == "p95") T("Percentil 95", "95th percentile") else T("Media", "Mean"), "number")),
        title = T("An\u00e1lisis paralelo", "Parallel analysis"),
        notes = T("Se retienen las dimensiones hasta la primera cuyo autovalor observado no supera al de referencia.",
                  "Dimensions are retained up to the first whose observed eigenvalue does not exceed the reference."))
    }
  }
  if (isTRUE(options$map)) {
    mp <- velicer_map(R)
    add(T("MAP de Velicer (*r*\u00b2)", "Velicer's MAP (*r*\u00b2)"), mp$n2,
        "Velicer (1976)")
    add(T("MAP de Velicer (*r*\u2074)", "Velicer's MAP (*r*\u2074)"), mp$n4,
        T("Velicer et al. (2000)", "Velicer et al. (2000)"))
    if (isTRUE(options$details)) {
      tb <- mp$table[mp$table$m <= max_m, ]
      attr(tb, "values") <- tb
      details[[length(details) + 1]] <- result_table(tb, list(
        res_col("m", T("Componentes parcializados", "Components partialled out"), "integer"),
        res_col("map2", "MAP (*r*\u00b2)", "number_nolead"), res_col("map4", "MAP (*r*\u2074)", "number_nolead")),
        title = T("MAP de Velicer", "Velicer's MAP"), notes = T("N\u00famero de dimensiones: el que da el m\u00ednimo.", "Number of dimensions: the one giving the minimum."))
    }
  }
  if (isTRUE(options$ekc)) {
    ek <- ekc(R, n)
    add(T("Empirical Kaiser criterion", "Empirical Kaiser criterion"), ek$n,
        T("Braeken y van Assen (2017)", "Braeken and van Assen (2017)"))
    if (isTRUE(options$details)) {
      k <- min(p, max_m + 2)
      tb <- data.frame(dim = seq_len(k), obs = ek$obs[seq_len(k)], ref = ek$ref[seq_len(k)])
      attr(tb, "values") <- tb
      details[[length(details) + 1]] <- result_table(tb, list(
        res_col("dim", T("Dimensi\u00f3n", "Dimension"), "integer"), res_col("obs", T("Autovalor", "Eigenvalue"), "number"),
        res_col("ref", T("Referencia", "Reference"), "number")),
        title = "Empirical Kaiser criterion",
        notes = T("Se retienen las dimensiones hasta la primera cuyo autovalor no supera su referencia.",
                  "Dimensions are retained up to the first whose eigenvalue does not exceed its reference."))
    }
  }
  hl <- NULL
  if (isTRUE(options$hull) || isTRUE(options$plot_hull)) {
    # Límite superior: análisis paralelo con factores más uno (el ya hecho, si
    # es con factores; si no, uno rápido con datos normales).
    pa_f <- if (!is.null(pa) && options$pa_base == "factors") pa$n else
      cached("pa", list(X, R, "hull-bound", options$seed), { set.seed(options$seed); parallel_analysis(X, R, "pearson", "factors", "p95", 200, "normal")$n })
    up <- min(max(pa_f, 1) + 1, max_m)
    if (up < 2) up <- min(2, max_m)
    hl <- cached("hull", list(R, n, up, options$hull_fit), hull_method(R, n, up, options$hull_fit))
    fit_lab <- if (options$hull_fit == "caf") "CAF" else "CFI"
    if (isTRUE(options$hull)) add("Hull", hl$n, paste0(fit_lab, T(" (Lorenzo-Seva et al., 2011)", " (Lorenzo-Seva et al., 2011)")))
    if (isTRUE(options$details) && isTRUE(options$hull)) {
      tb <- hl$table
      attr(tb, "values") <- tb
      details[[length(details) + 1]] <- result_table(tb, list(
        res_col("m", T("Factores", "Factors"), "integer"), res_col("f", fit_lab, "number_nolead"), res_col("df", T("*gl*", "*df*"), "integer"),
        res_col("st", "*st*", "number")),
        title = "Hull",
        notes = T(paste0("Hasta ", up, " factores (los del an\u00e1lisis paralelo con factores m\u00e1s uno). *st*: cociente entre pendientes, solo en la frontera convexa."),
                  paste0("Up to ", up, " factors (those from parallel analysis with factors plus one). *st*: ratio of slopes, only on the convex hull.")))
    }
  }
  if (isTRUE(options$cd)) {
    cd <- cached("cd", list(X, max_m, options$seed), {
      set.seed(options$seed)
      comparison_data(X, max_m, progress = make_progress(T("comparison data, factores", "comparison data, factors"), of))
    })
    add("Comparison data", cd$n, dec_text(T("Ruscio y Roche (2012); \u03b1 = .30", "Ruscio and Roche (2012); \u03b1 = .30"), p = TRUE))
    if (isTRUE(options$details)) {
      tb <- cd$table
      attr(tb, "values") <- tb
      details[[length(details) + 1]] <- result_table(tb, list(
        res_col("m", T("Factores", "Factors"), "integer"), res_col("rmsr", T("RMSR media de los autovalores", "Mean eigenvalue RMSR"), "number"),
        res_col("p", T("*p* (frente a un factor menos)", "*p* (vs. one factor fewer)"), "p")),
        title = "Comparison data",
        notes = T("Con correlaciones de Pearson; 10 000 casos por poblaci\u00f3n y 500 muestras.", "With Pearson correlations; 10,000 cases per population and 500 samples."))
    }
  }
  if (isTRUE(options$nest)) {
    ne <- cached("nest", list(R, n, max_m, options$seed), {
      set.seed(options$seed)
      nest_method(R, n, max_m, progress = make_progress("NEST", of))
    })
    add("NEST", ne$n, T("Achim (2017); percentil 95", "Achim (2017); 95th percentile"))
    if (isTRUE(options$details)) {
      tb <- ne$table; tb$dim <- tb$m + 1
      attr(tb, "values") <- tb
      details[[length(details) + 1]] <- result_table(tb, list(
        res_col("m", T("Factores del modelo", "Model factors"), "integer"), res_col("dim", T("Autovalor n.\u00ba", "Eigenvalue no."), "integer"),
        res_col("eig", T("Observado", "Observed"), "number"), res_col("ref", T("Percentil 95", "95th percentile"), "number")),
        title = "NEST", notes = T("1000 muestras normales simuladas del modelo factorial (ML) de cada fila.",
                                  "1,000 simulated normal samples from the (ML) factor model of each row."))
    }
  }
  eg <- NULL
  if (isTRUE(options$ega) || isTRUE(options$boot_ega) || isTRUE(options$plot_network)) {
    eg <- cached("ega", list(R, n, options$ega_algorithm), ega(R, n, options$ega_algorithm))
  }
  if (isTRUE(options$ega)) {
    add("EGA", eg$n, paste0(T("Lazo gr\u00e1fico (EBIC) y ", "Graphical lasso (EBIC) and "), if (options$ega_algorithm == "walktrap") "walktrap" else "Louvain"))
  }
  bt <- NULL
  if (isTRUE(options$boot_ega)) {
    bt <- cached("bootega", list(X, R, type, eg$membership, options$boot_reps, options$boot_type, options$ega_algorithm, options$seed), {
      set.seed(options$seed)
      boot_ega(X, R, type, eg$membership, options$boot_reps, options$boot_type, options$ega_algorithm,
               progress = make_progress("bootEGA", of))
    })
    add("bootEGA", stats::median(bt$dims), T(paste0("Mediana de ", bt$reps, " r\u00e9plicas ", if (options$boot_type == "parametric") "param\u00e9tricas" else "de los casos"),
                                             paste0("Median of ", bt$reps, if (options$boot_type == "parametric") " parametric" else " case", " replications")))
  }

  if (length(summ)) {
    st <- do.call(rbind, summ)
    attr(st, "values") <- st
    out[[length(out) + 1]] <- result_table(st, c(list(
      res_col("method", T("M\u00e9todo", "Method"), "text"), res_col("n", T("Dimensiones", "Dimensions"), "integer")),
      if (isTRUE(options$show_spec)) list(res_col("crit", T("Detalles", "Details"), "text"))),
      title = T("N\u00famero de dimensiones", "Number of dimensions"),
      notes = c(T(sprintf("*N* = %d; %d \u00edtems; correlaciones %s.", n, p, type_txt), sprintf("*N* = %d; %d items; %s correlations.", n, p, type_txt)),
                if (any(!cc)) T(sprintf("Se excluyen %d casos con alg\u00fan valor perdido.", sum(!cc)), sprintf("%d cases with any missing value are excluded.", sum(!cc))),
                if (!pd) T("La matriz de correlaciones no era definida positiva y se suaviz\u00f3 (psych::cor.smooth).",
                           "The correlation matrix was not positive definite and was smoothed (psych::cor.smooth)."),
                if (any(c(isTRUE(options$cd), isTRUE(options$nest))) && type == "polychoric")
                  T("Comparison data y NEST usan correlaciones de Pearson en sus simulaciones.", "Comparison data and NEST use Pearson correlations in their simulations."),
                T(sprintf("Semilla: %s.", format(options$seed, scientific = FALSE)), sprintf("Seed: %s.", format(options$seed, scientific = FALSE)))))
    report <- c(report, paste0(T("N\u00famero de dimensiones: ", "Number of dimensions: "),
                               paste(paste0(gsub("[*]", "", st$method), " = ", st$n), collapse = "; "), "."))
  } else {
    out[[length(out) + 1]] <- note(T("Elige alg\u00fan m\u00e9todo.", "Choose some method."))
  }
  if (!is.null(eg) && isTRUE(options$ega)) {
    et <- data.frame(item = items, dim = ifelse(is.na(eg$membership), "\u2014", as.character(eg$membership)), stringsAsFactors = FALSE)
    if (!is.null(bt)) et$stab <- bt$stability
    attr(et, "values") <- et
    out[[length(out) + 1]] <- result_table(et, c(list(res_col("item", T("\u00cdtem", "Item"), "text"), res_col("dim", T("Dimensi\u00f3n", "Dimension"), "text")),
      if (!is.null(bt)) list(res_col("stab", T("Estabilidad (bootEGA)", "Stability (bootEGA)"), "number_nolead"))),
      title = T("Dimensiones de EGA", "EGA dimensions"),
      notes = c(if (eg$unidimensional) T("La comprobaci\u00f3n de unidimensionalidad (Louvain sobre las correlaciones) indica una sola dimensi\u00f3n.",
                                         "The unidimensionality check (Louvain on the correlations) indicates a single dimension."),
                if (anyNA(eg$membership)) T("\u2014: \u00edtem sin conexiones en la red.", "\u2014: item with no connections in the network."),
                if (!is.null(bt)) T("Estabilidad: proporci\u00f3n de r\u00e9plicas en que el \u00edtem queda en su dimensi\u00f3n de EGA.",
                                    "Stability: proportion of replications in which the item falls in its EGA dimension."),
                T(paste0("Red: lazo gr\u00e1fico elegido por EBIC (\u03b3 = ", format_number(.5, 1, lang), ", \u03bb = ", fnum(eg$lambda, 3), ")."),
                  paste0("Network: graphical lasso chosen by EBIC (\u03b3 = 0.5, \u03bb = ", fnum(eg$lambda, 3), ")."))))
  }
  if (!is.null(bt)) {
    tb <- as.data.frame(table(bt$dims), stringsAsFactors = FALSE)
    names(tb) <- c("dims", "freq")
    tb$pct <- 100 * tb$freq / bt$reps
    attr(tb, "values") <- tb
    q <- stats::quantile(bt$dims, c(.025, .975), names = FALSE)
    out[[length(out) + 1]] <- result_table(tb, list(
      res_col("dims", T("Dimensiones", "Dimensions"), "text"), res_col("freq", T("Frecuencia", "Frequency"), "integer"),
      res_col("pct", "%", "percent")),
      title = T("Dimensiones en las r\u00e9plicas de bootEGA", "Dimensions across bootEGA replications"),
      notes = T(sprintf("%d r\u00e9plicas; mediana = %s; percentiles 2.5 y 97.5: %s y %s.", bt$reps, fnum(stats::median(bt$dims), 0), fnum(q[1], 0), fnum(q[2], 0)),
                sprintf("%d replications; median = %s; 2.5th and 97.5th percentiles: %s and %s.", bt$reps, fnum(stats::median(bt$dims), 0), fnum(q[1], 0), fnum(q[2], 0))))
  }
  out <- c(out, details)
  out[[length(out) + 1]] <- apa_report(report)

  # Gráficos
  if (isTRUE(options$plot_scree)) {
    k <- min(p, max(max_m + 2, 6))
    df <- data.frame(dim = rep(seq_len(k), 2), value = c(pa$obs[seq_len(k)], pa$ref[seq_len(k)]),
                     serie = rep(c(T("Observados", "Observed"), T("An\u00e1lisis paralelo", "Parallel analysis")), each = k))
    df$serie <- factor(df$serie, levels = unique(df$serie))
    pl <- ggplot2::ggplot(df, ggplot2::aes(x = .data$dim, y = .data$value, linetype = .data$serie, shape = .data$serie)) +
      ggplot2::geom_line() + ggplot2::geom_point(fill = "white", size = 2.2) +
      ggplot2::scale_shape_manual(values = c(16, 21)) + ggplot2::scale_linetype_manual(values = c("solid", "dashed")) +
      ggplot2::scale_x_continuous(breaks = seq_len(k)) + ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = T("Dimensi\u00f3n", "Dimension"), y = T("Autovalor", "Eigenvalue"), linetype = NULL, shape = NULL) +
      theme_apa() + ggplot2::theme(legend.position = c(.98, .98), legend.justification = c(1, 1))
    plots[[length(plots) + 1]] <- result_plot(pl, title = T("Gr\u00e1fico de sedimentaci\u00f3n", "Scree plot"), width = 5.5, height = 3.8)
  }
  if (isTRUE(options$plot_hull) && !is.null(hl)) plots[[length(plots) + 1]] <- hull_plot(hl, options$hull_fit, lang)
  if (isTRUE(options$plot_network) && !is.null(eg)) plots[[length(plots) + 1]] <- ega_plot(eg, items, lang)
  do.call(results, c(out, plots))
}

# Disposición de Fruchterman y Reingold (1991) para dibujar la red.
fr_layout <- function(A, iter = 500) {
  n <- ncol(A)
  ang <- 2 * pi * (seq_len(n) - 1) / n
  pos <- cbind(cos(ang), sin(ang))
  k <- sqrt(4 / n)
  temp <- .2
  for (it in seq_len(iter)) {
    d <- as.matrix(stats::dist(pos)) + 1e-9
    dx <- outer(pos[, 1], pos[, 1], "-"); dy <- outer(pos[, 2], pos[, 2], "-")
    rep_f <- k^2 / d; att <- A * d^2 / k
    f <- (rep_f - att) / d
    diag(f) <- 0
    disp <- cbind(rowSums(f * dx), rowSums(f * dy))
    len <- sqrt(rowSums(disp^2)) + 1e-9
    pos <- pos + disp / len * pmin(len, temp)
    temp <- temp * .99
  }
  pos
}

ega_plot <- function(eg, items, lang) {
  T <- function(es, en) if (lang == "es") es else en
  W <- eg$network
  A <- abs(W)
  pos <- fr_layout(A / max(c(A, 1e-9)))
  ed <- which(upper.tri(W) & W != 0, arr.ind = TRUE)
  edges <- data.frame(x = pos[ed[, 1], 1], y = pos[ed[, 1], 2], xend = pos[ed[, 2], 1], yend = pos[ed[, 2], 2],
                      w = abs(W[ed]), sign = ifelse(W[ed] > 0, "+", "\u2212"))
  memb <- ifelse(is.na(eg$membership), "\u2014", as.character(eg$membership))
  nodes <- data.frame(x = pos[, 1], y = pos[, 2], item = items, dim = factor(memb))
  st <- current_style()
  pl <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = edges, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend,
                                                     linewidth = .data$w, colour = .data$sign), alpha = .8) +
    ggplot2::scale_colour_manual(values = c("+" = "#3b6ea5", "\u2212" = "#b4574b"), guide = "none") +
    ggplot2::scale_linewidth(range = c(.3, 2.5), guide = "none") +
    ggplot2::geom_point(data = nodes, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$dim), shape = 21, size = 9, colour = "black") +
    ggplot2::scale_fill_manual(values = palette_values(st$palette, nlevels(nodes$dim)), name = T("Dimensi\u00f3n", "Dimension")) +
    ggplot2::geom_text(data = nodes, ggplot2::aes(x = .data$x, y = .data$y, label = .data$item), size = text_size(2.6)) +
    ggplot2::coord_equal(clip = "off") + ggplot2::theme_void(base_size = st$size, base_family = plot_family(st$font)) +
    ggplot2::theme(legend.position = "right", plot.margin = ggplot2::margin(10, 10, 10, 10))
  result_plot(pl, title = T("Red de EGA", "EGA network"), width = 6, height = 5)
}

# Gráfico de Hull: ajuste frente a grados de libertad, con la frontera convexa
# y la solución elegida.
hull_plot <- function(hl, fit, lang) {
  T <- function(es, en) if (lang == "es") es else en
  tb <- hl$table[!is.na(hl$table$f), ]
  front <- hl$front
  tb$sel <- !is.na(hl$n) & tb$m == hl$n
  fit_lab <- if (fit == "caf") "CAF" else "CFI"
  pl <- ggplot2::ggplot(tb, ggplot2::aes(x = .data$df, y = .data$f)) +
    ggplot2::geom_line(data = front, colour = "grey40", linetype = "dashed") +
    ggplot2::geom_point(ggplot2::aes(shape = .data$sel), size = 2.6, fill = "white") +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 16), guide = "none") +
    ggplot2::geom_text(ggplot2::aes(label = .data$m), vjust = -1, size = text_size(3.2)) +
    ggplot2::scale_x_reverse() + ggplot2::scale_y_continuous(labels = axis_labels(lang), expand = ggplot2::expansion(mult = c(.05, .12))) +
    ggplot2::labs(x = T("Grados de libertad", "Degrees of freedom"), y = fit_lab) + theme_apa()
  result_plot(pl, title = T("Gr\u00e1fico de Hull", "Hull plot"), width = 5.5, height = 3.8,
              note = T("Cada punto es una soluci\u00f3n con el n\u00famero de factores indicado; en negro, la elegida. L\u00ednea discontinua: frontera convexa.",
                       "Each point is a solution with the number of factors shown; in black, the chosen one. Dashed line: convex hull."))
}
