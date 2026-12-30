# Descriptivos ---------------------------------------------------------------------
#
# Estadísticos descriptivos de variables continuas, ordinales y nominales, con
# separación por varias variables de agrupación, pruebas de normalidad,
# tablas de frecuencias (combinables), casos extremos, gráficos y guardado de
# puntuaciones típicas.
#
# Fórmulas:
# - Varianza y DT con denominador n - 1.
# - Asimetría (G1) y curtosis (G2, exceso respecto a la normal) y sus errores
#   típicos con las fórmulas de SPSS (Joanes y Gill, 1998).
# - Cuantiles: tipo 6 de Hyndman y Fan (promedio ponderado, como SPSS) por
#   defecto, o tipo 7 (R y Excel).
# - En variables ordinales, mediana, cuartiles y percentiles se calculan sobre
#   el orden de las categorías (tipo 1: la categoría en la que se alcanza la
#   proporción acumulada).

analysis_descriptives <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "descriptives",
    title = L("Descriptivos", "Descriptives"),
    menu = "descriptives",
    order = 1,
    keywords = kw(
      c("media", "mediana", "moda", "desviacion tipica", "varianza", "rango", "minimo", "maximo",
        "asimetria", "curtosis", "percentiles", "cuartiles", "error tipico", "intervalo de confianza",
        "coeficiente de variacion", "media recortada", "normalidad", "shapiro-wilk", "kolmogorov-smirnov",
        "lilliefors", "tabla de frecuencias", "porcentajes", "casos extremos", "atipicos", "puntuaciones z",
        "histograma", "diagrama de caja", "estadisticos descriptivos"),
      c("mean", "median", "mode", "standard deviation", "variance", "range", "minimum", "maximum",
        "skewness", "kurtosis", "percentiles", "quartiles", "standard error", "confidence interval",
        "coefficient of variation", "trimmed mean", "normality", "shapiro-wilk", "kolmogorov-smirnov",
        "lilliefors", "frequency table", "percentages", "extreme values", "outliers", "z scores",
        "histogram", "box plot", "descriptive statistics")
    ),
    options = list(
      opt_section("variables",
        opt_variables("vars", L("Variables", "Variables"), measures = c("continuous", "ordinal", "nominal")),
        opt_variables("split_by", L("Separar por", "Split by"), measures = c("nominal", "ordinal"),
                      multiple = TRUE, required = FALSE)
      ),
      opt_section("initial",
        opt_choice("layout", L("Disposici\u00f3n de la tabla", "Table layout"),
                   list(rows = L("Variables en filas", "Variables in rows"),
                        columns = L("Variables en columnas", "Variables in columns"))),
        opt_choice("missing", L("Valores perdidos", "Missing values"),
                   list(pairwise = L("Excluir casos variable a variable", "Exclude cases variable by variable"),
                        listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"))),
        opt_checkbox("total", L("A\u00f1adir el total (sin separar)", "Add the total (not split)"), FALSE),
        opt_report()
      ),
      opt_section("custom", label = L("Estad\u00edsticos", "Statistics"),
        opt_group(L("Tama\u00f1o", "Sample size"),
          opt_checkbox("n", L("N v\u00e1lido", "Valid N"), TRUE),
          opt_checkbox("missing_n", L("Perdidos", "Missing"), TRUE)
        ),
        opt_group(L("Tendencia central", "Central tendency"),
          opt_checkbox("mean", L("Media", "Mean"), TRUE),
          opt_checkbox("median", L("Mediana", "Median"), TRUE),
          opt_checkbox("mode", L("Moda", "Mode"), FALSE),
          opt_checkbox("trimmed", L("Media recortada", "Trimmed mean"), FALSE),
          opt_number("trim_pct", L("Recorte por cada extremo (%)", "Trimming at each end (%)"), 5, min = 0, max = 49, step = 1)
        ),
        opt_group(L("Dispersi\u00f3n", "Dispersion"),
          opt_checkbox("sd", L("Desviaci\u00f3n t\u00edpica", "Standard deviation"), TRUE),
          opt_checkbox("variance", L("Varianza", "Variance"), FALSE),
          opt_checkbox("min", L("M\u00ednimo", "Minimum"), TRUE),
          opt_checkbox("max", L("M\u00e1ximo", "Maximum"), TRUE),
          opt_checkbox("range", L("Rango", "Range"), FALSE),
          opt_checkbox("iqr", L("Amplitud intercuartil", "Interquartile range"), FALSE),
          opt_checkbox("cv", L("Coeficiente de variaci\u00f3n", "Coefficient of variation"), FALSE),
          opt_checkbox("se", L("Error t\u00edpico de la media", "Standard error of the mean"), FALSE)
        ),
        opt_group(L("Intervalo de confianza de la media", "Confidence interval for the mean"),
          opt_checkbox("ci", L("Intervalo de confianza", "Confidence interval"), FALSE),
          opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1)
        ),
        opt_group(L("Posici\u00f3n", "Position"),
          opt_checkbox("quartiles", L("Cuartiles", "Quartiles"), FALSE),
          opt_checkbox("percentiles_on", L("Percentiles", "Percentiles"), FALSE),
          opt_text("percentiles", L("Percentiles (separados por espacios)", "Percentiles (separated by spaces)"),
                   "10 90", placeholder = "10 90")
        ),
        opt_group(L("Forma", "Shape"),
          opt_checkbox("skew", L("Asimetr\u00eda", "Skewness"), FALSE),
          opt_checkbox("kurt", L("Curtosis", "Kurtosis"), FALSE),
          opt_checkbox("shape_se", L("Errores t\u00edpicos y cocientes z", "Standard errors and z ratios"), FALSE)
        ),
        opt_group(L("Otros", "Other"),
          opt_checkbox("sum", L("Suma", "Sum"), FALSE)
        )
      ),
      opt_section("custom", label = L("Tablas de frecuencias", "Frequency tables"),
        opt_checkbox("freq", L("Tablas de frecuencias de las variables ordinales y continuas",
                               "Frequency tables for ordinal and continuous variables"), FALSE,
                     help = L("Las variables nominales siempre muestran su tabla de frecuencias.",
                              "Nominal variables always show their frequency table.")),
        opt_checkbox("freq_combine", L("Combinar las variables con las mismas categor\u00edas en una tabla",
                                       "Combine variables with the same categories in one table"), FALSE),
        opt_checkbox("freq_missing", L("Mostrar los valores perdidos", "Show missing values"), TRUE)
      ),
      opt_section("assumptions",
        opt_group(L("Normalidad", "Normality"), columns = 1,
          opt_checkbox("shapiro", L("Shapiro-Wilk", "Shapiro-Wilk"), TRUE),
          opt_checkbox("lilliefors", L("Kolmogorov-Smirnov (correcci\u00f3n de Lilliefors)",
                                       "Kolmogorov-Smirnov (Lilliefors correction)"), FALSE)
        )
      ),
      opt_section("advanced",
        opt_choice("quantile_type", L("C\u00e1lculo de los cuantiles", "Quantile method"),
                   list(type6 = L("Promedio ponderado (tipo 6; SPSS)", "Weighted average (type 6; SPSS)"),
                        type7 = L("Interpolaci\u00f3n lineal (tipo 7; R y Excel)", "Linear interpolation (type 7; R and Excel)"))),
        opt_group(L("Casos extremos", "Extreme values"),
          opt_checkbox("extremes", L("Mostrar los casos extremos", "Show extreme values"), FALSE),
          opt_number("extremes_n", L("N\u00famero de casos por extremo", "Number of cases at each end"), 5, min = 1, max = 50, step = 1),
          opt_choice("outlier_rule", L("Criterio de at\u00edpico", "Outlier criterion"),
                     list(iqr15 = L("M\u00e1s de 1.5 AIQ desde los cuartiles", "More than 1.5 IQR beyond the quartiles"),
                          iqr3 = L("M\u00e1s de 3 AIQ desde los cuartiles", "More than 3 IQR beyond the quartiles"),
                          z3 = L("|z| > 3", "|z| > 3"))),
          opt_variables("id_var", L("Identificador de los casos", "Case identifier"),
                        measures = c("id", "nominal", "ordinal", "continuous"), multiple = FALSE, required = FALSE)
        )
      ),
      opt_section("plots",
        opt_group(L("Variables continuas", "Continuous variables"),
          opt_checkbox("plot_hist", L("Histograma", "Histogram"), FALSE),
          opt_checkbox("plot_hist_normal", L("Con curva normal", "With normal curve"), FALSE),
          opt_checkbox("plot_hist_density", L("Con curva de densidad", "With density curve"), FALSE),
          opt_checkbox("plot_box", L("Diagrama de caja", "Box plot"), FALSE),
          opt_checkbox("plot_y0", L("Iniciar el eje Y en 0 (diagrama de caja)", "Start the Y axis at 0 (box plot)"), FALSE),
          opt_checkbox("plot_qq", L("Gr\u00e1fico Q-Q", "Q-Q plot"), FALSE)
        ),
        opt_group(L("Variables categ\u00f3ricas", "Categorical variables"),
          opt_checkbox("plot_bar", L("Diagrama de barras", "Bar chart"), FALSE)
        )
      ),
      opt_section("save",
        opt_checkbox("save_z", L("Puntuaciones t\u00edpicas (z) de las variables continuas",
                                 "Standard scores (z) of the continuous variables"), FALSE)
      )
    ),
    run = run_descriptives,
    conditions = list(
      total = function(v) length(v$split_by) > 0,
      trim_pct = function(v) isTRUE(v$trimmed),
      ci_level = function(v) isTRUE(v$ci),
      percentiles = function(v) isTRUE(v$percentiles_on),
      shape_se = function(v) isTRUE(v$skew) || isTRUE(v$kurt),
      extremes_n = function(v) isTRUE(v$extremes),
      outlier_rule = function(v) isTRUE(v$extremes),
      id_var = function(v) isTRUE(v$extremes),
      plot_hist_normal = function(v) isTRUE(v$plot_hist),
      plot_hist_density = function(v) isTRUE(v$plot_hist),
      plot_y0 = function(v) isTRUE(v$plot_box))
  )
}

# Cálculo ----------------------------------------------------------------------------

desc_quantile <- function(x, probs, type) {
  if (!length(x)) return(rep(NA_real_, length(probs)))
  unname(stats::quantile(x, probs, type = type, names = FALSE))
}

# Asimetría G1 y curtosis G2 con sus errores típicos (fórmulas de SPSS).
desc_shape <- function(x) {
  n <- length(x)
  out <- list(skew = NA_real_, skew_se = NA_real_, kurt = NA_real_, kurt_se = NA_real_)
  s <- stats::sd(x)
  if (n < 3 || is.na(s) || s == 0) return(out)
  z <- (x - mean(x)) / s
  out$skew <- n / ((n - 1) * (n - 2)) * sum(z^3)
  out$skew_se <- sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3)))
  if (n >= 4) {
    out$kurt <- n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4) - 3 * (n - 1)^2 / ((n - 2) * (n - 3))
    out$kurt_se <- 2 * out$skew_se * sqrt((n^2 - 1) / ((n - 3) * (n + 5)))
  }
  out
}

# Moda: el valor (o categoría) más frecuente. Si hay varios, el menor (o el
# primero en el orden de las categorías), indicando que hay varios.
desc_mode <- function(x) {
  if (!length(x)) return(list(value = NA, multiple = FALSE))
  tab <- table(x)
  if (is.factor(x)) tab <- tab[tab > 0]
  top <- names(tab)[tab == max(tab)]
  value <- if (is.numeric(x)) min(as.numeric(top)) else top[1]
  list(value = value, multiple = length(top) > 1)
}

# Cuantiles de una variable ordinal: categoría en la que se alcanza la
# proporción acumulada.
ordinal_quantile <- function(f, probs) {
  codes <- as.integer(f)
  vapply(probs, function(p) {
    if (!length(codes)) return(NA_character_)
    levels(f)[unname(stats::quantile(codes, p, type = 1, names = FALSE))]
  }, "")
}

parse_percentiles <- function(text) {
  p <- suppressWarnings(as.numeric(chartr(",", ".", strsplit(trimws(text), "[;[:space:]]+")[[1]])))
  sort(unique(p[!is.na(p) & p > 0 & p < 100]))
}

run_descriptives <- function(data, options, ctx) {
  lang <- ctx$lang
  s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  ds <- ctx$dataset
  vars <- options$vars
  split <- options$split_by
  measure <- vapply(vars, function(v) ds$vars[[v]]$measure, "")
  qtype <- if (options$quantile_type == "type7") 7 else 6
  notes <- character(0)

  # Casos: perdidos en las variables de agrupación y exclusión por casos.
  keep <- rep(TRUE, nrow(data))
  if (length(split)) {
    keep <- stats::complete.cases(data[split])
    if (any(!keep)) notes <- c(notes, T(
      sprintf("Se excluyen %d casos con valores perdidos en las variables de agrupaci\u00f3n.", sum(!keep)),
      sprintf("%d cases with missing values in the grouping variables are excluded.", sum(!keep))))
  }
  if (options$missing == "listwise") {
    complete <- stats::complete.cases(data[vars])
    if (any(keep & !complete)) notes <- c(notes, T(
      sprintf("Se excluyen %d casos con alg\u00fan valor perdido en las variables analizadas.", sum(keep & !complete)),
      sprintf("%d cases with a missing value in any analyzed variable are excluded.", sum(keep & !complete))))
    keep <- keep & complete
  }
  d <- data[keep, , drop = FALSE]

  # Grupos: combinaciones observadas de las variables de agrupación, en el
  # orden de sus categorías.
  groups <- list(list(label = character(0), rows = seq_len(nrow(d))))
  if (length(split)) {
    g <- interaction(d[split], drop = TRUE, lex.order = TRUE, sep = "\u0001")
    groups <- lapply(levels(g), function(l) list(label = strsplit(l, "\u0001", fixed = TRUE)[[1]], rows = which(g == l)))
    if (isTRUE(options$total)) groups <- c(groups, list(list(label = rep(T("Total", "Total"), length(split)),
                                                             rows = seq_len(nrow(d)))))
  }

  pct <- if (isTRUE(options$percentiles_on)) parse_percentiles(options$percentiles) else numeric(0)
  conf <- options$ci_level / 100
  multiple_modes <- FALSE

  # Estadísticos que se muestran, en orden.
  stat_defs <- list()
  add_def <- function(id, title, format = "number") stat_defs[[length(stat_defs) + 1]] <<- list(id = id, title = title, format = format)
  if (options$n) add_def("n", "*N*", "integer")
  if (options$missing_n) add_def("missing_n", T("Perdidos", "Missing"), "integer")
  if (options$mean) add_def("mean", T("Media", "Mean"))
  if (options$ci) {
    add_def("ci_low", T(sprintf("IC %s %% (inf.)", level_text(options$ci_level, lang)), sprintf("%s%% CI (lower)", level_text(options$ci_level, lang))))
    add_def("ci_high", T(sprintf("IC %s %% (sup.)", level_text(options$ci_level, lang)), sprintf("%s%% CI (upper)", level_text(options$ci_level, lang))))
  }
  if (options$trimmed) add_def("trimmed", T(sprintf("Media recortada (%s %%)", fnum(options$trim_pct, 0)),
                                            sprintf("Trimmed mean (%s%%)", fnum(options$trim_pct, 0))))
  if (options$median) add_def("median", T("Mediana", "Median"))
  if (options$mode) add_def("mode", T("Moda", "Mode"))
  if (options$sd) add_def("sd", T("*DT*", "*SD*"))
  if (options$variance) add_def("variance", T("Varianza", "Variance"))
  if (options$se) add_def("se", T("*ET* media", "*SE* mean"))
  if (options$cv) add_def("cv", "CV", "percent")
  if (options$min) add_def("min", T("M\u00ednimo", "Minimum"))
  if (options$max) add_def("max", T("M\u00e1ximo", "Maximum"))
  if (options$range) add_def("range", T("Rango", "Range"))
  if (options$iqr) add_def("iqr", T("AIQ", "IQR"))
  if (options$quartiles) for (q in 1:3) add_def(paste0("q", q), paste0("Q", q))
  for (p in pct) add_def(paste0("p", p), paste0("P", fnum(p, if (p %% 1) 1 else 0)))
  if (options$skew) {
    add_def("skew", T("Asimetr\u00eda", "Skewness"))
    if (options$shape_se) { add_def("skew_se", T("*ET* asimetr\u00eda", "*SE* skewness")); add_def("skew_z", T("*z* asimetr\u00eda", "Skewness *z*")) }
  }
  if (options$kurt) {
    add_def("kurt", T("Curtosis", "Kurtosis"))
    if (options$shape_se) { add_def("kurt_se", T("*ET* curtosis", "*SE* kurtosis")); add_def("kurt_z", T("*z* curtosis", "Kurtosis *z*")) }
  }
  if (options$sum) add_def("sum", T("Suma", "Sum"))
  if (options$shapiro) { add_def("sw_w", "Shapiro-Wilk *W*", "number_nolead"); add_def("sw_p", "Shapiro-Wilk *p*", "p") }
  if (options$lilliefors) { add_def("ks_d", "Kolmogorov-Smirnov *D*", "number_nolead"); add_def("ks_p", "Kolmogorov-Smirnov *p*", "p") }

  compute_stats <- function(x, m) {
    out <- list()
    valid <- x[!is.na(x)]
    out$n <- length(valid)
    out$missing_n <- sum(is.na(x))
    if (m == "nominal" || m == "ordinal") {
      mo <- desc_mode(valid)
      out$mode <- mo$value
      if (mo$multiple) multiple_modes <<- TRUE
      if (m == "ordinal" && length(valid)) {
        out$median <- ordinal_quantile(valid, .5)
        out$min <- ordinal_quantile(valid, 0)
        out$max <- ordinal_quantile(valid, 1)
        qs <- ordinal_quantile(valid, c(.25, .5, .75))
        out$q1 <- qs[1]; out$q2 <- qs[2]; out$q3 <- qs[3]
        for (p in pct) out[[paste0("p", p)]] <- ordinal_quantile(valid, p / 100)
      }
      return(out)
    }
    n <- length(valid)
    if (!n) return(out)
    m_ <- mean(valid)
    sd_ <- if (n > 1) stats::sd(valid) else NA_real_
    out$mean <- m_
    out$sd <- sd_
    out$variance <- sd_^2
    out$se <- sd_ / sqrt(n)
    if (n > 1) {
      e <- stats::qt(1 - (1 - conf) / 2, n - 1) * out$se
      out$ci_low <- m_ - e
      out$ci_high <- m_ + e
    }
    out$trimmed <- mean(valid, trim = options$trim_pct / 100)
    out$median <- desc_quantile(valid, .5, qtype)
    mo <- desc_mode(valid)
    out$mode <- mo$value
    if (mo$multiple) multiple_modes <<- TRUE
    out$min <- min(valid)
    out$max <- max(valid)
    out$range <- out$max - out$min
    qs <- desc_quantile(valid, c(.25, .5, .75), qtype)
    out$q1 <- qs[1]; out$q2 <- qs[2]; out$q3 <- qs[3]
    out$iqr <- qs[3] - qs[1]
    out$cv <- if (!is.na(sd_) && m_ != 0) sd_ / abs(m_) * 100 else NA_real_
    for (p in pct) out[[paste0("p", p)]] <- desc_quantile(valid, p / 100, qtype)
    sh <- desc_shape(valid)
    out$skew <- sh$skew; out$skew_se <- sh$skew_se; out$skew_z <- sh$skew / sh$skew_se
    out$kurt <- sh$kurt; out$kurt_se <- sh$kurt_se; out$kurt_z <- sh$kurt / sh$kurt_se
    out$sum <- sum(valid)
    if (options$shapiro && n >= 3 && length(unique(valid)) > 1) {
      sw <- comet_shapiro(valid)
      out$sw_w <- sw$W; out$sw_p <- sw$p
    }
    if (options$lilliefors && n > 4 && length(unique(valid)) > 1) {
      ks <- nortest::lillie.test(valid)
      out$ks_d <- unname(ks$statistic); out$ks_p <- ks$p.value
    }
    out
  }

  # Las variables nominales no entran en la tabla de estadísticos: se
  # describen con su tabla de frecuencias, que se muestra siempre.
  stat_vars <- vars[measure != "nominal"]
  combos <- list()
  for (v in stat_vars) for (g in groups) {
    combos[[length(combos) + 1]] <- list(var = v, group = g$label, stats = compute_stats(d[[v]][g$rows], measure[[v]]))
  }
  cell <- function(st, id) { val <- st[[id]]; if (is.null(val)) NA else val }

  # Tabla principal.
  items <- list()
  if (length(stat_defs) && length(combos)) {
    if (options$layout == "rows") {
      tab <- data.frame(variable = vapply(combos, function(cb) cb$var, ""), stringsAsFactors = FALSE)
      cols <- list(res_col("variable", T("Variable", "Variable"), "text"))
      for (k in seq_along(split)) {
        nm <- paste0("g", k)
        tab[[nm]] <- vapply(combos, function(cb) cb$group[k], "")
        cols <- c(cols, list(res_col(nm, split[k], "text")))
      }
      for (sd_ in stat_defs) {
        tab[[sd_$id]] <- I(lapply(combos, function(cb) cell(cb$stats, sd_$id)))
        cols <- c(cols, list(res_col(sd_$id, sd_$title, sd_$format)))
      }
    } else {
      tab <- data.frame(stat = vapply(stat_defs, function(x) x$title, ""), stringsAsFactors = FALSE)
      cols <- list(res_col("stat", "", "text"))
      for (j in seq_along(combos)) {
        cb <- combos[[j]]
        nm <- paste0("c", j)
        # En columnas, cada fila tiene su propio formato: se formatea aquí.
        tab[[nm]] <- vapply(stat_defs, function(sd_) format_cell(cell(cb$stats, sd_$id), sd_$format, s), "")
        cols <- c(cols, list(res_col(nm, paste(c(cb$var, cb$group), collapse = " \u00b7 "), "text")))
      }
    }
    tnotes <- notes
    if (any(measure[stat_vars] == "ordinal")) tnotes <- c(tnotes, T(
      "En las variables ordinales solo se calculan los estad\u00edsticos adecuados a su nivel de medida; los cuantiles son categor\u00edas.",
      "For ordinal variables only the statistics suited to their measurement level are computed; quantiles are categories."))
    if (multiple_modes && options$mode) tnotes <- c(tnotes, T("Existen varias modas; se muestra la menor.",
                                                              "Multiple modes exist; the smallest is shown."))
    if (options$skew || options$kurt) tnotes <- c(tnotes, T(
      "Asimetr\u00eda (*G*1) y curtosis (*G*2, exceso respecto a la distribuci\u00f3n normal) con las f\u00f3rmulas de SPSS.",
      "Skewness (*G*1) and kurtosis (*G*2, excess relative to the normal distribution) computed with the SPSS formulas."))
    if (options$quartiles || length(pct) || options$iqr || options$median) tnotes <- c(tnotes, T(
      if (qtype == 6) "Cuantiles calculados por promedio ponderado (tipo 6)." else "Cuantiles calculados por interpolaci\u00f3n lineal (tipo 7).",
      if (qtype == 6) "Quantiles computed by weighted average (type 6)." else "Quantiles computed by linear interpolation (type 7)."))
    if (options$cv) tnotes <- c(tnotes, T("CV = coeficiente de variaci\u00f3n (*DT* / |media| \u00d7 100).",
                                          "CV = coefficient of variation (*SD* / |mean| \u00d7 100)."))
    if (options$lilliefors) tnotes <- c(tnotes, T("Kolmogorov-Smirnov con la correcci\u00f3n de Lilliefors.",
                                                  "Kolmogorov-Smirnov with the Lilliefors correction."))
    items[[length(items) + 1]] <- result_table(
      tab, cols, title = T("Estad\u00edsticos descriptivos", "Descriptive statistics"),
      notes = tnotes, report = apa_report(descriptives_report(combos, options, s)))
  }

  freq_vars <- if (options$freq) vars else vars[measure == "nominal"]
  if (length(freq_vars)) items <- c(items, frequency_tables(d, freq_vars, measure, groups, split, options, s))

  if (options$extremes) {
    cont <- vars[measure == "continuous"]
    if (length(cont)) items[[length(items) + 1]] <- extremes_table(d, data, keep, cont, groups, split, options, s, ctx)
  }

  items <- c(items, descriptives_plots(d, vars, measure, split, options, lang))

  # Guardar puntuaciones z (con todos los casos disponibles de cada variable).
  save <- NULL
  if (options$save_z) {
    for (v in vars[measure == "continuous"]) {
      x <- data[[v]]
      z <- (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
      save[[paste0("z_", v)]] <- list(values = z, measure = "continuous", source = v, prefix = "z_",
                                      label = T(paste0("Puntuaci\u00f3n z de ", v), paste0("z score of ", v)))
    }
  }

  if (!length(items)) items <- list(note(T("Selecciona alg\u00fan estad\u00edstico, tabla o gr\u00e1fico.",
                                           "Select a statistic, table or plot.")))
  do.call(results, c(items, list(save = save)))
}

# Informe APA: una frase por variable (y grupo).
descriptives_report <- function(combos, options, s) {
  lang <- s$lang
  T <- function(es, en) if (lang == "es") es else en
  f <- function(x) format_number(x, s$decimals, lang)
  unlist(lapply(combos, function(cb) {
    st <- cb$stats
    who <- if (length(cb$group)) paste0(cb$var, " (", paste(cb$group, collapse = ", "), ")") else cb$var
    parts <- character(0)
    if (!is.null(st$mean)) {
      if (options$mean) parts <- c(parts, paste0("*M* = ", f(st$mean)))
      if (options$sd && !is.na(st$sd)) parts <- c(parts, paste0(T("*DT* = ", "*SD* = "), f(st$sd)))
      if (options$ci && !is.null(st$ci_low)) parts <- c(parts, paste0(
        T("IC ", ""), level_text(options$ci_level, lang), T(" %", "% CI"), " [", f(st$ci_low), list_sep(), f(st$ci_high), "]"))
      if (options$median) parts <- c(parts, paste0("*Mdn* = ", f(st$median)))
      if (options$skew && !is.na(st$skew)) parts <- c(parts, paste0(T("asimetr\u00eda = ", "skewness = "), f(st$skew)))
      if (options$kurt && !is.na(st$kurt)) parts <- c(parts, paste0(T("curtosis = ", "kurtosis = "), f(st$kurt)))
      if (options$shapiro && !is.null(st$sw_w)) parts <- c(parts, paste0(
        "Shapiro-Wilk *W* = ", format_number(st$sw_w, 3, lang, leading_zero = FALSE), ", *p* ", p_text(st$sw_p, s)))
    } else {
      if (!is.null(st$median) && options$median) parts <- c(parts, paste0("*Mdn* = ", st$median))
      if (!is.null(st$mode) && !is.na(st$mode)) parts <- c(parts, paste0(T("moda = ", "mode = "), st$mode))
    }
    parts <- c(parts, paste0("*n* = ", st$n))
    paste0(who, ": ", paste(parts, collapse = ", "), ".")
  }))
}

# "= ,024" o "< ,001", para los informes.
p_text <- function(p, s) {
  out <- format_p(p, s$p_decimals, s$lang)
  if (startsWith(out, "<")) out else paste("=", out)
}

frequency_tables <- function(d, vars, measure, groups, split, options, s) {
  lang <- s$lang
  T <- function(es, en) if (lang == "es") es else en
  items <- list()
  freq_of <- function(x) {
    if (!is.factor(x)) x <- factor(x, levels = sort(unique(x[!is.na(x)])))
    list(levels = levels(x), counts = as.vector(table(x)), missing = sum(is.na(x)), n = length(x))
  }
  # Variables continuas con demasiados valores distintos: se omiten.
  usable <- vapply(vars, function(v) !(measure[[v]] == "continuous" && length(unique(stats::na.omit(d[[v]]))) > 50), TRUE)
  skipped <- vars[!usable]
  vars <- vars[usable]
  group_cols <- function(tab, labels) {
    for (k in seq_along(split)) tab[[paste0("g", k)]] <- rep(labels[k], nrow(tab))
    tab
  }
  gcols <- lapply(seq_along(split), function(k) res_col(paste0("g", k), split[k], "text"))
  sets <- list()
  if (options$freq_combine) {
    keys <- vapply(vars, function(v) paste(freq_of(d[[v]])$levels, collapse = "\u0001"), "")
    for (k in unique(keys)) sets[[length(sets) + 1]] <- vars[keys == k]
  } else {
    sets <- as.list(vars)
  }
  for (set in sets) {
    if (length(set) > 1) {
      # Tabla combinada: una fila por variable (y grupo), una columna por
      # categoría con n (% válido).
      lv <- freq_of(d[[set[1]]])$levels
      rows <- list()
      for (v in set) for (g in groups) {
        fq <- freq_of(d[[v]][g$rows])
        valid <- sum(fq$counts)
        row <- data.frame(variable = v, stringsAsFactors = FALSE)
        row <- group_cols(row, g$label)
        for (i in seq_along(lv)) row[[paste0("cat", i)]] <- I(list(c(fq$counts[i], if (valid) fq$counts[i] / valid * 100 else NA)))
        row$valid <- valid
        row$missing <- fq$missing
        rows[[length(rows) + 1]] <- row
      }
      tab <- do.call(rbind, rows)
      cols <- c(list(res_col("variable", T("Variable", "Variable"), "text")), gcols,
                lapply(seq_along(lv), function(i) res_col(paste0("cat", i), lv[i], "n_pct")),
                list(res_col("valid", T("N v\u00e1lido", "Valid N"), "integer")))
      if (options$freq_missing) cols <- c(cols, list(res_col("missing", T("Perdidos", "Missing"), "integer")))
      items[[length(items) + 1]] <- result_table(
        tab, cols, title = T("Frecuencias", "Frequencies"),
        notes = T("Frecuencias absolutas y porcentajes sobre los casos v\u00e1lidos.",
                  "Counts and percentages of valid cases."))
    } else {
      v <- set
      rows <- list()
      cumulative <- measure[[v]] != "nominal"
      for (g in groups) {
        fq <- freq_of(d[[v]][g$rows])
        valid <- sum(fq$counts)
        tab <- data.frame(value = fq$levels, n = fq$counts, stringsAsFactors = FALSE)
        tab$n_cum <- if (cumulative) cumsum(tab$n) else rep(NA_real_, nrow(tab))
        tab$pct <- if (fq$n) tab$n / fq$n * 100 else rep(NA_real_, nrow(tab))
        tab$pct_valid <- if (valid) tab$n / valid * 100 else rep(NA_real_, nrow(tab))
        tab$pct_cum <- if (cumulative) cumsum(tab$pct_valid) else rep(NA_real_, nrow(tab))
        if (options$freq_missing && fq$missing) {
          tab <- rbind(tab, data.frame(value = T("Perdidos", "Missing"), n = fq$missing, n_cum = NA,
                                       pct = fq$missing / fq$n * 100, pct_valid = NA, pct_cum = NA))
        }
        tab <- rbind(tab, data.frame(value = "Total", n = fq$n, n_cum = NA, pct = if (fq$n) 100 else NA,
                                     pct_valid = if (valid) 100 else NA, pct_cum = NA))
        rows[[length(rows) + 1]] <- group_cols(tab, g$label)
      }
      tab <- do.call(rbind, rows)
      # Orden: valor, n, n acumulada, %, % acumulado y % válido (al final).
      cols <- c(gcols, list(res_col("value", T("Valor", "Value"), "text"), res_col("n", "*n*", "integer")),
                if (cumulative) list(res_col("n_cum", T("*n* acumulada", "Cumulative *n*"), "integer")),
                list(res_col("pct", "%", "percent")),
                if (cumulative) list(res_col("pct_cum", T("% acumulado", "Cumulative %"), "percent")),
                list(res_col("pct_valid", T("% v\u00e1lido", "Valid %"), "percent")))
      items[[length(items) + 1]] <- result_table(tab, cols, title = paste0(T("Frecuencias de ", "Frequencies of "), v))
    }
  }
  if (length(skipped)) items[[length(items) + 1]] <- note(T(
    paste0("No se muestran tablas de frecuencias de variables continuas con m\u00e1s de 50 valores distintos: ", paste(skipped, collapse = ", "), "."),
    paste0("Frequency tables are not shown for continuous variables with more than 50 distinct values: ", paste(skipped, collapse = ", "), ".")))
  items
}

extremes_table <- function(d, data, keep, cont, groups, split, options, s, ctx = NULL) {
  lang <- s$lang
  T <- function(es, en) if (lang == "es") es else en
  case_numbers <- case_number(ctx, which(keep))
  ids <- if (length(options$id_var)) as.character(data[[options$id_var]][keep]) else NULL
  k <- options$extremes_n
  qtype <- if (options$quantile_type == "type7") 7 else 6
  rows <- list()
  for (v in cont) for (g in groups) {
    x <- d[[v]][g$rows]
    ok <- which(!is.na(x))
    if (!length(ok)) next
    xs <- x[ok]
    q <- stats::quantile(xs, c(.25, .75), type = qtype, names = FALSE)
    iqr <- q[2] - q[1]
    z <- (xs - mean(xs)) / stats::sd(xs)
    outlier <- switch(options$outlier_rule,
      iqr15 = xs < q[1] - 1.5 * iqr | xs > q[2] + 1.5 * iqr,
      iqr3 = xs < q[1] - 3 * iqr | xs > q[2] + 3 * iqr,
      z3 = !is.na(z) & abs(z) > 3)
    for (side in c("hi", "lo")) {
      idx <- order(xs, decreasing = side == "hi")
      # Con ponderación, cada fila de la base sale una vez.
      if (isTRUE(ctx$weighted)) idx <- idx[!duplicated(case_numbers[g$rows[ok[idx]]])]
      idx <- utils::head(idx, k)
      r <- data.frame(
        variable = v,
        side = if (side == "hi") T("Mayores", "Highest") else T("Menores", "Lowest"),
        rank = seq_along(idx),
        case = case_numbers[g$rows[ok[idx]]],
        value = xs[idx],
        outlier = ifelse(outlier[idx], "\u2713", ""),
        stringsAsFactors = FALSE
      )
      if (!is.null(ids)) r$id <- ids[g$rows[ok[idx]]]
      for (j in seq_along(split)) r[[paste0("g", j)]] <- g$label[j]
      rows[[length(rows) + 1]] <- r
    }
  }
  tab <- do.call(rbind, rows)
  cols <- c(list(res_col("variable", T("Variable", "Variable"), "text")),
            lapply(seq_along(split), function(j) res_col(paste0("g", j), split[j], "text")),
            list(res_col("side", "", "text"), res_col("rank", "", "integer"),
                 res_col("case", T("Caso", "Case"), "integer")),
            if (!is.null(ids)) list(res_col("id", options$id_var, "text")),
            list(res_col("value", T("Valor", "Value"), "number"),
                 res_col("outlier", T("At\u00edpico", "Outlier"), "text")))
  rule <- switch(options$outlier_rule,
    iqr15 = T("valores a m\u00e1s de 1.5 veces la amplitud intercuartil de los cuartiles",
              "values more than 1.5 times the interquartile range beyond the quartiles"),
    iqr3 = T("valores a m\u00e1s de 3 veces la amplitud intercuartil de los cuartiles",
             "values more than 3 times the interquartile range beyond the quartiles"),
    z3 = T("valores con |*z*| > 3", "values with |*z*| > 3"))
  result_table(tab, cols, title = T("Casos extremos", "Extreme values"),
               notes = paste0(T("At\u00edpicos: ", "Outliers: "), rule, "."))
}

descriptives_plots <- function(d, vars, measure, split, options, lang) {
  T <- function(es, en) if (lang == "es") es else en
  items <- list()
  group <- if (length(split)) interaction(d[split], drop = TRUE, lex.order = TRUE, sep = " \u00b7 ") else NULL
  facet <- if (!is.null(group)) ggplot2::facet_wrap(ggplot2::vars(.data$.group)) else NULL
  fill <- style_fill()
  for (v in vars) {
    df <- data.frame(x = d[[v]], .group = if (is.null(group)) factor(rep("", nrow(d))) else group)
    df <- df[!is.na(df$x) & !is.na(df$.group), , drop = FALSE]
    if (!nrow(df)) next
    if (measure[[v]] == "continuous") {
      if (options$plot_hist) {
        bins <- max(5, min(40, grDevices::nclass.FD(df$x)))
        p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x)) +
          ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)), bins = bins,
                                  fill = fill, colour = "white", linewidth = .3) +
          ggplot2::labs(x = v, y = T("Densidad", "Density")) + theme_apa() + facet
        if (options$plot_hist_density) p <- p + ggplot2::geom_density(colour = "black", linewidth = .6)
        if (options$plot_hist_normal) {
          # Una curva normal por grupo, con la media y la DT de cada uno.
          curves <- do.call(rbind, lapply(split(df$x, df$.group, drop = TRUE), function(x) {
            xs <- seq(min(df$x), max(df$x), length.out = 200)
            data.frame(x = xs, y = stats::dnorm(xs, mean(x), stats::sd(x)))
          }))
          curves$.group <- factor(rep(names(split(df$x, df$.group, drop = TRUE)), each = 200), levels = levels(df$.group))
          p <- p + ggplot2::geom_line(data = curves, ggplot2::aes(x = .data$x, y = .data$y),
                                      colour = style_accent(), linewidth = .7, linetype = "dashed")
        }
        items[[length(items) + 1]] <- result_plot(p, title = paste0(T("Histograma de ", "Histogram of "), v))
      }
      if (options$plot_box) {
        p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$.group, y = .data$x)) +
          ggplot2::geom_boxplot(fill = style_fill(), colour = "black", width = .5, outlier.shape = 21,
                                outlier.fill = "white", coef = 1.5) +
          ggplot2::labs(x = if (is.null(group)) NULL else paste(split, collapse = " \u00b7 "), y = v) + theme_apa()
        if (is.null(group)) p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                                                    axis.ticks.x = ggplot2::element_blank())
        if (isTRUE(options$plot_y0)) p <- p + ggplot2::expand_limits(y = 0)
        items[[length(items) + 1]] <- result_plot(p, title = paste0(T("Diagrama de caja de ", "Box plot of "), v),
                                                  width = if (is.null(group)) 4 else 6)
      }
      if (options$plot_qq) {
        p <- ggplot2::ggplot(df, ggplot2::aes(sample = .data$x)) +
          ggplot2::stat_qq_line(colour = style_accent(), linewidth = .7) +
          ggplot2::stat_qq(shape = 21, fill = "white", colour = "black", size = 1.6) +
          ggplot2::labs(x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"),
                        y = T("Cuantiles observados", "Observed quantiles")) + theme_apa() + facet
        items[[length(items) + 1]] <- result_plot(p, title = paste0(T("Gr\u00e1fico Q-Q de ", "Q-Q plot of "), v))
      }
    } else if (options$plot_bar) {
      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x)) +
        ggplot2::geom_bar(fill = fill, colour = "black", linewidth = .3, width = .7) +
        ggplot2::labs(x = v, y = T("Frecuencia", "Count")) + theme_apa() + facet
      items[[length(items) + 1]] <- result_plot(p, title = paste0(T("Diagrama de barras de ", "Bar chart of "), v))
    }
  }
  items
}
