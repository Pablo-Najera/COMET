# Descriptivos (VERSIÓN PROVISIONAL) -----------------------------------------
#
# Este análisis solo sirve para comprobar que todo el sistema funciona de
# principio a fin (opciones -> cálculo -> resultados). Se reescribirá
# siguiendo la especificación del responsable del proyecto.

analysis_descriptives <- function() {
  stats_labels <- list(
    n = list(es = "N", en = "N"),
    missing = list(es = "Perdidos", en = "Missing"),
    mean = list(es = "Media", en = "Mean"),
    median = list(es = "Mediana", en = "Median"),
    sd = list(es = "D.T.", en = "SD"),
    min = list(es = "M\u00ednimo", en = "Minimum"),
    max = list(es = "M\u00e1ximo", en = "Maximum")
  )

  comet_analysis(
    id = "descriptives",
    title = list(es = "Descriptivos", en = "Descriptives"),
    menu = "descriptives",
    order = 1,
    keywords = kw(
      c("media", "mediana", "moda", "desviacion tipica", "varianza", "rango", "minimo", "maximo",
        "asimetria", "curtosis", "percentiles", "cuartiles", "error tipico", "estadisticos descriptivos"),
      c("mean", "median", "mode", "standard deviation", "variance", "range", "minimum", "maximum",
        "skewness", "kurtosis", "percentiles", "quartiles", "standard error", "descriptive statistics")
    ),
    options = list(
      opt_variables("vars", list(es = "Variables", en = "Variables"),
                    measures = "continuous"),
      opt_variables("split_by", list(es = "Separar por", en = "Split by"),
                    measures = c("nominal", "ordinal"), multiple = FALSE, required = FALSE),
      opt_section(
        list(es = "Estad\u00edsticos", en = "Statistics"), open = TRUE,
        opt_checkbox("n", stats_labels$n, TRUE),
        opt_checkbox("missing", stats_labels$missing, TRUE),
        opt_checkbox("mean", stats_labels$mean, TRUE),
        opt_checkbox("median", stats_labels$median, FALSE),
        opt_checkbox("sd", stats_labels$sd, TRUE),
        opt_checkbox("min", stats_labels$min, TRUE),
        opt_checkbox("max", stats_labels$max, TRUE)
      )
    ),
    run = function(data, options, ctx) {
      group <- if (length(options$split_by)) options$split_by else NULL
      groups <- if (is.null(group)) list(all = rep(TRUE, nrow(data))) else {
        g <- data[[group]]
        stats::setNames(lapply(levels(g), function(l) !is.na(g) & g == l), levels(g))
      }
      rows <- list()
      for (v in options$vars) for (gname in names(groups)) {
        x <- data[[v]][groups[[gname]]]
        ok <- x[!is.na(x)]
        rows[[length(rows) + 1]] <- data.frame(
          variable = v, group = gname,
          n = length(ok), missing = sum(is.na(x)),
          mean = if (length(ok)) mean(ok) else NA_real_,
          median = if (length(ok)) stats::median(ok) else NA_real_,
          sd = if (length(ok) > 1) stats::sd(ok) else NA_real_,
          min = if (length(ok)) min(ok) else NA_real_,
          max = if (length(ok)) max(ok) else NA_real_,
          stringsAsFactors = FALSE
        )
      }
      tab <- do.call(rbind, rows)
      cols <- list(res_col("variable", list(es = "Variable", en = "Variable"), "text"))
      if (!is.null(group)) cols <- c(cols, list(res_col("group", group, "text")))
      for (s in names(stats_labels)) {
        if (isTRUE(options[[s]])) {
          fmt <- if (s %in% c("n", "missing")) "integer" else "number"
          cols <- c(cols, list(res_col(s, stats_labels[[s]], fmt)))
        }
      }
      results(result_table(tab, cols, title = list(es = "Descriptivos", en = "Descriptives")))
    }
  )
}
