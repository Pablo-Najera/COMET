# χ² de independencia y McNemar (véanse las referencias en analysis_frequencies.R).

# Medidas ordinales con sus ET asintóticos (Agresti, 2010; como SPSS).
ordinal_measures <- function(tab) {
  tab <- unclass(as.matrix(tab))
  n <- sum(tab); r <- nrow(tab); k <- ncol(tab)
  C <- D <- matrix(0, r, k)
  for (i in seq_len(r)) for (j in seq_len(k)) {
    C[i, j] <- sum(tab[row(tab) > i & col(tab) > j]) + sum(tab[row(tab) < i & col(tab) < j])
    D[i, j] <- sum(tab[row(tab) > i & col(tab) < j]) + sum(tab[row(tab) < i & col(tab) > j])
  }
  P <- sum(tab * C); Q <- sum(tab * D); d <- C - D
  ni <- rowSums(tab); nj <- colSums(tab)
  wr <- n^2 - sum(ni^2); wc <- n^2 - sum(nj^2)
  s0 <- sqrt(sum(tab * d^2) - (P - Q)^2 / n)
  m <- min(r, k)
  v <- outer(ni, rep(1, k)) * wc + outer(rep(1, r), nj) * wr
  tb <- (P - Q) / sqrt(wr * wc)
  out <- list(
    gamma = c(est = (P - Q) / (P + Q), ase1 = 4 / (P + Q)^2 * sqrt(sum(tab * (Q * C - P * D)^2)), ase0 = 2 / (P + Q) * s0),
    taub = c(est = tb, ase1 = sqrt(sum(tab * (2 * sqrt(wr * wc) * d + tb * v)^2) - n^3 * tb^2 * (wr + wc)^2) / (wr * wc),
             ase0 = 2 / sqrt(wr * wc) * s0),
    tauc = c(est = m * (P - Q) / (n^2 * (m - 1)), ase1 = 2 * m / ((m - 1) * n^2) * s0, ase0 = 2 * m / ((m - 1) * n^2) * s0),
    somers_cr = c(est = (P - Q) / wr, ase1 = 2 / wr^2 * sqrt(sum(tab * (wr * d - (P - Q) * outer(n - ni, rep(1, k)))^2)),
                  ase0 = 2 / wr * s0),
    somers_rc = c(est = (P - Q) / wc, ase1 = 2 / wc^2 * sqrt(sum(tab * (wc * d - (P - Q) * outer(rep(1, r), n - nj))^2)),
                  ase0 = 2 / wc * s0))
  out
}

xtab <- function(x, y, lx = freq_levels(x), ly = freq_levels(y)) {
  ok <- !is.na(x) & !is.na(y)
  table(factor(as.character(x[ok]), levels = lx), factor(as.character(y[ok]), levels = ly))
}

# Tabla de contingencia con las estadísticas de casilla elegidas.
contingency_table <- function(tab, rname, cname, stats, title, lang, s) {
  T <- function(es, en) if (lang == "es") es else en
  n <- sum(tab); ni <- rowSums(tab); nj <- colSums(tab)
  E <- outer(ni, nj) / n
  lab <- c(count = T("Recuento", "Count"), expected = T("Esperada", "Expected"), row = T("% de fila", "Row %"),
           col = T("% de columna", "Column %"), total = T("% del total", "Total %"), resid = T("Residuo tipificado", "Std. residual"),
           adj = T("Residuo corregido", "Adjusted residual"))
  val <- function(st, i, j) {
    o <- if (is.na(j)) ni[i] else tab[i, j]
    e <- if (is.na(j)) ni[i] else E[i, j]
    switch(st,
      count = format_number(o, 0, lang),
      expected = format_number(e, s$decimals, lang),
      row = paste0(format_number(100 * o / ni[i], 1, lang), "\u00a0%"),
      col = paste0(format_number(100 * o / (if (is.na(j)) n else nj[j]), 1, lang), "\u00a0%"),
      total = paste0(format_number(100 * o / n, 1, lang), "\u00a0%"),
      resid = if (is.na(j)) "" else format_number((o - e) / sqrt(e), s$decimals, lang),
      adj = if (is.na(j)) "" else format_number((o - e) / sqrt(e * (1 - ni[i] / n) * (1 - nj[j] / n)), s$decimals, lang))
  }
  # Los residuos no tienen marginales: si solo se piden residuos, se añaden los recuentos
  # para que la tabla conserve las frecuencias marginales de las filas.
  if (all(stats %in% c("resid", "adj"))) stats <- c("count", stats)
  rows <- list()
  for (i in seq_len(nrow(tab))) for (st in stats) {
    r <- list(row = if (st == stats[1]) rownames(tab)[i] else "", stat = lab[[st]])
    for (j in seq_len(ncol(tab))) r[[paste0("c", j)]] <- val(st, i, j)
    r$total <- val(st, i, NA)
    rows[[length(rows) + 1]] <- r
  }
  tot <- list(row = "Total", stat = lab[["count"]])
  for (j in seq_len(ncol(tab))) tot[[paste0("c", j)]] <- format_number(nj[j], 0, lang)
  tot$total <- format_number(n, 0, lang)
  rows[[length(rows) + 1]] <- tot
  df <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  for (cl in c(paste0("c", seq_len(ncol(tab))), "total")) df[[cl]] <- as.list(df[[cl]])
  cols <- c(list(res_col("row", rname, "text")), if (length(stats) > 1) list(res_col("stat", "", "text")),
            lapply(seq_len(ncol(tab)), function(j) res_col(paste0("c", j), colnames(tab)[j], "number")),
            list(res_col("total", "Total", "number")))
  attr(df, "values") <- tab
  result_table(df, cols, title = title, notes = paste0(T("Columnas: ", "Columns: "), cname, "."))
}

# χ² de independencia -----------------------------------------------------------------------

analysis_chisq_ind <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "chisq_ind", menu = "frequencies", order = 3,
    title = L("Prueba \u03c7\u00b2 de independencia", "\u03c7\u00b2 test of independence"),
    keywords = freq_keywords("chisq_ind"),
    options = list(
      opt_section("variables",
        opt_variables("rows", L("Filas", "Rows"), measures = c("nominal", "ordinal"), multiple = FALSE),
        opt_variables("cols", L("Columnas", "Columns"), measures = c("nominal", "ordinal"), multiple = FALSE),
        opt_variables("layers", L("Capas", "Layers"), measures = c("nominal", "ordinal"), multiple = FALSE, required = FALSE,
                      help = L("Una tabla y sus pruebas por cada categor\u00eda de la variable de capa.",
                               "One table and its tests for each category of the layer variable."))),
      opt_section("initial",
        opt_group(L("Casillas", "Cells"),
          opt_checkbox("c_count", L("Recuentos", "Counts"), TRUE),
          opt_checkbox("c_expected", L("Frecuencias esperadas", "Expected frequencies"), FALSE),
          opt_checkbox("c_row", L("% de fila", "Row %"), FALSE),
          opt_checkbox("c_col", L("% de columna", "Column %"), FALSE),
          opt_checkbox("c_total", L("% del total", "Total %"), FALSE),
          opt_checkbox("c_resid", L("Residuos tipificados", "Standardized residuals"), FALSE),
          opt_checkbox("c_adj", L("Residuos tipificados corregidos", "Adjusted standardized residuals"), FALSE)),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("assumptions",
        opt_group(L("Alternativas", "Alternatives"),
          opt_checkbox("yates", L("Correcci\u00f3n de Yates (2 \u00d7 2)", "Yates' correction (2 \u00d7 2)"), FALSE),
          opt_checkbox("lr", L("Raz\u00f3n de verosimilitudes (*G*\u00b2)", "Likelihood ratio (*G*\u00b2)"), FALSE),
          opt_checkbox("fisher", L("Prueba exacta de Fisher", "Fisher's exact test"), FALSE),
          opt_checkbox("linear", L("Asociaci\u00f3n lineal por lineal (ordinales)", "Linear-by-linear association (ordinal)"), FALSE),
          opt_checkbox("mh", L("Mantel-Haenszel (con capas)", "Mantel-Haenszel (with layers)"), FALSE))),
      opt_section("effect",
        opt_group(L("Nominales", "Nominal"),
          opt_checkbox("phi", L("\u03c6 (2 \u00d7 2)", "\u03c6 (2 \u00d7 2)"), FALSE),
          opt_checkbox("v", L("*V* de Cram\u00e9r", "Cram\u00e9r's *V*"), TRUE),
          opt_checkbox("v_corr", L("*V* de Cram\u00e9r corregida por sesgo", "Bias-corrected Cram\u00e9r's *V*"), FALSE,
                       help = L("Con tablas grandes y pocos casos, *V* sobrestima la asociaci\u00f3n; la correcci\u00f3n de Bergsma (2013) lo evita.",
                                "With large tables and few cases, *V* overestimates the association; Bergsma's (2013) correction avoids it.")),
          opt_checkbox("cc", L("Coeficiente de contingencia (*C*)", "Contingency coefficient (*C*)"), FALSE)),
        opt_group(L("Ordinales", "Ordinal"),
          opt_checkbox("gamma", "Gamma", FALSE),
          opt_checkbox("taub", L("Tau-b de Kendall", "Kendall's tau-b"), FALSE),
          opt_checkbox("tauc", L("Tau-c de Kendall", "Kendall's tau-c"), FALSE),
          opt_checkbox("somers", L("*d* de Somers", "Somers' *d*"), FALSE)),
        opt_group(L("Riesgo (2 \u00d7 2)", "Risk (2 \u00d7 2)"),
          opt_checkbox("or", L("Raz\u00f3n de ventajas (OR)", "Odds ratio (OR)"), TRUE),
          opt_checkbox("rr", L("Riesgo relativo (RR)", "Relative risk (RR)"), FALSE),
          opt_checkbox("rd", L("Diferencia de riesgos", "Risk difference"), FALSE),
          opt_choice("rd_ci", L("IC de la diferencia de riesgos", "Risk difference CI"),
                     list(newcombe = L("Newcombe (h\u00edbrido de Wilson)", "Newcombe (hybrid Wilson)"), wald = "Wald")),
          opt_levels("risk_event", L("Categor\u00eda de inter\u00e9s (columnas)", "Category of interest (columns)"), of = "cols", max = 1,
                     help = L("El riesgo es la proporci\u00f3n de esta categor\u00eda en cada fila. En blanco, la primera.",
                              "The risk is the proportion of this category in each row. Blank: the first one.")),
          opt_levels("risk_group", L("Grupo que se compara (filas)", "Group compared (rows)"), of = "rows", max = 1,
                     help = L("Su riesgo se compara con el de la otra fila (OR, RR y diferencia). En blanco, la primera.",
                              "Its risk is compared with that of the other row (OR, RR and difference). Blank: the first one."))),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE)),
      do.call(opt_section, c(list("advanced"), permutation_options())),
      opt_section("plots",
        opt_checkbox("plot", L("Diagrama de barras agrupadas", "Clustered bar chart"), FALSE),
        opt_choice("plot_scale", L("Escala", "Scale"),
                   list(count = L("Recuentos", "Counts"), row = L("% de fila", "Row %"))))
    ),
    run = run_chisq_ind,
    conditions = list(
      mh = function(v) length(v$layers) > 0,
      rd_ci = function(v) isTRUE(v$rd) && isTRUE(v$es_ci),
      risk_event = function(v) isTRUE(v$or) || isTRUE(v$rr) || isTRUE(v$rd),
      risk_group = function(v) isTRUE(v$or) || isTRUE(v$rr) || isTRUE(v$rd),
      p_method = function(v) isTRUE(v$fisher), perm_n = function(v) isTRUE(v$fisher), perm_seed = function(v) isTRUE(v$fisher),
      mc_ci_level = function(v) FALSE,
      plot_scale = function(v) isTRUE(v$plot),
      es_ci = function(v) any(vapply(c("phi", "v", "cc", "gamma", "taub", "tauc", "somers", "or", "rr", "rd"), function(o) isTRUE(v[[o]]), TRUE)))
  )
}

run_chisq_ind <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  rv <- options$rows; cv <- options$cols; lyr <- options$layers
  if (identical(rv, cv)) return(results(error_message(T("Filas y columnas deben ser variables distintas.", "Rows and columns must be different variables."))))
  x <- data[[rv]]; y <- data[[cv]]
  lx <- freq_levels(x); ly <- freq_levels(y)
  ev_lab <- if (length(options$risk_event) && options$risk_event[1] %in% ly) options$risk_event[1] else ly[1]
  gr_lab <- if (length(options$risk_group) && options$risk_group[1] %in% lx) options$risk_group[1] else lx[1]
  layer_levels <- if (length(lyr)) freq_levels(data[[lyr]]) else NA
  stats <- c(count = isTRUE(options$c_count), expected = isTRUE(options$c_expected), row = isTRUE(options$c_row),
             col = isTRUE(options$c_col), total = isTRUE(options$c_total), resid = isTRUE(options$c_resid), adj = isTRUE(options$c_adj))
  stats <- names(stats)[stats]
  if (!length(stats)) stats <- "count"
  items <- list(); test_rows <- list(); es_rows <- list(); risk_rows <- list(); report <- character(0); notes_low <- character(0)
  tabs <- list()
  for (ll in layer_levels) {
    sel <- if (is.na(ll)) rep(TRUE, nrow(data)) else (!is.na(data[[lyr]]) & as.character(data[[lyr]]) == ll)
    tab <- xtab(x[sel], y[sel], lx, ly)
    tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
    tabs[[length(tabs) + 1]] <- tab
    lab <- if (is.na(ll)) NULL else paste0(lyr, " = ", ll)
    items[[length(items) + 1]] <- contingency_table(tab, rv, cv, stats,
      paste0(T("Tabla de contingencia", "Contingency table"), if (!is.null(lab)) paste0(" (", lab, ")")), lang, s)
    n <- sum(tab); r <- nrow(tab); k <- ncol(tab)
    if (r < 2 || k < 2) { notes_low <- c(notes_low, T(sprintf("%s: la tabla tiene una sola fila o columna con datos.", if (is.null(lab)) "Tabla" else lab),
                                                      sprintf("%s: the table has a single row or column with data.", if (is.null(lab)) "Table" else lab))); next }
    ch <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    E <- ch$expected
    low <- sum(E < 5)
    notes_low <- c(notes_low, paste0(if (!is.null(lab)) paste0(lab, ": ") else "",
      T(sprintf("%d casillas (%s %%) tienen frecuencia esperada menor que 5; la m\u00ednima es %s.", low, fnum(100 * low / length(E), 1), fnum(min(E))),
        sprintf("%d cells (%s%%) have expected frequency below 5; the minimum is %s.", low, fnum(100 * low / length(E), 1), fnum(min(E))))))
    add_test <- function(test, stat, df, p) test_rows[[length(test_rows) + 1]] <<- data.frame(layer = if (is.null(lab)) "" else ll,
      test = test, stat = stat, df = df, p = p, stringsAsFactors = FALSE)
    add_test(T("\u03c7\u00b2 de Pearson", "Pearson \u03c7\u00b2"), unname(ch$statistic), unname(ch$parameter), ch$p.value)
    if (isTRUE(options$yates) && r == 2 && k == 2) {
      cy <- suppressWarnings(stats::chisq.test(tab, correct = TRUE))
      add_test(T("Correcci\u00f3n de Yates", "Yates' correction"), unname(cy$statistic), 1, cy$p.value)
    }
    if (isTRUE(options$lr)) {
      O <- unclass(tab); G2 <- 2 * sum(ifelse(O > 0, O * log(O / E), 0))
      add_test(T("Raz\u00f3n de verosimilitudes (*G*\u00b2)", "Likelihood ratio (*G*\u00b2)"), G2, (r - 1) * (k - 1),
               stats::pchisq(G2, (r - 1) * (k - 1), lower.tail = FALSE))
    }
    if (isTRUE(options$fisher)) {
      pc <- perm_control(options)
      fisher_mc <- FALSE
      fp <- if (pc$method == "montecarlo") NULL else tryCatch(stats::fisher.test(tab, workspace = 2e7)$p.value, error = function(e) NULL)
      if (is.null(fp)) {
        fisher_mc <- TRUE
        fp <- with_seed(pc$seed, stats::fisher.test(tab, simulate.p.value = TRUE, B = pc$B)$p.value)
      }
      add_test(T("Exacta de Fisher", "Fisher's exact"), NA, NA, fp)
      fm <- fisher_midp(tab, pc)
      add_test(T("Exacta de Fisher (mid-*p*)", "Fisher's exact (mid-*p*)"), NA, NA, fm$p)
      fisher_mc <- fisher_mc || fm$method == "montecarlo"
    }
    if (isTRUE(options$linear)) {
      xs <- rep(row(tab), unclass(tab)); ys <- rep(col(tab), unclass(tab))
      M2 <- (n - 1) * stats::cor(xs, ys)^2
      add_test(T("Lineal por lineal", "Linear-by-linear"), M2, 1, stats::pchisq(M2, 1, lower.tail = FALSE))
    }
    report <- c(report, paste0(if (!is.null(lab)) paste0(lab, ": ") else "", "\u03c7\u00b2(", ch$parameter, ", *N* = ", n, ") = ",
                               fnum(ch$statistic), ", *p* ", p_text(ch$p.value, s)))
    # Medidas de asociación
    add_es <- function(measure, est, lo = NA, hi = NA, ase = NA, z = NA, p = NA) es_rows[[length(es_rows) + 1]] <<- data.frame(
      layer = if (is.null(lab)) "" else ll, measure = measure, est = est, low = lo, high = hi, ase = ase, z = z, p = p, stringsAsFactors = FALSE)
    chisq <- unname(ch$statistic); df <- unname(ch$parameter)
    ncp <- if (isTRUE(options$es_ci)) ncp_chisq_ci(chisq, df, level) else c(NA, NA)
    if (isTRUE(options$phi) && r == 2 && k == 2) {
      tb2 <- unclass(tab)
      phi <- (tb2[1, 1] * tb2[2, 2] - tb2[1, 2] * tb2[2, 1]) / sqrt(prod(rowSums(tb2)) * prod(colSums(tb2)))
      ci <- sign(phi) * sqrt(ncp / n)
      add_es("\u03c6", phi, min(ci), max(ci), p = ch$p.value)
    }
    if (isTRUE(options$v)) {
      q <- min(r, k) - 1
      add_es(T("*V* de Cram\u00e9r", "Cram\u00e9r's *V*"), sqrt(chisq / (n * q)), sqrt(ncp[1] / (n * q)), sqrt(ncp[2] / (n * q)), p = ch$p.value)
      report[length(report)] <- paste0(report[length(report)], ", *V* = ", format_number(sqrt(chisq / (n * q)), s$decimals, lang, leading_zero = FALSE))
    }
    if (isTRUE(options$v_corr)) {
      # Bergsma (2013): φ² y número de categorías corregidos por sesgo.
      phi2 <- max(0, chisq / n - (k - 1) * (r - 1) / (n - 1))
      kt <- k - (k - 1)^2 / (n - 1); rt_ <- r - (r - 1)^2 / (n - 1)
      add_es(T("*V* de Cram\u00e9r corregida", "Bias-corrected Cram\u00e9r's *V*"), sqrt(phi2 / min(kt - 1, rt_ - 1)), p = ch$p.value)
    }
    if (isTRUE(options$cc)) add_es(T("*C* de contingencia", "Contingency *C*"), sqrt(chisq / (chisq + n)), p = ch$p.value)
    om <- if (any(isTRUE(options$gamma), isTRUE(options$taub), isTRUE(options$tauc), isTRUE(options$somers))) ordinal_measures(tab)
    zq <- stats::qnorm((1 + level) / 2)
    add_ord <- function(name, v) add_es(name, v[["est"]], if (isTRUE(options$es_ci)) v[["est"]] - zq * v[["ase1"]] else NA,
                                        if (isTRUE(options$es_ci)) v[["est"]] + zq * v[["ase1"]] else NA, v[["ase1"]],
                                        v[["est"]] / v[["ase0"]], 2 * stats::pnorm(-abs(v[["est"]] / v[["ase0"]])))
    if (isTRUE(options$gamma)) add_ord("Gamma", om$gamma)
    if (isTRUE(options$taub)) add_ord(T("Tau-b de Kendall", "Kendall's tau-b"), om$taub)
    if (isTRUE(options$tauc)) add_ord(T("Tau-c de Kendall", "Kendall's tau-c"), om$tauc)
    if (isTRUE(options$somers)) {
      add_ord(sprintf(T("*d* de Somers (%s dependiente)", "Somers' *d* (%s dependent)"), cv), om$somers_cr)
      add_ord(sprintf(T("*d* de Somers (%s dependiente)", "Somers' *d* (%s dependent)"), rv), om$somers_rc)
    }
    # Riesgo (2 x 2)
    if (r == 2 && k == 2 && any(isTRUE(options$or), isTRUE(options$rr), isTRUE(options$rd))) {
      a <- unclass(tab)
      # Categoría de interés (columna) y grupo que se compara (fila), primero.
      ce <- match(ev_lab, colnames(a)); ge <- match(gr_lab, rownames(a))
      a <- a[c(if (is.na(ge)) 1 else ge, if (is.na(ge)) 2 else 3 - ge), c(if (is.na(ce)) 1 else ce, if (is.na(ce)) 2 else 3 - ce), drop = FALSE]
      zero <- any(a == 0)
      a2 <- if (zero) a + 0.5 else a
      add_risk <- function(measure, est, lo, hi) risk_rows[[length(risk_rows) + 1]] <<- data.frame(
        layer = if (is.null(lab)) "" else ll, measure = measure, est = est, low = lo, high = hi, stringsAsFactors = FALSE)
      if (isTRUE(options$or)) {
        or <- (a2[1, 1] * a2[2, 2]) / (a2[1, 2] * a2[2, 1]); se <- sqrt(sum(1 / a2))
        add_risk(T("Raz\u00f3n de ventajas (OR)", "Odds ratio (OR)"), or, exp(log(or) - zq * se), exp(log(or) + zq * se))
      }
      if (isTRUE(options$rr)) {
        p1 <- a2[1, 1] / sum(a2[1, ]); p2 <- a2[2, 1] / sum(a2[2, ])
        se <- sqrt(1 / a2[1, 1] - 1 / sum(a2[1, ]) + 1 / a2[2, 1] - 1 / sum(a2[2, ]))
        add_risk(T("Riesgo relativo (RR)", "Relative risk (RR)"), p1 / p2, exp(log(p1 / p2) - zq * se), exp(log(p1 / p2) + zq * se))
      }
      if (isTRUE(options$rd)) {
        n1 <- sum(a[1, ]); n2 <- sum(a[2, ])
        p1 <- a[1, 1] / n1; p2 <- a[2, 1] / n2
        ci <- if (identical(options$rd_ci, "wald")) {
          se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
          p1 - p2 + c(-1, 1) * zq * se
        } else newcombe_ci(a[1, 1], n1, a[2, 1], n2, zq)
        add_risk(T("Diferencia de riesgos", "Risk difference"), p1 - p2, ci[1], ci[2])
      }
      if (zero) notes_low <- c(notes_low, dec_text(T("Con alguna casilla en 0, OR y RR se calculan sumando 0.5 a cada casilla.",
                                            "With a zero cell, OR and RR add 0.5 to each cell.")))
    }
  }
  has_layer <- length(lyr) > 0
  layer_col <- if (has_layer) list(res_col("layer", lyr, "text"))
  if (length(test_rows)) {
    tt <- do.call(rbind, test_rows)
    tt$n <- NA
    attr(tt, "values") <- tt
    cols <- c(layer_col, list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", T("Estad\u00edstico", "Statistic")),
                              res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")))
    if (has_layer) tt$layer[c(FALSE, tt$layer[-1] == tt$layer[-nrow(tt)])] <- ""
    items[[length(items) + 1]] <- result_table(tt, cols, title = T("Pruebas de independencia", "Tests of independence"),
      notes = c(notes_low, if (isTRUE(options$fisher)) T(
        "Fisher: *p* exacto (bilateral) y mid-*p*, que cuenta la mitad de la probabilidad de las tablas igual de probables que la observada (Lancaster, 1961).",
        "Fisher: exact (two-sided) *p* and mid-*p*, which counts half the probability of the tables as probable as the observed one (Lancaster, 1961)."),
        if (isTRUE(options$fisher) && isTRUE(fisher_mc)) {
          pc <- perm_control(options)
          T(sprintf("Tabla demasiado grande para la enumeraci\u00f3n completa: *p* de Fisher por Monte Carlo (%s tablas simuladas; semilla %s).",
                    format(pc$B, big.mark = "\u00a0"), pc$seed),
            sprintf("Table too large for full enumeration: Fisher *p* by Monte Carlo (%s simulated tables; seed %s).", format(pc$B, big.mark = ","), pc$seed))
        }))
  }
  if (length(es_rows)) {
    et <- do.call(rbind, es_rows)
    attr(et, "values") <- et
    et$txt <- lapply(seq_len(nrow(et)), function(i) format_est_ci(et$est[i], et$low[i], et$high[i], s$decimals, lang, leading_zero = FALSE))
    if (has_layer) et$layer[c(FALSE, et$layer[-1] == et$layer[-nrow(et)])] <- ""
    ord <- any(!is.na(et$ase))
    cols <- c(layer_col, list(res_col("measure", T("Medida", "Measure"), "text"),
                              res_col("txt", if (isTRUE(options$es_ci)) paste0(T("Valor", "Value"), " [", T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)), "]") else T("Valor", "Value"), "number")),
              if (ord) list(res_col("ase", T("*ET* asint\u00f3tico", "Asymptotic *SE*"), "number_nolead"), res_col("z", "*z*")),
              list(res_col("p", "*p*", "p")))
    items[[length(items) + 1]] <- result_table(et, cols, title = T("Medidas de asociaci\u00f3n", "Measures of association"),
      notes = c(if (isTRUE(options$es_ci) && any(isTRUE(options$v), isTRUE(options$phi)))
                  T("IC de \u03c6 y *V* por la \u03c7\u00b2 no centrada.", "CIs of \u03c6 and *V* from the noncentral \u03c7\u00b2."),
                if (ord) T("Medidas ordinales: IC con el *ET* asint\u00f3tico; *z* y *p* con el *ET* bajo la hip\u00f3tesis nula.",
                           "Ordinal measures: CI with the asymptotic *SE*; *z* and *p* with the *SE* under the null hypothesis."),
                if (any(isTRUE(options$v), isTRUE(options$phi), isTRUE(options$cc))) T("*p* de las medidas nominales: el de la \u03c7\u00b2 de Pearson.",
                                                                                     "*p* of nominal measures: that of the Pearson \u03c7\u00b2.")))
  }
  if (length(risk_rows)) {
    rt <- do.call(rbind, risk_rows)
    is_rd <- rt$measure %in% c("Diferencia de riesgos", "Risk difference")
    attr(rt, "values") <- rt
    if (has_layer) rt$layer[c(FALSE, rt$layer[-1] == rt$layer[-nrow(rt)])] <- ""
    items[[length(items) + 1]] <- result_table(rt, c(layer_col, list(res_col("measure", T("Medida", "Measure"), "text"),
      res_col("est", T("Valor", "Value"), nolead = is_rd), res_col("ci", T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)), "ci", nolead = is_rd))),
      title = T("Estimaci\u00f3n del riesgo", "Risk estimate"),
      notes = T(sprintf("Riesgo: proporci\u00f3n de %s = %s en cada fila; %s = %s frente a la otra categor\u00eda. IC de OR (Woolf) y RR en escala logar\u00edtmica; diferencia de riesgos, %s.",
                        cv, ev_lab, rv, gr_lab, if (identical(options$rd_ci, "wald")) "de Wald" else "de Newcombe (h\u00edbrido de Wilson)"),
                sprintf("Risk: proportion of %s = %s in each row; %s = %s vs. the other category. OR (Woolf) and RR CIs on the log scale; %s CI for the risk difference.",
                        cv, ev_lab, rv, gr_lab, if (identical(options$rd_ci, "wald")) "Wald" else "Newcombe (hybrid Wilson)")))
  }
  if (has_layer && isTRUE(options$mh)) {
    arr <- array(0, c(length(lx), length(ly), length(layer_levels)), dimnames = list(lx, ly, layer_levels))
    for (i in seq_along(layer_levels)) {
      sel <- !is.na(data[[lyr]]) & as.character(data[[lyr]]) == layer_levels[i]
      arr[, , i] <- xtab(x[sel], y[sel], lx, ly)
    }
    mh <- tryCatch(stats::mantelhaen.test(arr, correct = FALSE, conf.level = level), error = function(e) NULL)
    if (!is.null(mh)) {
      mt <- data.frame(stat = unname(mh$statistic), df = unname(mh$parameter), p = mh$p.value,
                       or = if (!is.null(mh$estimate)) unname(mh$estimate) else NA,
                       low = if (!is.null(mh$conf.int)) mh$conf.int[1] else NA, high = if (!is.null(mh$conf.int)) mh$conf.int[2] else NA)
      attr(mt, "values") <- mh
      cols <- c(list(res_col("stat", "\u03c7\u00b2~MH~"), res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
                if (!is.na(mt$or)) list(res_col("or", T("OR com\u00fan", "Common OR")), res_col("ci", T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)), "ci")))
      items[[length(items) + 1]] <- result_table(mt, cols, title = "Mantel-Haenszel",
        notes = T(sprintf("Asociaci\u00f3n entre %s y %s controlando por %s; sin correcci\u00f3n por continuidad.", rv, cv, lyr),
                  sprintf("Association between %s and %s controlling for %s; without continuity correction.", rv, cv, lyr)))
    }
  }
  if (length(report)) items[[length(items) + 1]] <- apa_report(paste0(report, "."))
  if (isTRUE(options$plot)) {
    df <- do.call(rbind, lapply(seq_along(tabs), function(i) {
      tb <- tabs[[i]]
      v <- if (options$plot_scale == "row") 100 * prop.table(tb, 1) else tb
      out <- as.data.frame(as.table(v), stringsAsFactors = FALSE)
      names(out) <- c("r", "c", "v")
      out$layer <- if (is.na(layer_levels[i])) "" else layer_levels[i]
      out
    }))
    df$r <- factor(df$r, levels = lx); df$c <- factor(df$c, levels = ly)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$r, y = .data$v, fill = .data$c)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = .8), width = .75, colour = "black", linewidth = .3) +
      ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = rv, y = if (options$plot_scale == "row") T("% de fila", "Row %") else T("Recuento", "Count"), fill = cv) + theme_apa()
    if (has_layer) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$layer))
    items[[length(items) + 1]] <- result_plot(p, title = T("Diagrama de barras agrupadas", "Clustered bar chart"),
                                              width = if (has_layer) 7.5 else 5.5)
  }
  do.call(results, items)
}

# McNemar, Bowker y Q de Cochran ------------------------------------------------------------

analysis_mcnemar <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "mcnemar", menu = "frequencies", order = 4, title = L("Prueba de McNemar", "McNemar test"),
    keywords = freq_keywords("mcnemar"),
    options = list(
      opt_section("variables",
        opt_variables("vars", L("Variables relacionadas", "Related variables"), measures = c("nominal", "ordinal"),
                      help = L(paste("Dos variables dicot\u00f3micas: McNemar. Dos variables con las mismas k > 2 categor\u00edas: Bowker.",
                                     "Tres o m\u00e1s variables dicot\u00f3micas: Q de Cochran."),
                               paste("Two dichotomous variables: McNemar. Two variables with the same k > 2 categories: Bowker.",
                                     "Three or more dichotomous variables: Cochran's Q.")))),
      opt_section("initial",
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_checkbox("c_total", L("% del total en la tabla", "Total % in the table"), FALSE),
        opt_report()),
      opt_section("assumptions",
        opt_group(L("Pruebas", "Tests"),
          opt_checkbox("midp", L("Exacta mid-*p* (binomial)", "Exact mid-*p* (binomial)"), TRUE,
                       help = L(paste("*p* exacto de la binomial de los pares discordantes, contando la mitad de la probabilidad",
                                      "del resultado observado. Es la versi\u00f3n recomendada (Fagerland et al., 2013): la exacta",
                                      "convencional es demasiado conservadora y la \u03c7\u00b2 falla con pocos pares discordantes."),
                                paste("Exact binomial *p* of the discordant pairs, counting half the probability of the observed",
                                      "outcome. It is the recommended version (Fagerland et al., 2013): the conventional exact test",
                                      "is too conservative and the \u03c7\u00b2 fails with few discordant pairs."))),
          opt_checkbox("exact", L("Exacta convencional (binomial)", "Conventional exact (binomial)"), FALSE),
          opt_checkbox("chisq", L("\u03c7\u00b2 sin correcci\u00f3n (asint\u00f3tica)", "\u03c7\u00b2 without correction (asymptotic)"), FALSE),
          opt_checkbox("correct", L("\u03c7\u00b2 con correcci\u00f3n por continuidad", "\u03c7\u00b2 with continuity correction"), FALSE))),
      opt_section("effect",
        opt_checkbox("or", L("OR de los pares discordantes", "Odds ratio of discordant pairs"), TRUE),
        opt_checkbox("es_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE))
    ),
    run = run_mcnemar,
    conditions = list(es_ci = function(v) isTRUE(v$or))
  )
}

run_mcnemar <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  vars <- options$vars
  if (length(vars) < 2) return(results(error_message(T("Elige al menos dos variables relacionadas.", "Choose at least two related variables."))))
  d <- data[vars]
  cc <- stats::complete.cases(d)
  d <- d[cc, , drop = FALSE]
  lv <- unique(unlist(lapply(vars, function(v) freq_levels(data[[v]]))))
  shared <- Reduce(intersect, lapply(vars, function(v) freq_levels(data[[v]])))
  if (!length(shared)) return(results(error_message(T(
    "Las variables relacionadas deben tener las mismas categor\u00edas (p. ej., las mismas respuestas en dos momentos).",
    "Related variables must have the same categories (e.g., the same responses at two time points)."))))
  items <- list()
  pre <- if (any(!cc)) T(sprintf("Se excluyen %d casos con alg\u00fan valor perdido.", sum(!cc)), sprintf("%d cases with a missing value are excluded.", sum(!cc)))
  if (length(vars) == 2) {
    tab <- xtab(d[[1]], d[[2]], lv, lv)
    items[[1]] <- contingency_table(tab, vars[1], vars[2], c("count", if (isTRUE(options$c_total)) "total"),
                                    T("Tabla de contingencia", "Contingency table"), lang, s)
    k <- length(lv)
    rows <- list(); report <- character(0)
    if (k == 2) {
      b <- tab[1, 2]; c2 <- tab[2, 1]
      if (b + c2 == 0) return(results(items[[1]], error_message(T("No hay pares discordantes: la prueba no se puede calcular.",
                                                                  "There are no discordant pairs: the test cannot be computed."))))
      if (isTRUE(options$midp)) {
        pm <- mcnemar_midp(b, c2)
        rows[[length(rows) + 1]] <- data.frame(test = T("Exacta mid-*p*", "Exact mid-*p*"), stat = NA, df = NA, p = pm,
                                               stringsAsFactors = FALSE)
        report <- paste0(T("McNemar exacta mid-*p* (*N* = ", "McNemar exact mid-*p* (*N* = "), sum(tab), "), *p* ", p_text(pm, s))
      }
      if (isTRUE(options$exact)) {
        rows[[length(rows) + 1]] <- data.frame(test = T("Exacta (binomial)", "Exact (binomial)"), stat = NA, df = NA,
                                               p = stats::binom.test(b, b + c2)$p.value, stringsAsFactors = FALSE)
      }
      if (isTRUE(options$chisq)) {
        x2 <- (b - c2)^2 / (b + c2)
        rows[[length(rows) + 1]] <- data.frame(test = T("\u03c7\u00b2 de McNemar", "McNemar \u03c7\u00b2"), stat = x2, df = 1,
                                               p = stats::pchisq(x2, 1, lower.tail = FALSE), stringsAsFactors = FALSE)
        if (!length(report)) report <- paste0("\u03c7\u00b2(1, *N* = ", sum(tab), ") = ", fnum(x2), ", *p* ", p_text(stats::pchisq(x2, 1, lower.tail = FALSE), s))
      }
      if (isTRUE(options$correct)) {
        x2c <- (abs(b - c2) - 1)^2 / (b + c2)
        rows[[length(rows) + 1]] <- data.frame(test = T("\u03c7\u00b2 con correcci\u00f3n", "Corrected \u03c7\u00b2"), stat = x2c, df = 1,
                                               p = stats::pchisq(x2c, 1, lower.tail = FALSE), stringsAsFactors = FALSE)
      }
      tt <- do.call(rbind, rows)
      if (!is.null(tt) && isTRUE(options$or)) {
        bci <- as.numeric(stats::binom.test(b, b + c2, conf.level = level)$conf.int)
        or <- b / c2
        tt$or <- c(list(format_est_ci(or, if (isTRUE(options$es_ci)) bci[1] / (1 - bci[1]) else NA,
                                      if (isTRUE(options$es_ci)) bci[2] / (1 - bci[2]) else NA, s$decimals, lang)), rep(list(NA), nrow(tt) - 1))
        if (length(report)) report <- paste0(report, ", OR = ", fnum(or))
      }
      if (!is.null(tt)) {
        attr(tt, "values") <- list(b = b, c = c2, tab = tab)
        cols <- c(list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", T("Estad\u00edstico", "Statistic")),
                       res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
                  if (isTRUE(options$or)) list(res_col("or", if (isTRUE(options$es_ci)) paste0("OR [", T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt)), "]") else "OR", "number")))
        items[[length(items) + 1]] <- result_table(tt, cols, title = T("Prueba de McNemar", "McNemar test"),
          notes = c(pre, T(sprintf("Pares discordantes: %s \u2192 %s = %d; %s \u2192 %s = %d.", lv[1], lv[2], b, lv[2], lv[1], c2),
                           sprintf("Discordant pairs: %s \u2192 %s = %d; %s \u2192 %s = %d.", lv[1], lv[2], b, lv[2], lv[1], c2)),
                    if (isTRUE(options$midp)) T("Mid-*p*: 2 \u00d7 [P(*X* < *m*) + \u00bd P(*X* = *m*)], con *X* ~ Bin(*b* + *c*, \u00bd) y *m* = m\u00edn(*b*, *c*).",
                                                "Mid-*p*: 2 \u00d7 [P(*X* < *m*) + \u00bd P(*X* = *m*)], with *X* ~ Bin(*b* + *c*, \u00bd) and *m* = min(*b*, *c*)."),
                    if (isTRUE(options$or)) T("OR = cociente de los pares discordantes; IC exacto (binomial).", "OR = ratio of discordant pairs; exact (binomial) CI.")))
      }
    } else {
      # Los pares de casillas simétricas vacías no aportan información (0/0): se
      # omiten y no cuentan en los grados de libertad.
      up <- upper.tri(tab); n1 <- tab[up]; n2 <- t(tab)[up]; use <- n1 + n2 > 0
      x2 <- sum((n1[use] - n2[use])^2 / (n1[use] + n2[use]))
      bw <- list(statistic = if (any(use)) x2 else NA_real_, parameter = sum(use),
                 p.value = if (any(use)) stats::pchisq(x2, sum(use), lower.tail = FALSE) else NA_real_)
      tt <- data.frame(test = T("Simetr\u00eda de Bowker", "Bowker symmetry"), stat = unname(bw$statistic), df = unname(bw$parameter), p = bw$p.value)
      attr(tt, "values") <- bw
      items[[length(items) + 1]] <- result_table(tt, list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", "\u03c7\u00b2"),
        res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")), title = T("Prueba de simetr\u00eda", "Symmetry test"),
        notes = c(pre, T("Bowker: generalizaci\u00f3n de McNemar a k categor\u00edas.", "Bowker: generalization of McNemar to k categories."),
                  if (any(!use)) T(sprintf("Se omiten %d pares de casillas sim\u00e9tricas sin casos, que no cuentan en los *gl*.", sum(!use)),
                                   sprintf("%d pairs of symmetric cells with no cases are omitted and do not count in the *df*.", sum(!use)))))
      report <- paste0("\u03c7\u00b2(", bw$parameter, ", *N* = ", sum(tab), ") = ", fnum(bw$statistic), ", *p* ", p_text(bw$p.value, s))
    }
    if (length(report)) items[[length(items) + 1]] <- apa_report(paste0(vars[1], T(" y ", " and "), vars[2], ": ", report, "."))
  } else {
    if (length(lv) != 2) return(results(error_message(T(
      "La Q de Cochran necesita variables dicot\u00f3micas con las mismas dos categor\u00edas.",
      "Cochran's Q needs dichotomous variables with the same two categories."))))
    X <- sapply(vars, function(v) as.numeric(as.character(d[[v]]) == lv[1]))
    k <- ncol(X); Cj <- colSums(X); Ri <- rowSums(X); N <- sum(X)
    Q <- (k - 1) * (k * sum(Cj^2) - N^2) / (k * N - sum(Ri^2))
    pq <- stats::pchisq(Q, k - 1, lower.tail = FALSE)
    pt <- data.frame(variable = vars, n = Cj, prop = Cj / nrow(X), stringsAsFactors = FALSE)
    items[[1]] <- result_table(pt, list(res_col("variable", T("Variable", "Variable"), "text"), res_col("n", "*n*", "integer"),
      res_col("prop", T("Proporci\u00f3n", "Proportion"), "number_nolead")),
      title = T(sprintf("Proporci\u00f3n de \u00ab%s\u00bb", lv[1]), sprintf("Proportion of \u00ab%s\u00bb", lv[1])),
      notes = c(pre, T(sprintf("*N* = %d casos.", nrow(X)), sprintf("*N* = %d cases.", nrow(X)))))
    tt <- data.frame(test = T("*Q* de Cochran", "Cochran's *Q*"), stat = Q, df = k - 1, p = pq)
    attr(tt, "values") <- tt
    items[[2]] <- result_table(tt, list(res_col("test", T("Prueba", "Test"), "text"), res_col("stat", T("Estad\u00edstico", "Statistic")),
      res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")), title = T("Prueba de Cochran", "Cochran's test"))
    items[[3]] <- apa_report(paste0("*Q*(", k - 1, ", *N* = ", nrow(X), ") = ", fnum(Q), ", *p* ", p_text(pq, s), "."))
  }
  do.call(results, items)
}
