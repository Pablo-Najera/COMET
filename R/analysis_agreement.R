# Acuerdo entre jueces -------------------------------------------------------------------------
#
# Cada variable es un juez (o una ocasión de medida) y cada caso, un objeto
# calificado.
#
# Fórmulas y referencias:
# - Kappa de Cohen (1960) y ponderada (Cohen, 1968; pesos de acuerdo
#   lineales 1 − |i − j| / (c − 1) o cuadráticos 1 − (i − j)² / (c − 1)²).
#   ET de Fleiss, Cohen y Everitt (1969): el no nulo para el IC y el nulo
#   para z (como SPSS y psych::cohen.kappa). Con más de dos jueces, kappa de
#   cada pareja y su media (Light, 1971).
# - Kappa de Fleiss (1971), con el ET bajo la nula de Fleiss, Nee y Landis
#   (1979).
# - Alfa de Krippendorff (2011) con la matriz de coincidencias; admite
#   valores perdidos; métrica nominal, ordinal, de intervalo o de razón.
# - CCI (Shrout y Fleiss, 1979; McGraw y Wong, 1996) a partir del ANOVA de
#   dos factores (objetos × jueces), con sus IC (como psych::ICC).
# - W de Kendall (1948) con corrección por empates; χ² = m (n − 1) W, gl =
#   n − 1 (equivale a la χ² de Friedman).

analysis_agreement <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "agreement", menu = "psychometrics", order = 6,
    title = L("Acuerdo entre jueces y fiabilidad test-retest", "Inter-rater agreement and test-retest reliability"),
    keywords = kw(c("kappa de cohen", "kappa ponderada", "kappa de fleiss", "alfa de krippendorff", "correlacion intraclase", "cci", "icc",
                    "concordancia", "test-retest", "fiabilidad test-retest", "estabilidad temporal", "w de kendall", "porcentaje de acuerdo", "evaluadores", "codificadores"),
                  c("cohen's kappa", "weighted kappa", "fleiss' kappa", "krippendorff's alpha", "intraclass correlation", "icc",
                    "concordance", "test-retest", "test-retest reliability", "temporal stability", "kendall's w", "percent agreement", "raters", "coders")),
    options = list(
      opt_section("variables",
        opt_variables("raters", L("Jueces u ocasiones", "Raters or occasions"), measures = c("nominal", "ordinal", "continuous"),
                      help = L(paste("Una variable por juez (acuerdo entre jueces) o por ocasi\u00f3n de medida (test-retest, p. ej., la",
                                     "puntuaci\u00f3n total de una escala en dos momentos); cada caso es un objeto o persona."),
                               paste("One variable per rater (inter-rater agreement) or per measurement occasion (test-retest, e.g., a",
                                     "scale's total score at two time points); each case is an object or person.")))),
      opt_section("initial",
        opt_choice("level", L("Nivel de medida de las calificaciones", "Level of measurement of the ratings"),
                   list(nominal = L("Nominal", "Nominal"), ordinal = L("Ordinal", "Ordinal"),
                        interval = L("De intervalo", "Interval"), ratio = L("De raz\u00f3n", "Ratio")),
                   help = L("Determina la m\u00e9trica del alfa de Krippendorff.", "Determines the metric of Krippendorff's alpha.")),
        opt_choice("weights", L("Ponderaci\u00f3n de kappa de Cohen", "Cohen's kappa weighting"),
                   list(none = L("Sin ponderar", "Unweighted"), linear = L("Lineal", "Linear"), quadratic = L("Cuadr\u00e1tica", "Quadratic"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("custom", label = L("Coeficientes", "Coefficients"),
        opt_group(L("Categor\u00edas", "Categories"),
          opt_checkbox("pct", L("Porcentaje de acuerdo", "Percent agreement"), TRUE),
          opt_checkbox("cohen", L("Kappa de Cohen", "Cohen's kappa"), TRUE),
          opt_checkbox("fleiss", L("Kappa de Fleiss", "Fleiss' kappa"), FALSE),
          opt_checkbox("kripp", L("Alfa de Krippendorff", "Krippendorff's alpha"), FALSE)),
        opt_group(L("Puntuaciones", "Scores"),
          opt_checkbox("icc", L("Correlaci\u00f3n intraclase (CCI)", "Intraclass correlation (ICC)"), FALSE),
          opt_choice("icc_model", L("Modelo del CCI", "ICC model"),
                     list(random = L("Dos factores, aleatorios", "Two-way random"), mixed = L("Dos factores, mixtos", "Two-way mixed"),
                          oneway = L("Un factor, aleatorio", "One-way random")),
                     help = L(paste("Aleatorios: los jueces u ocasiones son una muestra de los posibles; mixtos: son los \u00fanicos de inter\u00e9s;",
                                    "un factor: cada objeto lo califican jueces distintos."),
                              paste("Random: raters or occasions are a sample of the possible ones; mixed: they are the only ones of interest;",
                                    "one-way: each object is rated by different raters."))),
          opt_choice("icc_type", L("Tipo del CCI", "ICC type"),
                     list(agreement = L("Acuerdo absoluto", "Absolute agreement"), consistency = L("Consistencia", "Consistency")),
                     help = L("Acuerdo absoluto: tambi\u00e9n cuentan las diferencias de nivel entre jueces u ocasiones; consistencia: no.",
                              "Absolute agreement: differences in level between raters or occasions also count; consistency: they do not.")),
          opt_choice("icc_unit", L("Unidad del CCI", "ICC unit"),
                     list(single = L("Medidas individuales", "Single measures"), average = L("Medidas promedio", "Average measures")),
                     help = L("Individuales: fiabilidad de un juez u ocasi\u00f3n; promedio: de la media de todos.",
                              "Single: reliability of one rater or occasion; average: of the mean of all.")),
          opt_checkbox("kendall", L("*W* de Kendall", "Kendall's *W*"), FALSE)))
    ),
    run = run_agreement,
    conditions = list(
      level = function(v) isTRUE(v$kripp),
      weights = function(v) isTRUE(v$cohen),
      icc_model = function(v) isTRUE(v$icc),
      icc_type = function(v) isTRUE(v$icc),
      icc_unit = function(v) isTRUE(v$icc))
  )
}

# Cálculos ---------------------------------------------------------------------------------

agreement_weights <- function(k, type) {
  d <- abs(outer(seq_len(k), seq_len(k), "-"))
  switch(type, none = diag(k), linear = 1 - d / max(1, k - 1), quadratic = 1 - d^2 / max(1, k - 1)^2)
}

kappa_cohen <- function(a, b, cats, weights = "none", level = .95) {
  ok <- !is.na(a) & !is.na(b)
  a <- factor(a[ok], levels = cats); b <- factor(b[ok], levels = cats)
  n <- length(a)
  P <- unclass(table(a, b)) / n
  W <- agreement_weights(length(cats), weights)
  pr <- rowSums(P); pc <- colSums(P)
  po <- sum(W * P); pe <- sum(W * outer(pr, pc))
  kap <- (po - pe) / (1 - pe)
  wr <- drop(W %*% pc); wc <- drop(t(W) %*% pr)
  v1 <- (sum(P * (W - outer(wr, wc, "+") * (1 - kap))^2) - (kap - pe * (1 - kap))^2) / (n * (1 - pe)^2)
  v0 <- (sum(outer(pr, pc) * (W - outer(wr, wc, "+"))^2) - pe^2) / (n * (1 - pe)^2)
  se <- sqrt(max(v1, 0)); se0 <- sqrt(max(v0, 0))
  z <- kap / se0
  q <- stats::qnorm((1 + level) / 2)
  c(n = n, agree = sum(diag(P)), kappa = kap, se = se, low = kap - q * se, high = kap + q * se, z = z,
    p = 2 * stats::pnorm(-abs(z)))
}

# Kappa de Fleiss a partir de la matriz de recuentos (objetos × categorías).
kappa_fleiss <- function(counts) {
  N <- nrow(counts); m <- unname(rowSums(counts)[1])
  pj <- colSums(counts) / (N * m)
  Pi <- (rowSums(counts^2) - m) / (m * (m - 1))
  Pbar <- mean(Pi); Pe <- sum(pj^2)
  kap <- (Pbar - Pe) / (1 - Pe)
  pq <- pj * (1 - pj)
  se0 <- sqrt(2) / (sum(pq) * sqrt(N * m * (m - 1))) * sqrt(sum(pq)^2 - sum(pq * (1 - 2 * pj)))
  z <- kap / se0
  c(n = N, raters = m, kappa = kap, se0 = se0, z = z, p = 2 * stats::pnorm(-abs(z)))
}

# Alfa de Krippendorff. X: objetos × jueces (valores numéricos o códigos).
kripp_alpha <- function(X, level = "nominal") {
  X <- as.matrix(X)
  vals <- sort(unique(X[!is.na(X)]))
  K <- length(vals)
  O <- matrix(0, K, K)
  for (u in seq_len(nrow(X))) {
    x <- X[u, !is.na(X[u, ])]
    mu <- length(x)
    if (mu < 2) next
    idx <- match(x, vals)
    tb <- tabulate(idx, K)
    O <- O + (outer(tb, tb) - diag(tb)) / (mu - 1)
  }
  nc <- rowSums(O); n <- sum(nc)
  if (n <= 1 || K < 2) return(NA_real_)
  D <- switch(level,
    nominal = 1 - diag(K),
    interval = outer(vals, vals, "-")^2,
    ratio = { s <- outer(vals, vals, "+"); d <- outer(vals, vals, "-"); ifelse(s == 0, 0, (d / s)^2) },
    ordinal = {
      cs <- cumsum(nc)
      outer(seq_len(K), seq_len(K), Vectorize(function(c, k) {
        lo <- min(c, k); hi <- max(c, k)
        (sum(nc[lo:hi]) - (nc[c] + nc[k]) / 2)^2
      }))
    })
  1 - (n - 1) * sum(O * D) / sum(outer(nc, nc) * D)
}

# IC bootstrap BCa remuestreando los objetos (2000 réplicas, semilla fija):
# kappa de Fleiss y alfa de Krippendorff (Hayes y Krippendorff, 2007).
boot_units_ci <- function(n, stat, est, level, reps = 2000) {
  if (!is.finite(est) || n < 3) return(c(NA_real_, NA_real_))
  bt <- with_seed(20261210, replicate(reps, tryCatch(stat(sample.int(n, n, replace = TRUE)), error = function(e) NA_real_)))
  jk <- vapply(seq_len(n), function(i) tryCatch(stat(seq_len(n)[-i]), error = function(e) NA_real_), 0)
  if (sum(is.finite(bt)) < reps / 2 || any(!is.finite(jk))) return(c(NA_real_, NA_real_))
  bca_ci(est, bt, jk, level)
}

# Las seis formas del CCI (objetos × jueces, sin perdidos).
icc_forms <- function(X, level = .95) {
  X <- as.matrix(X)
  n <- nrow(X); k <- ncol(X)
  gm <- mean(X)
  SSR <- k * sum((rowMeans(X) - gm)^2)
  SSC <- n * sum((colMeans(X) - gm)^2)
  SST <- sum((X - gm)^2)
  SSE <- SST - SSR - SSC
  MSR <- SSR / (n - 1); MSC <- SSC / (k - 1); MSE <- SSE / ((n - 1) * (k - 1)); MSW <- (SSC + SSE) / (n * (k - 1))
  a <- (1 - level) / 2
  icc1 <- (MSR - MSW) / (MSR + (k - 1) * MSW)
  icc2 <- (MSR - MSE) / (MSR + (k - 1) * MSE + k * (MSC - MSE) / n)
  icc3 <- (MSR - MSE) / (MSR + (k - 1) * MSE)
  F1 <- MSR / MSW; df1 <- c(n - 1, n * (k - 1))
  F3 <- MSR / MSE; df3 <- c(n - 1, (n - 1) * (k - 1))
  FL1 <- F1 / stats::qf(1 - a, df1[1], df1[2]); FU1 <- F1 * stats::qf(1 - a, df1[2], df1[1])
  FL3 <- F3 / stats::qf(1 - a, df3[1], df3[2]); FU3 <- F3 * stats::qf(1 - a, df3[2], df3[1])
  Fj <- MSC / MSE
  vn <- (k - 1) * (n - 1) * (k * icc2 * Fj + n * (1 + (k - 1) * icc2) - k * icc2)^2
  vd <- (n - 1) * k^2 * icc2^2 * Fj^2 + (n * (1 + (k - 1) * icc2) - k * icc2)^2
  v <- vn / vd
  F3U <- stats::qf(1 - a, n - 1, v); F3L <- stats::qf(1 - a, v, n - 1)
  L2 <- n * (MSR - F3U * MSE) / (F3U * (k * MSC + (k * n - k - n) * MSE) + n * MSR)
  U2 <- n * (F3L * MSR - MSE) / (k * MSC + (k * n - k - n) * MSE + n * F3L * MSR)
  p1 <- stats::pf(F1, df1[1], df1[2], lower.tail = FALSE)
  p3 <- stats::pf(F3, df3[1], df3[2], lower.tail = FALSE)
  data.frame(
    form = c("ICC1", "ICC2", "ICC3", "ICC1k", "ICC2k", "ICC3k"),
    icc = c(icc1, icc2, icc3, (MSR - MSW) / MSR, (MSR - MSE) / (MSR + (MSC - MSE) / n), (MSR - MSE) / MSR),
    low = c((FL1 - 1) / (FL1 + k - 1), L2, (FL3 - 1) / (FL3 + k - 1), 1 - 1 / FL1, L2 * k / (1 + L2 * (k - 1)), 1 - 1 / FL3),
    high = c((FU1 - 1) / (FU1 + k - 1), U2, (FU3 - 1) / (FU3 + k - 1), 1 - 1 / FU1, U2 * k / (1 + U2 * (k - 1)), 1 - 1 / FU3),
    F = c(F1, F3, F3, F1, F3, F3), df1 = c(df1[1], df3[1], df3[1], df1[1], df3[1], df3[1]),
    df2 = c(df1[2], df3[2], df3[2], df1[2], df3[2], df3[2]), p = c(p1, p3, p3, p1, p3, p3),
    stringsAsFactors = FALSE)
}

kendall_w <- function(X) {
  X <- as.matrix(X)
  n <- nrow(X); m <- ncol(X)
  R <- apply(X, 2, rank)
  Rj <- rowSums(R)
  S <- sum((Rj - mean(Rj))^2)
  Tt <- sum(apply(X, 2, function(x) { t <- table(x); sum(t^3 - t) }))
  W <- 12 * S / (m^2 * (n^3 - n) - m * Tt)
  chisq <- m * (n - 1) * W
  c(W = W, chisq = chisq, df = n - 1, p = stats::pchisq(chisq, n - 1, lower.tail = FALSE), n = n, m = m)
}

# Ejecución --------------------------------------------------------------------------------

# Categorías de los jueces, en su orden aunque alguno no use todas: por sus
# códigos si son numéricos; si no, cada una detrás de la que la precede en la
# lista completa de categorías de cada juez.
rater_categories <- function(R, ds = NULL) {
  used <- unique(unlist(lapply(R, function(x) as.character(unique(x[!is.na(x)])))))
  codes <- unlist(lapply(names(R), function(v) {
    x <- R[[v]]
    lv <- if (is.factor(x)) levels(x) else as.character(sort(unique(x)))
    f <- if (is.factor(x)) factor(lv, levels = lv) else as.numeric(lv)
    info <- if (!is.null(ds)) ds$vars[[v]]
    num <- suppressWarnings(as.numeric(lv))
    if (anyNA(num) && !(is.data.frame(info$values) && nrow(info$values) &&
                        !anyNA(suppressWarnings(as.numeric(info$values$value))))) return(stats::setNames(rep(NA_real_, length(lv)), lv))
    stats::setNames(item_scores(f, info), lv)
  }))
  codes <- codes[!duplicated(names(codes))]
  if (!anyNA(codes[used])) return(used[order(codes[used])])
  out <- character(0)
  for (x in R) {
    lv <- if (is.factor(x)) levels(x) else as.character(sort(unique(x)))
    for (k in seq_along(lv)) if (!lv[k] %in% out)
      out <- append(out, lv[k], after = if (k == 1) 0 else match(lv[k - 1], out))
  }
  out[out %in% used]
}

run_agreement <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang, leading_zero = FALSE)
  raters <- options$raters
  if (length(raters) < 2) return(results(error_message(T("Elige al menos dos jueces.", "Choose at least two raters."))))
  level <- options$ci_level / 100
  lvl_txt <- format_number(options$ci_level, if (options$ci_level %% 1 == 0) 0 else 1, lang)
  ci_head <- T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt))
  R <- data[raters]
  m <- length(raters)
  is_nominal <- any(vapply(R, function(x) is.factor(x) && !is.ordered(x), TRUE))
  # Categorías comunes a todos los jueces (en su orden).
  cats <- if (all(vapply(R, is.numeric, TRUE))) as.character(sort(unique(unlist(R))))
          else rater_categories(R, ctx$dataset)
  Rc <- as.data.frame(lapply(R, as.character), stringsAsFactors = FALSE)
  cc <- stats::complete.cases(Rc)
  nc <- sum(cc)
  out <- list(); report <- character(0); notes <- character(0)
  if (nc < 2) return(results(error_message(T("No hay suficientes casos con calificaciones de todos los jueces.",
                                             "There are not enough cases rated by all raters."))))
  rows <- list()
  row <- function(coef, value, low = NA, high = NA, stat = NA, df = "", p = NA, n = nc)
    data.frame(coef = coef, value = value, low = low, high = high, stat = stat, df = df, p = p, n = n, stringsAsFactors = FALSE)
  weighted <- options$weights != "none"
  ztxt <- function(z) paste0("*z* = ", format_number(z, s$decimals, lang))
  citxt <- function(lo, hi) if (is.na(lo)) NA_character_ else format_ci(lo, hi, s$decimals, lang, leading_zero = FALSE)
  kname <- if (weighted) T(paste0("Kappa ponderada ", if (options$weights == "linear") "lineal" else "cuadr\u00e1tica"),
                           paste0("Weighted kappa (", options$weights, ")"))
           else T("Kappa de Cohen", "Cohen's kappa")

  if (isTRUE(options$pct)) {
    agree <- mean(apply(Rc[cc, , drop = FALSE], 1, function(r) length(unique(r)) == 1))
    rows[[length(rows) + 1]] <- row(T(if (m == 2) "Porcentaje de acuerdo" else "Porcentaje de acuerdo (todos los jueces)",
                                      if (m == 2) "Percent agreement" else "Percent agreement (all raters)"), 100 * agree)
    report <- c(report, paste0(T("Acuerdo: ", "Agreement: "), format_number(100 * agree, 1, lang), " %."))
  }
  if (isTRUE(options$cohen)) {
    pairs <- utils::combn(m, 2)
    kp <- lapply(seq_len(ncol(pairs)), function(j) kappa_cohen(Rc[cc, pairs[1, j]], Rc[cc, pairs[2, j]], cats, options$weights, level))
    if (m == 2) {
      k1 <- kp[[1]]
      rows[[length(rows) + 1]] <- row(kname, k1[["kappa"]], k1[["low"]], k1[["high"]], ztxt(k1[["z"]]), "", k1[["p"]])
      report <- c(report, paste0(kname, ": \u03ba = ", fnum(k1[["kappa"]]), ", ", T(paste0("IC ", lvl_txt, " % "), paste0(lvl_txt, "% CI ")),
                                 format_ci(k1[["low"]], k1[["high"]], s$decimals, lang, leading_zero = FALSE),
                                 ", *z* = ", format_number(k1[["z"]], s$decimals, lang), ", *p* ", p_text(k1[["p"]], s), "."))
    } else {
      light <- mean(vapply(kp, `[[`, 0, "kappa"))
      rows[[length(rows) + 1]] <- row(T(paste0(kname, ", media de las parejas (Light)"), paste0(kname, ", mean of pairs (Light)")), light)
      pt <- data.frame(r1 = raters[pairs[1, ]], r2 = raters[pairs[2, ]], n = vapply(kp, `[[`, 0, "n"),
                       agree = 100 * vapply(kp, `[[`, 0, "agree"), kappa = vapply(kp, `[[`, 0, "kappa"),
                       low = vapply(kp, `[[`, 0, "low"), high = vapply(kp, `[[`, 0, "high"),
                       z = vapply(kp, `[[`, 0, "z"), p = vapply(kp, `[[`, 0, "p"), stringsAsFactors = FALSE)
      pt$ci_txt <- mapply(citxt, pt$low, pt$high)
      attr(pt, "values") <- pt
      pt_shown <- pt
      pt_shown$r1[c(FALSE, pt_shown$r1[-1] == pt_shown$r1[-nrow(pt_shown)])] <- ""
      pair_table <- result_table(pt_shown, list(
        res_col("r1", T("Juez 1", "Rater 1"), "text"), res_col("r2", T("Juez 2", "Rater 2"), "text"), res_col("n", "*n*", "integer"),
        res_col("agree", T("% de acuerdo", "% agreement"), "percent"), res_col("kappa", "\u03ba", "number_nolead"),
        res_col("ci_txt", ci_head, "text"), res_col("z", "*z*", "number"), res_col("p", "*p*", "p")),
        title = paste0(kname, T(" de cada pareja de jueces", " for each pair of raters")),
        notes = T("IC con el error t\u00edpico asint\u00f3tico; *z* con el error t\u00edpico bajo la hip\u00f3tesis nula (\u03ba = 0).",
                  "CI with the asymptotic standard error; *z* with the standard error under the null hypothesis (\u03ba = 0)."))
      report <- c(report, paste0(kname, T(" media (Light): \u03ba = ", " mean (Light): \u03ba = "), fnum(light), "."))
    }
  }
  boot_used <- FALSE
  if (isTRUE(options$fleiss)) {
    counts <- t(apply(Rc[cc, , drop = FALSE], 1, function(r) table(factor(r, levels = cats))))
    fk <- kappa_fleiss(counts)
    fci <- boot_units_ci(nrow(counts), function(i) kappa_fleiss(counts[i, , drop = FALSE])[["kappa"]], fk[["kappa"]], level)
    boot_used <- TRUE
    rows[[length(rows) + 1]] <- row(T("Kappa de Fleiss", "Fleiss' kappa"), fk[["kappa"]], fci[1], fci[2], stat = ztxt(fk[["z"]]), p = fk[["p"]])
    report <- c(report, paste0(T("Kappa de Fleiss: \u03ba = ", "Fleiss' kappa: \u03ba = "), fnum(fk[["kappa"]]), ", *z* = ",
                               format_number(fk[["z"]], s$decimals, lang), ", *p* ", p_text(fk[["p"]], s), "."))
  }
  if (isTRUE(options$kripp)) {
    lev <- options$level
    if (lev %in% c("interval", "ratio") && !all(vapply(R, is.numeric, TRUE))) {
      notes <- c(notes, T("El alfa de Krippendorff de intervalo o de raz\u00f3n necesita calificaciones cuantitativas; se usa la m\u00e9trica ordinal.",
                          "Interval or ratio Krippendorff's alpha needs quantitative ratings; the ordinal metric is used."))
      lev <- "ordinal"
    }
    if (lev == "ordinal" && is_nominal) {
      notes <- c(notes, T("Con jueces nominales, el alfa de Krippendorff usa la m\u00e9trica nominal.",
                          "With nominal raters, Krippendorff's alpha uses the nominal metric."))
      lev <- "nominal"
    }
    codes <- if (all(vapply(R, is.numeric, TRUE))) as.matrix(R) else sapply(R, function(x) match(as.character(x), cats))
    ka <- kripp_alpha(codes, lev)
    n_k <- sum(rowSums(!is.na(codes)) >= 2)
    kci <- boot_units_ci(nrow(codes), function(i) kripp_alpha(codes[i, , drop = FALSE], lev), ka, level)
    boot_used <- TRUE
    lev_txt <- c(nominal = T("nominal", "nominal"), ordinal = T("ordinal", "ordinal"), interval = T("de intervalo", "interval"),
                 ratio = T("de raz\u00f3n", "ratio"))[[lev]]
    rows[[length(rows) + 1]] <- row(T(paste0("Alfa de Krippendorff (", lev_txt, ")"), paste0("Krippendorff's alpha (", lev_txt, ")")), ka,
                                    kci[1], kci[2], n = n_k)
    report <- c(report, paste0(T("Alfa de Krippendorff: \u03b1 = ", "Krippendorff's alpha: \u03b1 = "), fnum(ka), "."))
  }
  numeric_ok <- !is_nominal
  Xn <- if (numeric_ok) sapply(raters, function(v) item_scores(data[[v]], ctx$dataset$vars[[v]]))[cc, , drop = FALSE] else NULL
  if (isTRUE(options$kendall)) {
    if (!numeric_ok) notes <- c(notes, T("La *W* de Kendall necesita calificaciones ordinales o cuantitativas.", "Kendall's *W* needs ordinal or quantitative ratings."))
    else {
      kw_ <- kendall_w(Xn)
      rows[[length(rows) + 1]] <- row(T("*W* de Kendall", "Kendall's *W*"), kw_[["W"]],
                                      stat = paste0("\u03c7\u00b2(", format_number(kw_[["df"]], 0, lang), ") = ", format_number(kw_[["chisq"]], s$decimals, lang)),
                                      p = kw_[["p"]])
      report <- c(report, paste0(T("*W* de Kendall = ", "Kendall's *W* = "), fnum(kw_[["W"]]), ", \u03c7\u00b2(", format_number(kw_[["df"]], 0, lang), ") = ",
                                 format_number(kw_[["chisq"]], s$decimals, lang), ", *p* ", p_text(kw_[["p"]], s), "."))
    }
  }
  if (length(rows)) {
    tab <- do.call(rbind, rows)
    tab$value_txt <- lapply(seq_len(nrow(tab)), function(i)
      if (grepl("^(Porcentaje|Percent)", tab$coef[i])) paste0(format_number(tab$value[i], 1, lang), "\u00a0%") else tab$value[i])
    attr(tab, "values") <- tab
    has_ci <- any(!is.na(tab$low)); has_stat <- any(!is.na(tab$stat))
    tab$ci_txt <- mapply(citxt, tab$low, tab$high)
    cols <- c(list(res_col("coef", T("Coeficiente", "Coefficient"), "text"), res_col("value_txt", T("Valor", "Value"), "number_nolead")),
              if (has_ci) list(res_col("ci_txt", ci_head, "text")),
              if (has_stat) list(res_col("stat", T("Estad\u00edstico", "Statistic"), "text"), res_col("p", "*p*", "p")),
              list(res_col("n", "*n*", "integer")))
    out[[length(out) + 1]] <- result_table(tab, cols, title = T("Acuerdo entre jueces", "Inter-rater agreement"), notes = c(
      T(sprintf("%d jueces. *n*: objetos calificados por todos los jueces%s.", m,
                if (isTRUE(options$kripp)) " (en el alfa de Krippendorff, por al menos dos)" else ""),
        sprintf("%d raters. *n*: objects rated by all raters%s.", m,
                if (isTRUE(options$kripp)) " (for Krippendorff's alpha, by at least two)" else "")),
      if (isTRUE(options$cohen) && m == 2) T("Kappa: IC con el error t\u00edpico asint\u00f3tico; *z* con el error t\u00edpico bajo la hip\u00f3tesis nula (\u03ba = 0).",
                                             "Kappa: CI with the asymptotic standard error; *z* with the standard error under the null hypothesis (\u03ba = 0)."),
      if (isTRUE(options$fleiss)) T("Kappa de Fleiss: *z* con el error t\u00edpico bajo la hip\u00f3tesis nula.", "Fleiss' kappa: *z* with the standard error under the null hypothesis."),
      if (boot_used) T("Kappa de Fleiss y alfa de Krippendorff: IC bootstrap BCa (2000 remuestras de los objetos; Hayes y Krippendorff, 2007).",
                       "Fleiss' kappa and Krippendorff's alpha: BCa bootstrap CI (2000 resamples of the objects; Hayes & Krippendorff, 2007)."),
      if (isTRUE(options$kendall) && numeric_ok) T("*W* de Kendall: corregida por empates.", "Kendall's *W*: corrected for ties."),
      notes))
    if (isTRUE(options$cohen) && m > 2) out[[length(out) + 1]] <- pair_table
  } else if (length(notes)) {
    out[[length(out) + 1]] <- note(paste(notes, collapse = " "))
  }
  if (isTRUE(options$icc)) {
    if (!numeric_ok) {
      out[[length(out) + 1]] <- note(T("La correlaci\u00f3n intraclase necesita calificaciones ordinales o cuantitativas.",
                                       "The intraclass correlation needs ordinal or quantitative ratings."))
    } else {
      forms <- icc_forms(Xn, level)
      model <- options$icc_model; type <- if (model == "oneway") "agreement" else options$icc_type
      avg <- options$icc_unit == "average"
      form <- paste0(if (model == "oneway") "ICC1" else if (type == "agreement") "ICC2" else "ICC3", if (avg) "k" else "")
      ic <- forms[forms$form == form, , drop = FALSE]
      mw <- paste0(T("CCI", "ICC"), "(", if (model == "oneway") "" else if (type == "agreement") "A," else "C,", if (avg) "*k*" else "1", ")")
      model_txt <- c(random = T("dos factores aleatorios", "two-way random"), mixed = T("dos factores mixtos", "two-way mixed"),
                     oneway = T("un factor aleatorio", "one-way random"))[[model]]
      type_txt <- if (model == "oneway") NULL else if (type == "agreement") T("acuerdo absoluto", "absolute agreement") else T("consistencia", "consistency")
      unit_txt <- if (avg) T("medidas promedio", "average measures") else T("medidas individuales", "single measures")
      desc <- paste(c(model_txt, type_txt, unit_txt), collapse = ", ")
      ic$label <- paste0(mw, ": ", desc)
      attr(ic, "values") <- ic
      ic$ci_txt <- mapply(citxt, ic$low, ic$high)
      out[[length(out) + 1]] <- result_table(ic, list(
        res_col("label", T("Forma", "Form"), "text"), res_col("icc", T("CCI", "ICC"), "number_nolead"), res_col("ci_txt", ci_head, "text"),
        res_col("F", "*F*", "number"), res_col("df1", T("gl~1~", "df~1~"), "integer"), res_col("df2", T("gl~2~", "df~2~"), "integer"),
        res_col("p", "*p*", "p")),
        title = T("Correlaci\u00f3n intraclase", "Intraclass correlation"),
        notes = c(T(sprintf("*n* = %d objetos y %d jueces u ocasiones. Notaci\u00f3n e IC de McGraw y Wong (1996).", nc, m),
                    sprintf("*n* = %d objects and %d raters or occasions. McGraw and Wong (1996) notation and CIs.", nc, m)),
                  if (model == "oneway" && options$icc_type == "consistency")
                    T("Con un factor solo hay acuerdo absoluto.", "With one-way, there is only absolute agreement."),
                  if (model != "oneway") T("Los modelos aleatorio y mixto dan el mismo valor; cambia a qu\u00e9 jueces u ocasiones se generaliza.",
                                           "Random and mixed models give the same value; what changes is the raters or occasions generalized to."),
                  T("*F*: contraste de CCI = 0.", "*F*: test of ICC = 0.")))
      report <- c(report, paste0(gsub("\\*", "", mw), " (", desc, ") = ", fnum(ic$icc), ", ",
                                 T(paste0("IC ", lvl_txt, " % "), paste0(lvl_txt, "% CI ")),
                                 format_ci(ic$low, ic$high, s$decimals, lang, leading_zero = FALSE),
                                 ", *F*(", ic$df1, ", ", format_number(ic$df2, 0, lang), ") = ", format_number(ic$F, s$decimals, lang),
                                 ", *p* ", p_text(ic$p, s), "."))
    }
  }
  if (!length(out)) out <- list(note(T("Elige alg\u00fan coeficiente.", "Choose some coefficient.")))
  out[[length(out) + 1]] <- apa_report(report)
  do.call(results, out)
}
