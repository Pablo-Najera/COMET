# Casos de la validación externa (opciones de COMET equivalentes a las de jamovi, JASP y SPSS).
# Los usan dev-docs/validacion/comet.R y tests/testthat/test-validacion.R.
preparar <- function(d) {
  for (j in 1:9) d[[paste0("o", j)]] <- d[[paste0("i", j)]]  # los ítems, como ordinales
  for (j in 1:3) d[[paste0("n", j)]] <- d[[paste0("j", j)]]  # los jueces, como nominales
  ds <- comet_dataset(d, "validacion")
  medida <- list(nominal = c("g2", "g3", "bin", "nom", "dic1", "dic2", "dic3", paste0("n", 1:3)), ordinal = c("ord", paste0("o", 1:9)),
                 continuous = c("edad", "y1", "y2", "y3", "x1", "x2", "dv", "likert1", "likert2", paste0("t", rep(1:2, each = 3), "k", 1:3), paste0("i", 1:9), "j1", "j2", "j3"))
  for (m in names(medida)) for (v in medida[[m]]) ds <- set_measure(ds, v, m)
  ds
}
it <- paste0("i", 1:9); RM6 <- c("t1k1", "t1k2", "t1k3", "t2k1", "t2k2", "t2k3")
F3 <- list(list(name = "F1", items = it[1:3]), list(name = "F2", items = it[4:6]), list(name = "F3", items = it[7:9]))
des <- list(mode = TRUE, trimmed = TRUE, variance = TRUE, range = TRUE, iqr = TRUE, cv = TRUE, se = TRUE, ci = TRUE, quartiles = TRUE, percentiles_on = TRUE, percentiles = "10 90", skew = TRUE, kurt = TRUE, shape_se = TRUE, sum = TRUE, shapiro = TRUE, lilliefors = TRUE)
esf <- list(es_omegap = TRUE, es_etap = TRUE, es_etag = TRUE, es_omega = TRUE, es_eta = TRUE, sph_none = TRUE, sph_gg = TRUE, sph_hf = TRUE, normality = TRUE, levene = TRUE, slopes = TRUE)
phs <- list(ph_tukey = TRUE, ph_bonferroni = TRUE, ph_holm = TRUE, ph_scheffe = TRUE, ph_none = TRUE)
A <- function(id, ...) { x <- list(...); r <- list(); for (k in seq_along(x)) if (is.null(names(x)) || !nzchar(names(x)[k])) r <- utils::modifyList(r, x[[k]]) else r[names(x)[k]] <- x[k]; list(id = id, o = r) }
casos <- list(
  descriptivos = A("descriptives", vars = c("y1", "y3", "edad"), des),
  descriptivos_tipo7 = A("descriptives", vars = c("y1", "y3", "edad"), des, quantile_type = "type7"),
  descriptivos_grupo = A("descriptives", vars = c("y1", "y3"), split_by = "g3", des),
  frecuencias = A("descriptives", vars = c("g3", "ord"), freq = TRUE),
  extremos = A("descriptives", vars = c("y1", "y3"), extremes = TRUE, extremes_n = 5),
  t_una = A("ttest_one", vars = "y1", mu = 50, wilcoxon = TRUE, p_asymptotic = TRUE, es_g = TRUE),
  t_una_y3 = A("ttest_one", vars = "y3", mu = 3, wilcoxon = TRUE, p_asymptotic = TRUE, es_g = TRUE),
  t_ind = A("ttest_ind", vars = c("y1", "y3"), group = "g2", mann_whitney = TRUE, p_asymptotic = TRUE, es_g = TRUE),
  t_ind_media = A("ttest_ind", vars = c("y1", "y3"), group = "g2", levene_center = "mean", es_g = TRUE),
  t_ind_mayor = A("ttest_ind", vars = "y1", group = "g2", mann_whitney = TRUE, p_asymptotic = TRUE, alternative = "less"),
  t_rel = A("ttest_paired", vars1 = c("t1k1", "likert1"), vars2 = c("t2k1", "likert2"), wilcoxon = TRUE, sign = TRUE, p_asymptotic = TRUE, es_g = TRUE, es_standardizer = "dz", pair_cor = TRUE),
  t_rel_dav = A("ttest_paired", vars1 = "t1k1", vars2 = "t2k1", es_standardizer = "dav"),
  anova_uno = A("anova", dv = "y1", between = "g3", levene_center = "mean", welch = TRUE, brown_forsythe = TRUE, kruskal = TRUE, p_asymptotic = TRUE, esf, phs, posthoc_terms = "g3", ph_games = TRUE, ph_dunn = TRUE),
  anova_uno_y3 = A("anova", dv = "y3", between = "g3", levene_center = "mean", welch = TRUE, kruskal = TRUE, p_asymptotic = TRUE, esf, phs, posthoc_terms = "g3", ph_games = TRUE, ph_dunn = TRUE),
  anova_dos = A("anova", dv = "y1", between = c("g2", "g3"), levene_center = "mean", esf, phs, posthoc_terms = c("g3", "g2:g3"), se_factors = c("g2", "g3"), se_adjust = "none"),
  anova_dos_ss2 = A("anova", dv = "y1", between = c("g2", "g3"), ss_type = "2", esf),
  anova_dos_ss1 = A("anova", dv = "y1", between = c("g2", "g3"), ss_type = "1", esf),
  ancova = A("anova", dv = "y1", between = c("g2", "g3"), covariates = "edad", levene_center = "mean", esf, phs, posthoc_terms = "g3"),
  anova_rm = A("anova", dv = RM6, within = "tiempo(t1, t2); tarea(k1, k2, k3)", esf, phs, posthoc_terms = "tarea"),
  anova_mixto = A("anova", dv = RM6, within = "tiempo(t1, t2); tarea(k1, k2, k3)", between = "g3", levene_center = "mean", esf),
  friedman = A("anova", dv = RM6[1:3], within = "tarea(k1, k2, k3)", friedman = TRUE, p_asymptotic = TRUE, ph_conover = TRUE, posthoc_terms = "tarea", phs, esf),
  manova = A("manova", dv = c("y1", "y2", "y3"), between = "g3", mv_hotelling = TRUE, mv_roy = TRUE, levene_center = "mean", normality = TRUE, univariate_adjust = "none"),
  mancova = A("manova", dv = c("y1", "y2", "y3"), between = c("g2", "g3"), covariates = "edad", mv_hotelling = TRUE, mv_roy = TRUE, levene_center = "mean", univariate_adjust = "none"),
  correlacion = A("correlation", vars = c("y1", "y2", "y3", "likert1"), spearman = TRUE, kendall = TRUE, layout = "pairs", covariance = TRUE, show_n = TRUE, p_asymptotic = TRUE),
  correlacion_mayor = A("correlation", vars = c("y1", "y2", "y3"), spearman = TRUE, kendall = TRUE, layout = "pairs", alternative = "greater", p_asymptotic = TRUE),
  parcial = A("correlation", vars = c("y1", "y2", "y3"), partial = c("edad", "x1"), spearman = TRUE, kendall = TRUE, layout = "pairs", show_n = TRUE, p_asymptotic = TRUE),
  lineal = A("linreg", dv = "dv", block1 = c("x1", "x2"), block2 = c("edad", "g2"), dw = TRUE, partial = TRUE, f2 = TRUE, ic = TRUE, all_models = TRUE, influence = TRUE),
  log_bin = A("logreg", dv = "bin", block1 = "x1", block2 = c("edad", "g2"), ci_method = "wald", lrt = TRUE, ic = TRUE, all_models = TRUE),
  log_bin_perfil = A("logreg", dv = "bin", block1 = c("x1", "g2"), ci_method = "profile", lrt = TRUE, ic = TRUE),
  log_firth = A("logreg", dv = "bin", block1 = c("x1", "g2"), firth = TRUE),
  probit = A("logreg", dv = "ord", block1 = c("x1", "g2"), link = "probit", ci_method = "wald", ic = TRUE),
  log_ord = A("logreg", dv = "ord", block1 = c("x1", "g2"), ci_method = "profile", lrt = TRUE, ic = TRUE),
  log_ord_wald = A("logreg", dv = "ord", block1 = c("x1", "g2"), ci_method = "wald", ic = TRUE),
  log_multi = A("logreg", dv = "nom", block1 = c("x1", "g2"), ci_method = "wald", lrt = TRUE, ic = TRUE),
  binomial = A("binomial", vars = c("g3", "bin"), p0 = .4, ci_method = "clopper"),
  binomial_wilson = A("binomial", vars = c("g3", "bin"), p0 = .4, ci_method = "wilson"),
  bondad = A("chisq_gof", var = "g3", expected = "custom", proportions = "1; 2; 2", adj_resid = TRUE),
  bondad_iguales = A("chisq_gof", var = "g3", adj_resid = TRUE),
  independencia = A("chisq_ind", rows = "g3", cols = "ord", c_expected = TRUE, c_row = TRUE, c_col = TRUE, c_total = TRUE, c_resid = TRUE, c_adj = TRUE, lr = TRUE, fisher = TRUE, linear = TRUE, v_corr = TRUE, cc = TRUE, gamma = TRUE, taub = TRUE, tauc = TRUE, somers = TRUE),
  independencia2x2 = A("chisq_ind", rows = "g2", cols = "bin", yates = TRUE, lr = TRUE, fisher = TRUE, linear = TRUE, phi = TRUE, cc = TRUE, or = TRUE, rr = TRUE, rd = TRUE, rd_ci = "wald", c_adj = TRUE, c_resid = TRUE),
  mantel = A("chisq_ind", rows = "g2", cols = "bin", layers = "g3", mh = TRUE, or = TRUE),
  mcnemar = A("mcnemar", vars = c("dic1", "dic2"), exact = TRUE, chisq = TRUE, correct = TRUE),
  bowker = A("mcnemar", vars = c("n1", "n2"), chisq = TRUE),
  cochran = A("mcnemar", vars = c("dic1", "dic2", "dic3")),
  fiabilidad = A("items", items = it, omega_method = "minres", alpha_drop = TRUE, omega_drop = TRUE, lambda2 = TRUE, lambda6 = TRUE, split = TRUE, mean_r = TRUE),
  acuerdo = A("agreement", raters = c("j1", "j2", "j3"), level = "nominal", fleiss = TRUE, kripp = TRUE),
  acuerdo_pond = A("agreement", raters = c("j1", "j2", "j3"), level = "ordinal", weights = "quadratic", kripp = TRUE, kendall = TRUE),
  acuerdo_lineal = A("agreement", raters = c("j1", "j2", "j3"), level = "interval", weights = "linear", kripp = TRUE),
  afe_ml = A("factor", items = it, model = "efa", n_factors = 3, estimator = "ML", rotation = "oblimin", fit_info = TRUE, fit_trad = TRUE, kmo_items = TRUE, usrmr = FALSE, load_extra = TRUE),
  afe_varimax = A("factor", items = it, model = "efa", n_factors = 3, estimator = "ML", rotation = "varimax", fit_info = TRUE, fit_trad = TRUE, usrmr = FALSE),
  afe_promax = A("factor", items = it, model = "efa", n_factors = 3, estimator = "ML", rotation = "promax"),
  afe_uls = A("factor", items = it, model = "efa", n_factors = 3, estimator = "ULS", rotation = "oblimin", fit_trad = TRUE, usrmr = FALSE),
  afc = A("factor", items = it, model = "cfa", factors = F3, estimator = "ML", unstd = TRUE, fit_info = TRUE, fit_trad = TRUE, usrmr = FALSE, mod_indices = TRUE, mi_min = 0, load_extra = TRUE),
  afc_mlr = A("factor", items = it, model = "cfa", factors = F3, estimator = "MLR", unstd = TRUE, fit_info = TRUE, fit_trad = TRUE, usrmr = FALSE),
  afc_fiml = A("factor", items = it, model = "cfa", factors = F3, estimator = "ML", missing = "fiml", unstd = TRUE, fit_info = TRUE, fit_trad = TRUE, usrmr = FALSE),
  afc_wlsmv = A("factor", items = paste0("o", 1:9), model = "cfa", factors = lapply(F3, function(f) { f$items <- sub("i", "o", f$items); f }), estimator = "WLSMV", unstd = TRUE, fit_info = TRUE, fit_trad = TRUE, usrmr = FALSE),
  afc_orden2 = A("factor", items = it, model = "cfa", structure = "higher", factors = F3, estimator = "ML", unstd = TRUE, fit_info = TRUE, fit_trad = TRUE, usrmr = FALSE, load_extra = TRUE, rel_omega = TRUE),
  afc_invarianza = A("factor", items = it, model = "cfa", factors = F3, estimator = "ML", inv_type = "groups", inv_group = "g2", fit_trad = TRUE, fit_info = TRUE, usrmr = FALSE))
for (m in c("oneway", "random", "mixed")) for (u in c("single", "average"))
  casos[[paste0("cci_", m, "_", u)]] <- A("agreement", raters = c("j1", "j2", "j3"), pct = FALSE, cohen = FALSE, icc = TRUE, icc_model = m, icc_unit = u, icc_type = if (m == "mixed") "consistency" else "agreement")
for (k in c("simple", "deviation", "repeated", "helmert", "difference", "polynomial"))
  casos[[paste0("contraste_", k)]] <- A("anova", dv = "y1", between = "g3", contrast_factors = "g3", contrast_type = k)
