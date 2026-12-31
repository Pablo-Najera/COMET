# Modelos mixtos (multinivel) --------------------------------------------------------------
#
# Especificación: `claude/especificacion-mixtos.md` (proyecto de COMET).
# Estructura de los niveles: R/mixed_design.R; estimación: R/mixed_engine.R y
# R/mixed_glmmtmb.R; tarjetas del panel: R/mixed_cards.R.

analysis_mixed <- function() {
  L <- function(es, en) list(es = es, en = en)
  preds <- function(v) unique(c(v$factors, v$covariates))
  inter_choices <- function(v) {
    p <- preds(v)
    if (length(p) < 2) return(character(0))
    unname(unlist(lapply(2:min(3, length(p)), function(k) apply(utils::combn(p, k), 2, paste, collapse = mixed_times))))
  }
  is_type <- function(...) { k <- c(...); function(v) v$dv_type %in% k }
  lin <- function(v) v$dv_type == "continuous" || (v$dv_type == "time" && identical(v$time_dist, "lognormal"))
  has_f <- function(v) length(v$factors) > 0
  comet_analysis(
    id = "mixed", menu = "mixed", order = 1,
    title = L("Modelos mixtos", "Mixed models"),
    keywords = kw(c("modelos mixtos", "multinivel", "jerarquicos", "hlm", "efectos aleatorios", "lme4", "intersecciones aleatorias",
                    "interceptos aleatorios", "pendientes aleatorias", "anidados", "cruzados", "medidas repetidas", "longitudinal", "cci",
                    "correlacion intraclase", "logistica mixta", "poisson mixta", "glmm", "lmm", "beta", "gamma", "binomial negativa",
                    "tiempos de reaccion", "recuentos", "proporciones", "interaccion entre niveles", "satterthwaite", "kenward-roger"),
                  c("mixed models", "multilevel", "hierarchical linear", "hlm", "random effects", "lme4", "random intercepts",
                    "random slopes", "nested", "crossed", "repeated measures", "longitudinal", "icc", "intraclass correlation",
                    "mixed logistic", "mixed poisson", "glmm", "lmm", "beta", "gamma", "negative binomial", "reaction times", "counts",
                    "proportions", "cross-level interaction", "satterthwaite", "kenward-roger")),
    options = list(
      opt_section("variables",
        opt_variables("dv", L("Variable dependiente", "Dependent variable"), multiple = FALSE,
                      help = L("Una fila por observaci\u00f3n (formato largo). Si cada medida est\u00e1 en una columna, usa antes Datos > Reestructurar.",
                               "One row per observation (long format). If each measure is in a column, use Data > Restructure first.")),
        opt_choice("dv_type", L("Tipo de variable dependiente", "Type of dependent variable"),
                   list(continuous = L("Continua", "Continuous"), binary = L("Binaria", "Binary"), count = L("Recuentos", "Counts"),
                        trials = L("Proporci\u00f3n: aciertos sobre un total", "Proportion: successes out of a total"),
                        proportion = L("Proporci\u00f3n: valores entre 0 y 1", "Proportion: values between 0 and 1"),
                        time = L("Tiempos", "Times")),
                   help = L("Tiempos: duraciones completas (p. ej., tiempos de reacci\u00f3n). Si hay casos censurados, hace falta un an\u00e1lisis de supervivencia, que COMET a\u00fan no tiene.",
                            "Times: complete durations (e.g., reaction times). With censored cases a survival analysis is needed, which COMET does not have yet.")),
        opt_variables("trials", L("N\u00famero total de intentos", "Total number of trials"), measures = c("continuous", "ordinal"), multiple = FALSE,
                      show_if = is_type("trials")),
        opt_variables("exposure", L("Exposici\u00f3n (opcional)", "Exposure (optional)"), measures = "continuous", multiple = FALSE, required = FALSE,
                      show_if = is_type("count"), help = L("Tiempo o tama\u00f1o en el que se han contado los sucesos: el modelo pasa a ser de tasas.",
                                                           "Time or size over which events were counted: the model becomes one of rates.")),
        opt_variables("cluster", L("Variables de agrupaci\u00f3n", "Grouping variables"),
                      help = L("Identifican los grupos de cada nivel: centros, aulas, sujetos con varias medidas, est\u00edmulos\u2026",
                               "They identify the groups of each level: centers, classrooms, subjects with several measures, stimuli\u2026")),
        opt_variables("factors", L("VI categ\u00f3ricas (factores)", "Categorical IVs (factors)"), measures = c("nominal", "ordinal"), required = FALSE),
        opt_variables("covariates", L("VI continuas (covariables)", "Continuous IVs (covariates)"), measures = "continuous", required = FALSE)
      ),
      opt_section("custom", label = L("Especificaci\u00f3n del modelo", "Model specification"),
        opt_mixed("design", L("Niveles y efectos", "Levels and effects"),
                  of = c("dv", "dv_type", "cluster", "factors", "covariates", "interactions", "time_dist", "link")),
        opt_pick("interactions", L("Otras interacciones", "Other interactions"), of = c("factors", "covariates"), choices = inter_choices,
                 help = L("Las interacciones entre niveles se marcan en las tarjetas (\u00abexplica la pendiente de\u2026\u00bb).",
                          "Cross-level interactions are chosen in the cards (\u201cexplains the slope of\u2026\u201d).")),
        opt_choice("count_dist", L("Distribuci\u00f3n", "Distribution"), list(poisson = "Poisson", nbinom = L("Binomial negativa", "Negative binomial")),
                   show_if = is_type("count")),
        opt_choice("time_dist", L("Distribuci\u00f3n de los tiempos", "Distribution of times"), list(gamma = "Gamma", lognormal = "Lognormal"),
                   show_if = is_type("time")),
        opt_choice("link", L("Enlace", "Link"), list(logit = "Logit", probit = "Probit"), show_if = is_type("binary", "trials")),
        opt_choice("dv_reference", L("Categor\u00eda de la VD que se modela", "DV category that is modeled"),
                   list(last = L("\u00daltima", "Last"), first = L("Primera", "First")), show_if = is_type("binary")),
        opt_checkbox("zero_inflated", L("Exceso de ceros", "Excess zeros"), FALSE, show_if = is_type("count"),
                     help = L("A\u00f1ade una probabilidad constante de que el valor sea un cero adicional (modelo inflado en ceros).",
                              "Adds a constant probability that the value is an extra zero (zero-inflated model).")),
        opt_checkbox("ordbeta", L("Beta ordenada (admite 0 y 1)", "Ordered beta (allows 0 and 1)"), FALSE, show_if = is_type("proportion"))
      ),
      opt_section("initial",
        opt_choice("estimator", L("Estimaci\u00f3n", "Estimation"), list(reml = "REML", ml = "ML"), show_if = lin),
        opt_choice("ddf", L("Grados de libertad", "Degrees of freedom"), list(satterthwaite = "Satterthwaite", kr = "Kenward-Roger"),
                   show_if = function(v) lin(v) && v$estimator == "reml",
                   help = L("Kenward-Roger es preferible con pocos grupos; con muchos casos tarda m\u00e1s.",
                            "Kenward-Roger is preferable with few groups; with many cases it takes longer.")),
        opt_choice("test_type", L("Pruebas globales", "Omnibus tests"),
                   list(wald = "Wald", lrt = L("Raz\u00f3n de verosimilitudes", "Likelihood ratio")), show_if = function(v) !lin(v)),
        opt_choice("reference", L("Categor\u00eda de referencia de los factores", "Reference category of the factors"),
                   list(first = L("Primera", "First"), last = L("\u00daltima", "Last")), show_if = has_f),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()
      ),
      opt_section("assumptions",
        opt_checkbox("normality", L("Normalidad de los residuos", "Normality of residuals"), TRUE, show_if = lin),
        opt_checkbox("homosced", L("Homocedasticidad (Breusch-Pagan y Levene)", "Homoscedasticity (Breusch-Pagan and Levene)"), TRUE, show_if = lin),
        opt_checkbox("ranef_normality", L("Normalidad de los efectos aleatorios", "Normality of random effects"), TRUE),
        opt_checkbox("dist_check", L("Ajuste de la distribuci\u00f3n", "Fit of the distribution"), TRUE, show_if = function(v) !lin(v) && v$dv_type != "binary"),
        opt_checkbox("overdispersion", L("Sobredispersi\u00f3n", "Overdispersion"), TRUE, show_if = is_type("count", "trials")),
        opt_checkbox("zero_check", L("Exceso de ceros", "Excess zeros"), TRUE, show_if = is_type("count")),
        opt_checkbox("collinearity", L("Colinealidad (tolerancia y VIF)", "Collinearity (tolerance and VIF)"), TRUE)
      ),
      opt_section("effect",
        opt_checkbox("r2", L("*R*\u00b2 marginal y condicional", "Marginal and conditional *R*\u00b2"), TRUE),
        opt_checkbox("explained", L("Varianza explicada en cada nivel", "Variance explained at each level"), TRUE, show_if = lin),
        opt_checkbox("ratios", L("Coeficientes exponenciados (razones)", "Exponentiated coefficients (ratios)"), TRUE,
                     show_if = function(v) v$dv_type != "continuous" && !(v$dv_type %in% c("binary", "trials") && v$link == "probit")),
        opt_checkbox("beta", L("Coeficientes estandarizados (\u03b2)", "Standardized coefficients (\u03b2)"), FALSE, show_if = is_type("continuous"))
      ),
      opt_section("custom", label = L("Comparaciones m\u00faltiples", "Multiple comparisons"),
        opt_group(L("Medias y contrastes planificados", "Means and planned contrasts"),
          opt_checkbox("emm", L("Medias marginales estimadas", "Estimated marginal means"), FALSE),
          opt_pick("contrast_factors", L("Factores", "Factors"), of = "factors", choices = function(v) v$factors),
          opt_choice("contrast_type", L("Tipo de contraste", "Contrast type"),
                     list(simple = L("Simple (frente a la primera categor\u00eda)", "Simple (vs. first category)"),
                          deviation = L("Desviaci\u00f3n (frente a la media global)", "Deviation (vs. grand mean)"),
                          repeated = L("Repetido (categor\u00edas consecutivas)", "Repeated (consecutive categories)"),
                          helmert = L("Helmert (frente a las siguientes)", "Helmert (vs. subsequent)"),
                          difference = L("Diferencia (frente a las anteriores)", "Difference (vs. previous)"),
                          polynomial = L("Polin\u00f3mico", "Polynomial"))), show_if = has_f),
        opt_group(L("Comparaciones post hoc", "Post hoc comparisons"),
          opt_pick("posthoc_terms", L("Factores", "Factors"), of = "factors", choices = function(v) v$factors),
          opt_checkbox("ph_tukey", "Tukey", TRUE), opt_checkbox("ph_bonferroni", "Bonferroni", FALSE),
          opt_checkbox("ph_holm", "Holm", FALSE), opt_checkbox("ph_scheffe", "Scheff\u00e9", FALSE),
          opt_checkbox("ph_bh", "Benjamini-Hochberg", FALSE), opt_checkbox("ph_by", "Benjamini-Yekutieli", FALSE),
          opt_checkbox("ph_none", L("Sin correcci\u00f3n", "No correction"), FALSE),
          opt_checkbox("ph_d", L("*d*", "*d*"), TRUE, show_if = is_type("continuous")),
          opt_checkbox("ph_ci", L("Intervalos de confianza", "Confidence intervals"), TRUE), show_if = has_f),
        opt_group(L("Efectos simples", "Simple effects"),
          opt_pick("se_factors", L("Factores de la interacci\u00f3n", "Interaction factors"), of = "factors", choices = function(v) v$factors, max = 3),
          opt_checkbox("se_evaluate", L("Evaluar los efectos simples", "Evaluate simple effects"), TRUE),
          opt_checkbox("se_compare", L("Comparar los efectos simples entre s\u00ed (diferencias de diferencias)",
                                       "Compare simple effects with each other (differences of differences)"), TRUE),
          opt_choice("se_adjust", L("Correcci\u00f3n al evaluarlos", "Correction when evaluating"),
                     list(holm = "Holm", bonferroni = "Bonferroni", tukey = "Tukey", bh = "Benjamini-Hochberg",
                          by = "Benjamini-Yekutieli", none = L("Sin correcci\u00f3n", "No correction"))),
          opt_choice("se_compare_adjust", L("Correcci\u00f3n al compararlos", "Correction when comparing"),
                     list(holm = "Holm", bonferroni = "Bonferroni", bh = "Benjamini-Hochberg", by = "Benjamini-Yekutieli",
                          none = L("Sin correcci\u00f3n", "No correction"))), show_if = function(v) length(v$factors) > 1),
        opt_checkbox("simple_slopes", L("Pendientes simples (interacciones con VI continuas)", "Simple slopes (interactions with continuous IVs)"), FALSE,
                     show_if = function(v) length(v$covariates) > 0,
                     help = L("Pendiente de una VI continua en cada categor\u00eda de la otra o en su media y a \u00b11 *DT*.",
                              "Slope of a continuous IV at each category of the other, or at its mean and \u00b11 *SD*."))
      ),
      opt_section("advanced",
        opt_checkbox("steps", L("Comparaci\u00f3n de modelos por pasos", "Step-by-step model comparison"), FALSE,
                     help = L("Del modelo nulo al elegido: VI de la observaci\u00f3n, pendientes aleatorias, VI de niveles superiores e interacciones entre niveles.",
                              "From the null model to the chosen one: observation-level IVs, random slopes, higher-level IVs and cross-level interactions.")),
        opt_checkbox("ranova", L("Pruebas de los efectos aleatorios", "Tests of the random effects"), FALSE),
        opt_checkbox("vc_ci", L("IC de los efectos aleatorios", "CIs of the random effects"), FALSE,
                     help = L("Con varios niveles puede tardar minutos.", "With several levels it can take minutes.")),
        opt_checkbox("influence", L("Grupos influyentes", "Influential groups"), FALSE),
        opt_checkbox("boot", L("IC con *bootstrap* param\u00e9trico", "Parametric bootstrap CIs"), FALSE),
        opt_number("n_boot", L("Muestras", "Samples"), 1000, min = 100, max = 10000, step = 100, show_if = function(v) isTRUE(v$boot)),
        opt_number("seed", L("Semilla", "Seed"), 1234, min = 1, max = 1e9, step = 1, show_if = function(v) isTRUE(v$boot)),
        opt_choice("optimizer", L("Optimizador", "Optimizer"), list(auto = L("Autom\u00e1tico", "Automatic"), bobyqa = "BOBYQA", nelder = "Nelder-Mead",
                                                                     nlminb = "nlminb", nloptwrap = "NLopt"),
                   show_if = function(v) lin(v) || v$dv_type %in% c("binary", "trials") ||
                     (v$dv_type == "count" && v$count_dist == "poisson" && !isTRUE(v$zero_inflated)))
      ),
      opt_section("plots",
        opt_checkbox("plot_effect", L("Efecto de una VI", "Effect of an IV"), FALSE),
        opt_pick("plot_x", L("Eje horizontal", "Horizontal axis"), of = c("factors", "covariates"), choices = preds, max = 1),
        opt_pick("plot_lines", L("L\u00edneas separadas", "Separate lines"), of = c("factors", "covariates"), choices = preds, max = 1),
        opt_checkbox("plot_groups", L("Una l\u00ednea por grupo", "One line per group"), FALSE, show_if = function(v) isTRUE(v$plot_effect)),
        opt_checkbox("plot_data", L("Mostrar los datos", "Show the data"), FALSE, show_if = function(v) isTRUE(v$plot_effect)),
        opt_checkbox("plot_ranef", L("Efectos aleatorios de cada grupo", "Random effects of each group"), FALSE),
        opt_checkbox("plot_resid", L("Residuos frente a pronosticados", "Residuals vs. predicted"), FALSE),
        opt_checkbox("plot_qq", L("Q-Q de los residuos", "Q-Q of residuals"), FALSE),
        opt_checkbox("plot_qq_ranef", L("Q-Q de los efectos aleatorios", "Q-Q of random effects"), FALSE)
      ),
      opt_section("save",
        opt_checkbox("save_pred", L("Pronosticados (con los efectos aleatorios)", "Predicted (with random effects)"), FALSE),
        opt_checkbox("save_fixed", L("Pronosticados (solo efectos fijos)", "Predicted (fixed effects only)"), FALSE),
        opt_checkbox("save_resid", L("Residuos", "Residuals"), FALSE),
        opt_checkbox("save_ranef", L("Efectos aleatorios de cada grupo", "Random effects of each group"), FALSE),
        opt_checkbox("save_center", L("VI centradas y medias de los grupos", "Centered IVs and group means"), FALSE)
      )
    ),
    conditions = list(plot_x = function(v) isTRUE(v$plot_effect), plot_lines = function(v) isTRUE(v$plot_effect)),
    run = run_mixed)
}

# Datos y modelo ---------------------------------------------------------------------------

# Prepara la VD, la estructura y las matrices del modelo.
mixed_prepare <- function(data, options, lang) {
  o <- options
  fam <- mixed_family(o, lang)
  o$covariates <- setdiff(o$covariates, o$factors)
  preds <- c(o$factors, o$covariates)
  used <- c(o$dv, o$trials, o$exposure, preds, o$cluster)
  dup <- unique(used[duplicated(used)])
  if (length(dup)) mixed_error(sprintf("La variable %s est\u00e1 en m\u00e1s de una caja.", dup[1]), sprintf("The variable %s is in more than one box.", dup[1]))
  d <- data[used]
  cc <- stats::complete.cases(d)
  full_n <- vapply(o$cluster, function(g) length(unique(stats::na.omit(d[[g]]))), 0L)
  d <- d[cc, , drop = FALSE]
  if (nrow(d) < 3) mixed_error("No hay casos suficientes para estimar el modelo.", "Not enough cases to estimate the model.")
  for (p in preds) if (length(unique(d[[p]])) < 2) mixed_error(sprintf("La VI %s no var\u00eda en los casos analizados.", p), sprintf("The IV %s does not vary in the analyzed cases.", p))
  y <- mixed_response(d, o, fam)
  layout <- mixed_layout(d, o$cluster, preds, o$design)
  # Un solo caso por grupo: los datos no están en formato largo.
  if (all(vapply(layout$groups, function(g) g$n == nrow(d), TRUE)) && fam$linear) mixed_error(
    "Cada grupo tiene una sola fila. Los modelos mixtos necesitan una fila por observaci\u00f3n: si las medidas est\u00e1n en columnas, usa antes Datos > Reestructurar.",
    "Each group has a single row. Mixed models need one row per observation: if the measures are in columns, use Data > Restructure first.")
  spec <- mixed_spec(layout, o, lang)
  z <- mixed_predictors(d, layout, spec)
  xlev <- lapply(Filter(is.factor, z), levels)
  mm <- list(z = z, xlev = xlev, terms = lapply(spec$fixed, `[[`, "parts"), reference = o$reference)
  X <- mixed_matrix(z, mm$terms, "ref", o$reference)
  if (!length(mm$terms)) { X <- matrix(1, nrow(d), 1, dimnames = list(NULL, "(Intercept)")); attr(X, "assign") <- 0L }
  if (qr(X)$rank < ncol(X)) mixed_fail(simpleError("rank"))
  re <- lapply(spec$random, function(r) list(f = layout$eff[[r$group]], group = r$group, int = r$int, cor = r$cor, slopes = r$slopes,
    blocks = lapply(r$slopes, function(p) mixed_matrix(z, list(p), if (r$cor) "ref" else "sum", o$reference, intercept = FALSE))))
  if (!length(re)) mixed_error("El modelo no tiene efectos aleatorios: marca al menos las intersecciones aleatorias de una agrupaci\u00f3n.",
                               "The model has no random effects: select at least the random intercepts of one grouping.")
  sp <- list(fam = fam, y = y$y, trials = y$trials, offset = if (length(o$exposure)) log(d[[o$exposure]]), X = X, re = unname(re),
             reml = !identical(o$estimator, "ml"), optimizer = o$optimizer)
  list(sp = sp, fam = fam, layout = layout, spec = spec, mm = mm, d = d, cc = cc, event = y$event, full_n = full_n,
       re_names = lapply(re, function(r) c(if (r$int) "(Intercept)", unlist(lapply(r$blocks, colnames)))))
}

mixed_response <- function(d, o, fam) {
  dv <- o$dv; y <- d[[dv]]
  if (fam$type == "binary") {
    lv <- if (is.factor(y)) levels(droplevels(y)) else sort(unique(y))
    if (length(lv) != 2) mixed_error(sprintf("Con el tipo \u00abBinaria\u00bb, %s debe tener dos categor\u00edas con datos (tiene %d).", dv, length(lv)),
                                     sprintf("With the \u201cBinary\u201d type, %s must have two categories with data (it has %d).", dv, length(lv)))
    ev <- if (identical(o$dv_reference, "first")) lv[1] else lv[2]
    return(list(y = as.numeric(as.character(y) == as.character(ev)), event = as.character(ev)))
  }
  if (is.factor(y)) {
    v <- suppressWarnings(as.numeric(as.character(y)))
    if (anyNA(v)) mixed_error(sprintf("%s es categ\u00f3rica: elige el tipo \u00abBinaria\u00bb o cambia su medida a continua.", dv),
                              sprintf("%s is categorical: choose the \u201cBinary\u201d type or change its measure to continuous.", dv))
    y <- v
  }
  if (stats::var(y) == 0) mixed_error(sprintf("La variable dependiente %s no var\u00eda (todos los casos tienen el mismo valor).", dv),
                                      sprintf("The dependent variable %s does not vary (all cases have the same value).", dv))
  whole <- function(x) all(x >= 0 & abs(x - round(x)) < 1e-8)
  tr <- NULL
  if (fam$type == "count") {
    if (!whole(y)) mixed_error(sprintf("Con el tipo \u00abRecuentos\u00bb, los valores de %s deben ser enteros no negativos.", dv),
                               sprintf("With the \u201cCounts\u201d type, the values of %s must be non-negative integers.", dv))
    if (length(o$exposure) && any(d[[o$exposure]] <= 0)) mixed_error("La exposici\u00f3n debe ser mayor que 0 en todos los casos.", "Exposure must be greater than 0 in all cases.")
  } else if (fam$type == "trials") {
    tr <- suppressWarnings(as.numeric(as.character(d[[o$trials]])))
    if (anyNA(tr) || !whole(y) || !whole(tr) || any(tr < 1) || any(y > tr)) mixed_error(
      sprintf("%s debe ser un n\u00famero entero de aciertos, entre 0 y el total de intentos (%s).", dv, o$trials),
      sprintf("%s must be a whole number of successes, between 0 and the total number of trials (%s).", dv, o$trials))
  } else if (fam$type == "proportion") {
    if (any(y < 0 | y > 1)) mixed_error(sprintf("Con este tipo, los valores de %s deben estar entre 0 y 1.", dv), sprintf("With this type, the values of %s must be between 0 and 1.", dv))
    ends <- sum(y == 0 | y == 1)
    if (ends && fam$dist == "beta") mixed_error(
      sprintf("%s tiene %d valores exactamente iguales a 0 o a 1, que la distribuci\u00f3n beta no admite. Marca \u00abBeta ordenada\u00bb en la especificaci\u00f3n del modelo.", dv, ends),
      sprintf("%s has %d values exactly equal to 0 or 1, which the beta distribution does not allow. Select \u201cOrdered beta\u201d in the model specification.", dv, ends))
    if (fam$dist == "ordbeta" && !(any(y == 0) && any(y == 1))) mixed_error(
      "La beta ordenada necesita valores iguales a 0 y a 1. Si no hay ninguno, usa la beta; si solo hay de un tipo, el otro punto de corte no se puede estimar.",
      "The ordered beta needs values equal to 0 and to 1. If there are none, use the beta; if there is only one kind, the other cutpoint cannot be estimated.")
  } else if (fam$type == "time" && any(y <= 0)) mixed_error(sprintf("Con el tipo \u00abTiempos\u00bb, los valores de %s deben ser mayores que 0.", dv),
                                                            sprintf("With the \u201cTimes\u201d type, the values of %s must be greater than 0.", dv))
  list(y = if (fam$dist == "lognormal") log(y) else y, trials = tr)
}

# Filas L (combinaciones de los coeficientes) para unos valores de algunas VI:
# las demás continuas, en su media; los demás factores, promediando sus categorías.
mixed_rows <- function(mm, set) {
  m <- length(set[[1]])
  used <- unique(unlist(mm$terms))
  other <- setdiff(intersect(names(mm$xlev), used), names(set))
  g <- if (length(other)) expand.grid(mm$xlev[other], KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE) else data.frame(row.names = 1L)
  k <- max(1L, nrow(g))
  z <- list()
  for (p in used) z[[p]] <- if (p %in% names(set)) rep(set[[p]], each = k) else if (p %in% other) rep(g[[p]], m) else rep(mean(mm$z[[p]]), m * k)
  for (p in intersect(names(mm$xlev), used)) z[[p]] <- factor(z[[p]], levels = mm$xlev[[p]])
  X <- mixed_matrix(z, mm$terms, "ref", mm$reference, mm$xlev)
  id <- rep(seq_len(m), each = k)
  out <- rowsum(unclass(X), id, reorder = FALSE) / k
  attr(out, "assign") <- NULL
  out
}

mixed_label <- function(x, T) if (identical(x, "(Intercept)")) T("Intersecci\u00f3n", "Intercept") else x

# Media en la escala de la VD para un predictor lineal.
mixed_mean <- function(fam, fit, eta) if (fam$dist == "ordbeta") tmb_ordbeta_mean(fit, eta) else (1 - fit$zi) * fam$inv(eta)

# Ejecución ----------------------------------------------------------------------------------

run_mixed <- function(data, options, ctx) {
  lang <- ctx$lang
  tryCatch(run_mixed_model(data, options, ctx), comet_mixed_error = function(e) results(error_message(e$text[[lang]])))
}

run_mixed_model <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings; o <- options
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals) format_number(x, d, lang)
  fcor <- function(x) format_number(x, s$decimals, lang, leading_zero = FALSE)
  step_msg <- function(es, en) { f <- getOption("comet.progress"); if (is.function(f)) f(T(es, en)) }
  level <- o$ci_level / 100
  lvl_txt <- level_text(o$ci_level, lang)
  ci_title <- T(sprintf("IC %s %%", lvl_txt), sprintf("%s%% CI", lvl_txt))
  pr <- mixed_prepare(data, o, lang)
  sp <- pr$sp; fam <- pr$fam; layout <- pr$layout; spec <- pr$spec; mm <- pr$mm; X <- sp$X
  dv <- o$dv; n <- nrow(X)
  gname <- vapply(sp$re, `[[`, "", "group")
  step_msg("modelo elegido", "chosen model")
  fit <- mixed_inference(mixed_fit(sp), o$ddf)
  ml <- function(f, ...) if (fam$linear && f$reml) mixed_fit(sp, ..., reml = FALSE) else f
  # Modelo nulo: las mismas intersecciones aleatorias, sin VI.
  re0 <- lapply(Filter(function(r) r$int, sp$re), function(r) { r$blocks <- list(); r$slopes <- list(); r })
  X0 <- X[, 1, drop = FALSE]; attr(X0, "assign") <- 0L
  is_null <- ncol(X) == 1 && all(vapply(sp$re, function(r) r$int && !length(r$blocks), TRUE))
  step_msg("modelo nulo", "null model")
  null <- if (is_null) fit else if (length(re0)) mixed_fit(sp, X = X0, re = re0)
  mu0 <- if (is.null(null)) NA_real_ else mixed_null_mean(fam, null)
  items <- list(); add <- function(x) if (!is.null(x)) items[[length(items) + 1]] <<- x

  # Resumen ----------------------------------------------------------------------------------
  eq <- mixed_equations(layout, spec, fam, dv, lang)
  info <- list(c(T("Distribuci\u00f3n", "Distribution"), paste0(fam$name, if (fam$zi) T(", con exceso de ceros", ", zero-inflated"))),
               c(T("Enlace", "Link"), fam$link_name),
               if (!is.null(pr$event)) c(T("Categor\u00eda que se modela", "Modeled category"), paste(dv, "=", pr$event)),
               c(T("Estimaci\u00f3n", "Estimation"), if (fam$linear) (if (fit$reml) "REML" else "ML") else T("ML (aproximaci\u00f3n de Laplace)", "ML (Laplace approximation)")),
               if (fam$linear) c(T("Grados de libertad", "Degrees of freedom"), if (fit$ddf == "kr") "Kenward-Roger" else "Satterthwaite"),
               c(T("Observaciones", "Observations"), format_number(n, 0, lang)),
               c(T("Convergencia", "Convergence"), if (!fit$ok) T("No", "No") else if (length(fit$singular)) T("S\u00ed (ajuste singular)", "Yes (singular fit)") else T("S\u00ed", "Yes")))
  info <- do.call(rbind, Filter(Negate(is.null), info))
  lost <- sum(!pr$cc)
  gl <- vapply(layout$groups, `[[`, 0L, "n")
  lost_g <- vapply(names(layout$groups), function(g) if (isTRUE(layout$groups[[g]]$repeated)) 0L else as.integer(pr$full_n[[g]] - gl[[g]]), 0L)
  add(result_table(data.frame(a = info[, 1], b = info[, 2], stringsAsFactors = FALSE),
    list(res_col("a", T("Informaci\u00f3n", "Information"), "text"), res_col("b", T("Modelo", "Model"), "text")), title = T("Resumen del modelo", "Model summary"),
    notes = c(if (!is.null(eq$levels)) vapply(eq$levels, function(l) paste0(l$title, ": ", paste(l$text, collapse = "; "), "."), ""),
              paste0(T("Modelo combinado: ", "Combined model: "), eq$combined, "."),
              if (lost) paste0(T(sprintf("Se excluyen %d casos con valores perdidos (exclusi\u00f3n por filas)", lost),
                                 sprintf("%d cases with missing values are excluded (row-wise)", lost)),
                if (any(lost_g > 0)) paste0(T("; con ellos se pierden grupos enteros: ", "; whole groups are lost with them: "),
                                            paste(sprintf("%d %s %s", lost_g[lost_g > 0], T("de", "of"), names(lost_g)[lost_g > 0]), collapse = ", ")), "."),
              if (isTRUE(ctx$weighted)) T("Datos ponderados: cada fila se repite dentro de su grupo tantas veces como indica su peso.",
                                          "Weighted data: each row is repeated within its group as many times as its weight indicates."))))
  ord <- c(layout$chain, layout$crossed)
  lev_of <- function(g) { i <- match(g, rev(layout$chain)); if (is.na(i)) NA else i + 1L }
  lev_name <- function(g) if (is.na(lev_of(g))) T("Cruzada", "Crossed") else sprintf(T("Nivel %d", "Level %d"), lev_of(g))
  gt <- do.call(rbind, lapply(rev(ord), function(g) { G <- layout$groups[[g]]
    data.frame(level = lev_name(g), group = g, n = G$n, inside = G$parent %||% "\u2014", min = min(G$size), mean = mean(G$size), max = max(G$size), stringsAsFactors = FALSE) }))
  gt <- gt[order(gt$level == T("Cruzada", "Crossed"), gt$level), ]
  add(result_table(gt, list(res_col("level", T("Nivel", "Level"), "text"), res_col("group", T("Agrupaci\u00f3n", "Grouping"), "text"),
    res_col("n", T("Grupos", "Groups"), "integer"), res_col("inside", T("Dentro de", "Within"), "text"), res_col("min", T("M\u00edn.", "Min."), "integer"),
    res_col("mean", T("Media", "Mean")), res_col("max", T("M\u00e1x.", "Max."), "integer")), title = T("Agrupaciones", "Groupings"),
    notes = c(T("M\u00edn., media y m\u00e1x.: observaciones por grupo.", "Min., mean and max.: observations per group."),
              unlist(lapply(layout$groups, function(g) if (isTRUE(g$repeated)) T(
                sprintf("Los identificadores de %s se repiten en varios grupos de %s: cada combinaci\u00f3n se cuenta como un grupo distinto.", g$name, g$parent),
                sprintf("The identifiers of %s are repeated in several groups of %s: each combination counts as a different group.", g$name, g$parent)))))))
  for (nt in mixed_warnings(fit, pr, null, T)) add(note(nt))

  # Modelo nulo y CCI ---------------------------------------------------------------------------
  if (!is.null(null)) {
    v0 <- vapply(null$vc, function(S) S[1, 1], 0); names(v0) <- vapply(null$re, `[[`, "", "group")
    vd <- mixed_dist_var(fam, null, mu0); tot <- sum(v0) + vd
    icc <- vapply(names(v0), function(g) sum(v0[intersect(names(v0), c(g, layout$groups[[g]]$up))]) / tot, 0)
    nt <- data.frame(comp = c(names(v0), if (fam$linear) T("Residual (observaci\u00f3n)", "Residual (observation)") else T("De la distribuci\u00f3n", "Distribution")),
                     var = c(v0, vd), pct = 100 * c(v0, vd) / tot, icc = c(icc, NA), stringsAsFactors = FALSE)
    attr(nt, "values") <- nt
    add(result_table(nt, list(res_col("comp", T("Componente", "Component"), "text"), res_col("var", T("Varianza", "Variance")),
      res_col("pct", T("% del total", "% of total")), res_col("icc", T("CCI", "ICC"), "number_nolead")),
      title = T("Modelo nulo y correlaci\u00f3n intraclase", "Null model and intraclass correlation"),
      notes = c(paste0(T("Modelo sin VI, con las mismas intersecciones aleatorias. Intersecci\u00f3n = ", "Model without IVs, with the same random intercepts. Intercept = "), fnum(null$beta[1]), "."),
        T("CCI: correlaci\u00f3n entre dos observaciones del mismo grupo.", "ICC: correlation between two observations of the same group."),
        if (any(vapply(names(v0), function(g) length(intersect(names(v0), layout$groups[[g]]$up)) > 0, TRUE)))
          T("Compartir un grupo implica compartir tambi\u00e9n aquellos en los que est\u00e1 anidado: el CCI suma sus varianzas.",
            "Sharing a group implies sharing those in which it is nested: the ICC adds their variances."),
        if (!fam$linear) T("Varianzas y CCI en la escala del enlace; la de la distribuci\u00f3n, seg\u00fan Nakagawa et al. (2017).",
                           "Variances and ICC on the link scale; that of the distribution, according to Nakagawa et al. (2017)."))))
  }

  # Ajuste ------------------------------------------------------------------------------------
  fit_ml <- if (is_null) NULL else ml(fit)
  null_ml <- if (is.null(null)) NULL else if (fam$linear && null$reml) mixed_fit(sp, X = X0, re = re0, reml = FALSE) else null
  jac <- if (fam$dist == "lognormal") -sum(sp$y) else 0
  r2 <- mixed_r2(fam, fit, mu0)
  frow <- function(name, f, r) data.frame(model = name, k = f$npar, ll = f$ll + jac, aic = aic_of(f) - 2 * jac, bic = aic_of(f, log(n)) - 2 * jac, r2m = r[[1]], r2c = r[[2]], stringsAsFactors = FALSE)
  ft <- rbind(if (!is.null(null_ml)) frow(T("Nulo", "Null"), null_ml, mixed_r2(fam, null, mu0)), if (!is_null) frow(T("Elegido", "Chosen"), fit_ml, r2))
  attr(ft, "values") <- ft
  add(result_table(ft, c(list(res_col("model", T("Modelo", "Model"), "text"), res_col("k", T("Par\u00e1metros", "Parameters"), "integer"), res_col("ll", "ln *L*"),
      res_col("aic", "AIC"), res_col("bic", "BIC")), if (isTRUE(o$r2)) list(res_col("r2m", T("*R*\u00b2 marginal", "Marginal *R*\u00b2"), "number_nolead"),
      res_col("r2c", T("*R*\u00b2 condicional", "Conditional *R*\u00b2"), "number_nolead"))), title = T("Ajuste", "Fit"),
    notes = c(if (fam$linear && fit$reml) T(sprintf("ln *L*, AIC y BIC con ML, para poder comparar modelos con distintas VI. Con REML, los del modelo elegido son %s, %s y %s.",
                fnum(fit$ll + jac), fnum(aic_of(fit) - 2 * jac), fnum(aic_of(fit, log(n)) - 2 * jac)),
                sprintf("ln *L*, AIC and BIC with ML, so that models with different IVs can be compared. With REML, those of the chosen model are %s, %s and %s.",
                fnum(fit$ll + jac), fnum(aic_of(fit) - 2 * jac), fnum(aic_of(fit, log(n)) - 2 * jac))),
              if (isTRUE(o$r2)) T("*R*\u00b2 marginal: varianza explicada por los efectos fijos; condicional: por los fijos y los aleatorios.",
                                  "Marginal *R*\u00b2: variance explained by the fixed effects; conditional: by the fixed and random effects."),
              if (isTRUE(o$r2) && fam$zi) T("El *R*\u00b2 se refiere a la parte de los recuentos.", "*R*\u00b2 refers to the count part."),
              if (jac != 0) T("ln *L*, AIC y BIC en la escala original de la VD, comparables con los de la gamma.", "ln *L*, AIC and BIC on the original DV scale, comparable with those of the gamma."))))

  # Efectos fijos ------------------------------------------------------------------------------
  cn <- colnames(X); report <- character(0)
  tname <- names(spec$fixed)
  if (length(tname)) {
    Xs <- mixed_matrix(mm$z, mm$terms, "sum", o$reference)
    Ls <- mixed_type3(X, Xs)
    lrt <- !fam$linear && identical(o$test_type, "lrt")
    if (lrt) step_msg("pruebas globales", "omnibus tests")
    om <- do.call(rbind, lapply(seq_along(tname), function(t) {
      r <- if (lrt) {
        keep <- attr(Xs, "assign") != t; f0 <- mixed_fit(sp, X = Xs[, keep, drop = FALSE])
        chi <- max(0, 2 * (fit$ll - f0$ll)); data.frame(stat = chi, df1 = sum(!keep), df2 = NA, p = stats::pchisq(chi, sum(!keep), lower.tail = FALSE))
      } else mixed_joint(fit, Ls[[t]])
      cbind(data.frame(effect = tname[t], stringsAsFactors = FALSE), r)
    }))
    attr(om, "values") <- om
    add(result_table(om, c(list(res_col("effect", T("Efecto", "Effect"), "text"), res_col("stat", if (fam$linear) "*F*" else "\u03c7\u00b2")),
      if (fam$linear) list(res_col("df1", T("*gl*~1~", "*df*~1~"), "integer"), res_col("df2", T("*gl*~2~", "*df*~2~"))) else list(res_col("df1", T("*gl*", "*df*"), "integer")),
      list(res_col("p", "*p*", "p"))), title = T("Efectos fijos: pruebas globales", "Fixed effects: omnibus tests"),
      notes = T(paste0("Pruebas de tipo III", if (fam$linear) "." else if (lrt) ", de raz\u00f3n de verosimilitudes." else ", de Wald."),
                paste0("Type III tests", if (fam$linear) "." else if (lrt) ", likelihood ratio." else ", Wald."))))
    for (i in seq_len(nrow(om))) report <- c(report, if (fam$linear) sprintf("%s: *F*(%d, %s) = %s, *p* %s.", om$effect[i], as.integer(om$df1[i]), fnum(om$df2[i]), fnum(om$stat[i]), p_text(om$p[i], s))
      else sprintf("%s: \u03c7\u00b2(%d) = %s, *p* %s.", om$effect[i], as.integer(om$df1[i]), fnum(om$stat[i]), p_text(om$p[i], s)))
  }
  est <- mixed_est(fit, diag(ncol(X)))
  q <- stats::qt((1 + level) / 2, est$df)
  stage <- c(0L, vapply(spec$fixed, `[[`, 1L, "stage"))[attr(X, "assign") + 1L]
  lv <- c("", vapply(spec$fixed, function(t) t$level %||% "", ""))[attr(X, "assign") + 1L]
  sect <- ifelse(stage == 0, "", ifelse(is.na(lv), T("Entre niveles", "Cross-level"), ifelse(!nzchar(lv), T("Observaci\u00f3n", "Observation"), lv)))
  o_sec <- order(match(sect, unique(c("", T("Observaci\u00f3n", "Observation"), rev(layout$chain), layout$crossed, T("Entre niveles", "Cross-level")))))
  ct <- data.frame(level = sect, term = vapply(cn, mixed_label, "", T = T), est, low = est$est - q * est$se, high = est$est + q * est$se, stringsAsFactors = FALSE)
  ct$ratio <- exp(ct$est); ct$rlow <- exp(ct$low); ct$rhigh <- exp(ct$high)
  sx <- apply(X, 2, function(x) if (all(x %in% c(0, 1))) 1 else stats::sd(x))
  ct$beta <- ct$est * sx / stats::sd(sp$y); ct$beta[1] <- NA
  ct <- ct[o_sec, ]
  values <- ct
  ct$level[c(FALSE, ct$level[-1] == ct$level[-nrow(ct)])] <- ""
  show_ratio <- isTRUE(o$ratios) && !is.null(fam$ratio)
  ct$ratio_txt <- lapply(seq_len(nrow(ct)), function(i) format_est_ci(ct$ratio[i], ct$rlow[i], ct$rhigh[i], s$decimals, lang))
  attr(ct, "values") <- values
  refs <- vapply(names(mm$xlev), function(f) paste(f, "=", if (o$reference == "last") utils::tail(mm$xlev[[f]], 1) else mm$xlev[[f]][1]), "")
  cen <- attr(mm$z, "centered")
  center_notes <- c(if (length(cen$grand)) paste0(T("Centradas en la media general: ", "Centered at the grand mean: "), paste(cen$grand, collapse = ", "), "."),
    if (length(cen$group)) paste0(T("Centradas en la media del grupo: ", "Centered at the group mean: "), paste(cen$group, collapse = ", "), "."),
    if (length(spec$means)) T("Las medias de los grupos est\u00e1n centradas en la media general. La VI centrada recoge el efecto dentro de los grupos; su media, el efecto entre grupos.",
                              "Group means are centered at the grand mean. The centered IV carries the within-group effect; its mean, the between-group effect."))
  add(result_table(ct, c(if (length(tname)) list(res_col("level", T("Nivel", "Level"), "text")), list(res_col("term", T("T\u00e9rmino", "Term"), "text"), res_col("est", "*B*"), res_col("se", T("*ET*", "*SE*"))),
      list(res_col("ci", ci_title, "ci")), if (isTRUE(o$beta) && fam$type == "continuous") list(res_col("beta", "\u03b2", "number")),
      list(res_col("t", if (fam$linear) "*t*" else "*z*")), if (fam$linear) list(res_col("df", T("*gl*", "*df*"))), list(res_col("p", "*p*", "p")),
      if (show_ratio) list(res_col("ratio_txt", paste0(fam$ratio, " [", ci_title, "]"), "number"))),
    title = T("Efectos fijos: coeficientes", "Fixed effects: coefficients"),
    notes = c(if (length(refs) && any(names(mm$xlev) %in% unlist(mm$terms))) paste0(T("Categor\u00edas de referencia: ", "Reference categories: "), paste(refs, collapse = "; "), "."), center_notes,
              if (!fam$linear || fam$dist == "lognormal") T(sprintf("*B* en la escala del enlace: %s.", fam$link_name), sprintf("*B* on the link scale: %s.", fam$link_name)),
              if (show_ratio) switch(fam$ratio, OR = T("OR = raz\u00f3n de ventajas.", "OR = odds ratio."), RT = , RR = T("RT = raz\u00f3n de tasas (o de recuentos medios).", "RR = rate ratio (or ratio of mean counts)."),
                                     if (fam$dist == "lognormal") T("RM = raz\u00f3n de medias geom\u00e9tricas.", "MR = ratio of geometric means.") else T("RM = raz\u00f3n de medias.", "MR = mean ratio.")),
              if (isTRUE(o$beta) && fam$type == "continuous") T("\u03b2 = *B* \u00b7 *DT*(*x*) / *DT*(*y*); en las variables ficticias (0/1), *B* / *DT*(*y*).",
                                                                "\u03b2 = *B* \u00b7 *SD*(*x*) / *SD*(*y*); for dummy (0/1) variables, *B* / *SD*(*y*)."))))
  for (i in which(values$term != T("Intersecci\u00f3n", "Intercept"))) report <- c(report, paste0(values$term[i], ": *B* = ", fnum(values$est[i]), ", ", ci_title, " [", fnum(values$low[i]), "; ", fnum(values$high[i]), "], ",
    if (fam$linear) paste0("*t*(", fnum(values$df[i]), ") = ") else "*z* = ", fnum(values$t[i]), ", *p* ", p_text(values$p[i], s), if (show_ratio) paste0(", ", fam$ratio, " = ", fnum(values$ratio[i])), "."))

  # Efectos aleatorios ---------------------------------------------------------------------------
  vci <- if (isTRUE(o$vc_ci)) { step_msg("IC de los efectos aleatorios", "CIs of the random effects"); mixed_vc_ci(fit, level) }
  rl <- lapply(pr$re_names, function(x) unname(vapply(x, mixed_label, "", T = T)))
  rows <- list(); cors <- list()
  for (k in seq_along(fit$vc)) {
    S <- fit$vc[[k]]; sd <- sqrt(pmax(0, diag(S))); known <- attr(S, "known")
    for (i in seq_along(sd)) { ci <- if (is.null(vci)) c(NA, NA) else vci$find(k, i)
      rows[[length(rows) + 1]] <- data.frame(group = if (i == 1) gname[k] else "", term = rl[[k]][i], var = S[i, i], sd = sd[i], low = ci[1], high = ci[2], stringsAsFactors = FALSE) }
    if (length(sd) > 1) for (i in 2:length(sd)) for (j in seq_len(i - 1)) if (known[i, j]) { ci <- if (is.null(vci)) c(NA, NA) else vci$find(k, i, j)
      cors[[length(cors) + 1]] <- data.frame(group = gname[k], a = rl[[k]][j], b = rl[[k]][i], cov = S[i, j], r = S[i, j] / (sd[i] * sd[j]), low = ci[1], high = ci[2], stringsAsFactors = FALSE) }
  }
  if (fam$linear) rows[[length(rows) + 1]] <- data.frame(group = T("Residual", "Residual"), term = "", var = fit$sigma2, sd = sqrt(fit$sigma2),
                                                        low = if (is.null(vci)) NA else vci$sigma[1], high = if (is.null(vci)) NA else vci$sigma[2], stringsAsFactors = FALSE)
  vt <- do.call(rbind, rows); attr(vt, "values") <- vt
  extra <- c(if (fam$dist == "nbinom") T(sprintf("Par\u00e1metro de dispersi\u00f3n de la binomial negativa: \u03b8 = %s (cuanto menor, m\u00e1s dispersi\u00f3n).", fnum(fit$disp)), sprintf("Dispersion parameter of the negative binomial: \u03b8 = %s (the smaller, the more dispersion).", fnum(fit$disp))),
    if (fam$dist %in% c("beta", "ordbeta")) T(sprintf("Precisi\u00f3n de la beta: \u03c6 = %s.", fnum(fit$disp)), sprintf("Precision of the beta: \u03c6 = %s.", fnum(fit$disp))),
    if (fam$dist == "gamma") T(sprintf("Coeficiente de variaci\u00f3n de la gamma: %s.", fnum(fit$disp)), sprintf("Coefficient of variation of the gamma: %s.", fnum(fit$disp))),
    if (fam$zi) T(sprintf("Probabilidad de un cero adicional: %s.", fcor(fit$zi)), sprintf("Probability of an extra zero: %s.", fcor(fit$zi))),
    if (any(vapply(sp$re, function(r) !r$cor && length(r$blocks) > 0 && any(vapply(r$slopes, function(p) any(p %in% names(mm$xlev)), TRUE)), TRUE)))
      T("Sin correlaciones, las pendientes de los factores son desviaciones respecto a la media de sus categor\u00edas.", "Without correlations, factor slopes are deviations from the mean of their categories."),
    if (!is.null(vci)) (if (vci$method == "profile") T("IC de la *DT* por perfil de verosimilitud.", "CI of the *SD* by profile likelihood.") else T("IC de la *DT* de Wald en escala logar\u00edtmica.", "Wald CI of the *SD* on the log scale.")),
    if (isTRUE(o$vc_ci) && is.null(vci)) T("No se han podido calcular los IC (perfil de verosimilitud).", "The CIs could not be computed (profile likelihood)."))
  add(result_table(vt, c(list(res_col("group", T("Agrupaci\u00f3n", "Grouping"), "text"), res_col("term", T("Efecto", "Effect"), "text"), res_col("var", T("Varianza", "Variance")), res_col("sd", T("*DT*", "*SD*"))),
    if (!is.null(vci)) list(res_col("ci", paste0(ci_title, T(" (*DT*)", " (*SD*)")), "ci"))), title = T("Efectos aleatorios", "Random effects"), notes = extra))
  if (length(cors)) { kt <- do.call(rbind, cors); attr(kt, "values") <- kt; kt$group[c(FALSE, kt$group[-1] == kt$group[-nrow(kt)])] <- ""
    add(result_table(kt, c(list(res_col("group", T("Agrupaci\u00f3n", "Grouping"), "text"), res_col("a", T("Efecto 1", "Effect 1"), "text"), res_col("b", T("Efecto 2", "Effect 2"), "text"),
      res_col("cov", T("Covarianza", "Covariance")), res_col("r", "*r*", "number_nolead")), if (!is.null(vci)) list(res_col("ci", paste0(ci_title, " (*r*)"), "ci"))),
      title = T("Correlaciones entre los efectos aleatorios", "Correlations between random effects"))) }

  # Varianza explicada ------------------------------------------------------------------------
  if (isTRUE(o$explained) && fam$linear && !is.null(null) && length(tname)) {
    v1 <- vapply(names(v0), function(g) { S <- fit$vc[[match(g, gname)]]; S[1, 1] }, 0)
    ev <- data.frame(comp = c(names(v0), T("Residual (observaci\u00f3n)", "Residual (observation)")), v0 = c(v0, null$sigma2), v1 = c(v1, fit$sigma2), stringsAsFactors = FALSE)
    ev$pct <- 100 * (ev$v0 - ev$v1) / ev$v0
    ev$pct[!is.finite(ev$pct)] <- NA
    attr(ev, "values") <- ev
    slopes <- any(vapply(sp$re, function(r) length(r$blocks) > 0, TRUE))
    add(result_table(ev, list(res_col("comp", T("Componente", "Component"), "text"), res_col("v0", T("Modelo nulo", "Null model")), res_col("v1", T("Modelo elegido", "Chosen model")),
      res_col("pct", T("% explicado", "% explained"))), title = T("Varianza explicada en cada nivel", "Variance explained at each level"),
      notes = c(T("Reducci\u00f3n de la varianza de las intersecciones y de la residual respecto al modelo nulo.", "Reduction of the intercept and residual variances relative to the null model."),
        if (any(ev$pct < 0, na.rm = TRUE)) T("Puede ser negativa: al a\u00f1adir una VI de un nivel inferior, la varianza estimada de un nivel superior puede aumentar.",
                                            "It can be negative: when a lower-level IV is added, the estimated variance of a higher level can increase."),
        if (slopes) T("Con pendientes aleatorias, la varianza de las intersecciones es la que hay cuando las VI con pendiente aleatoria valen 0: depende de c\u00f3mo est\u00e9n centradas.",
                      "With random slopes, the intercept variance is that at the 0 of the IVs with random slopes: it depends on how they are centered."))))
  }
  if (isTRUE(o$r2)) report <- c(report, sprintf(T("*R*\u00b2 marginal = %s; *R*\u00b2 condicional = %s.", "Marginal *R*\u00b2 = %s; conditional *R*\u00b2 = %s."), fcor(r2[[1]]), fcor(r2[[2]])))
  if (!is.null(null)) report <- c(report, paste0(T("CCI del modelo nulo: ", "ICC of the null model: "), paste(sprintf("%s = %s", names(icc), vapply(icc, fcor, "")), collapse = "; "), "."))
  add(apa_report(report))

  cx <- list(o = o, T = T, fnum = fnum, level = level, ci_title = ci_title, lang = lang, s = s, fam = fam, fit = fit, sp = sp, pr = pr, mm = mm, gname = gname, rl = rl,
             n = n, step_msg = step_msg, null_ml = null_ml, mu0 = mu0, re0 = re0, X0 = X0, dv = dv, jac = jac, ctx = ctx)
  for (it in c(mixed_out_steps(cx), mixed_out_ranova(cx), mixed_out_boot(cx), mixed_out_assumptions(cx), mixed_out_influence(cx), mixed_out_means(cx),
               mixed_out_slopes(cx), mixed_out_plots(cx))) add(it)
  do.call(results, c(items, list(save = mixed_out_save(cx))))
}

# Avisos en lenguaje claro ---------------------------------------------------------------------

mixed_warnings <- function(fit, pr, null, T) {
  out <- character(0)
  layout <- pr$layout; nm <- function(k) sp_group(pr, k); lab <- function(k, i) mixed_label(pr$re_names[[k]][i], T)
  what <- function(k, i) if (pr$re_names[[k]][i] == "(Intercept)") T(paste("las intersecciones de", nm(k)), paste("the intercepts of", nm(k))) else
    T(paste("la pendiente de", lab(k, i), "en", nm(k)), paste("the slope of", lab(k, i), "in", nm(k)))
  if (isTRUE(fit$fallback)) out <- c(out, T("El optimizador elegido no ha podido estimar el modelo: se ha usado el autom\u00e1tico.", "The chosen optimizer could not estimate the model: the automatic one was used."))
  if (!fit$ok) out <- c(out, T(
    sprintf("**El modelo no ha convergido**, tampoco con otros optimizadores (%d intentos): los resultados no son fiables. Prueba a centrar o a cambiar de escala las VI continuas, a quitar las correlaciones o la pendiente aleatoria con menos varianza, o a revisar si hay grupos con muy pocos casos.", fit$tried),
    sprintf("**The model has not converged**, not even with other optimizers (%d attempts): the results are not reliable. Try centering or rescaling the continuous IVs, removing the correlations or the random slope with the least variance, or checking for groups with very few cases.", fit$tried)))
  else if (fit$same) out <- c(out, T("Hay avisos del optimizador, pero varios optimizadores llegan a la misma soluci\u00f3n: se da por v\u00e1lida.",
                                     "There are optimizer warnings, but several optimizers reach the same solution: it is accepted."))
  for (z in fit$singular) out <- c(out, switch(z$type,
    zero = T(sprintf("Ajuste singular: la varianza de %s se estima en 0. Los datos no muestran diferencias entre los grupos en ese efecto; se puede quitar del modelo. COMET no lo quita por su cuenta.", what(z$k, z$i)),
             sprintf("Singular fit: the variance of %s is estimated as 0. The data show no differences between groups in that effect; it can be removed from the model. COMET does not remove it by itself.", what(z$k, z$i))),
    cor = T(sprintf("Ajuste singular: la correlaci\u00f3n entre %s y %s se estima en %s. No hay informaci\u00f3n suficiente para estimarla; prueba a quitar la correlaci\u00f3n. COMET no la quita por su cuenta.", what(z$k, z$j), what(z$k, z$i), if (z$r > 0) "1" else "\u22121"),
            sprintf("Singular fit: the correlation between %s and %s is estimated as %s. There is not enough information to estimate it; try removing the correlation. COMET does not remove it by itself.", what(z$k, z$j), what(z$k, z$i), if (z$r > 0) "1" else "\u22121")),
    T(sprintf("Ajuste singular: los efectos aleatorios de %s son redundantes entre s\u00ed. Prueba a quitar las correlaciones o alguna pendiente.", nm(z$k)),
      sprintf("Singular fit: the random effects of %s are redundant with each other. Try removing the correlations or a slope.", nm(z$k)))))
  g <- vapply(pr$sp$re, `[[`, "", "group"); n <- vapply(g, function(x) layout$groups[[x]]$n, 0L)
  for (i in which(n < 5)) out <- c(out, T(sprintf("%s solo tiene %d grupos: su varianza se estima muy mal. Es preferible incluir esa variable como factor (VI categ\u00f3rica).", g[i], n[i]),
                                         sprintf("%s has only %d groups: its variance is estimated very poorly. It is preferable to include that variable as a factor (categorical IV).", g[i], n[i])))
  few <- n >= 5 & n < 30
  if (any(few) && fit$ddf == "satterthwaite" && fit$reml) { w <- paste(sprintf("%s (%d)", g[few], n[few]), collapse = ", ")
    out <- c(out, T(sprintf("Con menos de 30 grupos se recomiendan los grados de libertad de Kenward-Roger: %s.", w), sprintf("With fewer than 30 groups, Kenward-Roger degrees of freedom are recommended: %s.", w))) }
  out
}
sp_group <- function(pr, k) pr$sp$re[[k]]$group
