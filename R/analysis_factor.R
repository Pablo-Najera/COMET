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
  model_in <- function(...) { m <- c(...); function(v) v$model %in% m }
  is_target <- function(v) v$rotation %in% c("target", "target_orth")
  is_bifactor_efa <- function(v) identical(v$model, "efa") && identical(v$structure, "bifactor")
  comet_analysis(
    id = "factor", menu = "psychometrics", order = 3,
    title = L("An\u00e1lisis factorial", "Factor analysis"),
    keywords = kw(c("exploratorio", "confirmatorio", "afe", "afc", "cargas factoriales", "kmo", "bartlett", "rotacion", "oblimin",
                    "geomin", "promax", "varimax", "target", "indices de modificacion", "fdi", "determinacion",
                    "omega", "orion", "estructura interna", "validez", "lavaan", "cfi", "rmsea", "srmr", "gfi", "haberman",
                    "puntuaciones factoriales", "regularizado", "lazo", "lasso", "mcp", "penalizacion", "cargas cruzadas", "ecfa", "bic"),
                  c("exploratory", "confirmatory", "efa", "cfa", "factor loadings", "kmo", "bartlett", "rotation", "oblimin",
                    "geomin", "promax", "varimax", "target", "modification indices", "fdi", "determinacy",
                    "omega", "orion", "internal structure", "validity", "lavaan", "cfi", "rmsea", "srmr", "gfi", "haberman",
                    "factor scores", "regularized", "lasso", "mcp", "penalty", "cross-loadings", "ecfa", "bic")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal")),
        opt_variables("inv_group", L("Grupos (invarianza de medida)", "Groups (measurement invariance)"),
                      measures = c("nominal", "ordinal"), multiple = FALSE, required = FALSE,
                      help = L("Variable con los grupos que se comparan. Se usa con el AFC y la invarianza entre grupos.",
                               "Variable with the groups to compare. It is used with CFA and invariance across groups."),
                      show_if = function(v) v$model == "cfa" && identical(v$inv_type, "groups"))),
      opt_section("initial",
        opt_choice("estimator", L("Estimador", "Estimator"),
                   list(auto = L("Autom\u00e1tico", "Automatic"), ML = "ML", MLR = "MLR", ULS = "ULS", ULSM = "ULSM", ULSMV = "ULSMV",
                        WLS = "WLS", WLSM = "WLSM", WLSMV = "WLSMV"),
                   help = L(paste("Autom\u00e1tico: ML con \u00edtems cuantitativos; ULSMV (correlaciones polic\u00f3ricas) si alguno es ordinal.",
                                  "En el regularizado: ML, ULS o DWLS (WLS se estima con DWLS); con M o MV, \u03c7\u00b2 e \u00edndices corregidos."),
                            paste("Automatic: ML with quantitative items; ULSMV (polychoric correlations) if any is ordinal.",
                                  "In the regularized model: ML, ULS or DWLS (WLS is fitted with DWLS); with M or MV, corrected \u03c7\u00b2 and indices."))),
        opt_choice("missing", L("Valores perdidos", "Missing values"),
                   list(listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"),
                        fiml = L("M\u00e1xima verosimilitud con informaci\u00f3n completa (ML y MLR)", "Full-information maximum likelihood (ML and MLR)")),
                   show_if = function(v) v$model != "reg"),
        opt_report()),
      opt_section("custom", label = L("Especificaci\u00f3n del modelo", "Model specification"),
        opt_choice("model", L("Tipo de an\u00e1lisis", "Type of analysis"),
                   list(efa = L("An\u00e1lisis factorial exploratorio (AFE)", "Exploratory factor analysis (EFA)"),
                        cfa = L("An\u00e1lisis factorial confirmatorio (AFC)", "Confirmatory factor analysis (CFA)"),
                        reg = L("An\u00e1lisis factorial regularizado (AFR)", "Regularized factor analysis (RFA)"),
                        ecfa = L("An\u00e1lisis factorial exploratorio-confirmatorio (AFEC)", "Exploratory-confirmatory factor analysis (ECFA)")),
                   help = L(paste("AFR: las cargas cruzadas se penalizan; de poca penalizaci\u00f3n (cerca del AFE) a mucha (el AFC).",
                                  "AFEC: se estima un AFE, se fijan en 0 las cargas que no son relevantes y se estima el AFC."),
                            paste("Regularized: cross-loadings are penalized, from little penalty (close to EFA) to a lot (CFA).",
                                  "ECFA: an EFA is fitted, the loadings that are not relevant are fixed at 0 and the CFA is fitted."))),
        opt_choice("structure", L("Estructura", "Structure"),
                   list(corr = L("Factores correlacionados", "Correlated factors"),
                        bifactor = L("Bifactor", "Bifactor"),
                        higher = L("Segundo orden", "Second order")),
                   help = L(paste("Bifactor: factores generales y espec\u00edficos, ortogonales. Segundo orden: los factores de primer orden",
                                  "dependen de factores de segundo orden. En el AFE, un general (o un factor de segundo orden)."),
                            paste("Bifactor: general and specific factors, orthogonal. Second order: the first-order factors depend on",
                                  "second-order factors. In EFA, one general (or one second-order) factor.")),
                   show_if = model_in("efa", "cfa")),
        opt_number("n_factors", L("N\u00famero de factores", "Number of factors"), 1, min = 1, max = 20, step = 1,
                   help = L("Con bifactor, los espec\u00edficos (adem\u00e1s del general); con segundo orden, los de primer orden (al menos tres).",
                            "With bifactor, the specific factors (besides the general one); with second order, the first-order ones (at least three)."),
                   show_if = function(v) v$model %in% c("efa", "ecfa") && (!is_target(v) || is_bifactor_efa(v))),
        opt_choice("bifactor_method", L("M\u00e9todo bifactor", "Bifactor method"),
                   list(slid = L("SLiD (target iterativa con cortes emp\u00edricos)", "SLiD (iterative target with empirical cut-offs)"),
                        sl = L("Schmid-Leiman", "Schmid-Leiman"),
                        jb = L("Bi-cuartim\u00edn de Jennrich y Bentler", "Jennrich and Bentler's bi-quartimin")),
                   help = L(paste("SLiD (Garc\u00eda-Garz\u00f3n et al., 2019) parte de Schmid-Leiman y rota hacia una matriz objetivo que se",
                                  "actualiza hasta que no cambia. Schmid-Leiman impone cargas proporcionales; el bi-cuartim\u00edn puede caer en",
                                  "m\u00ednimos locales."),
                            paste("SLiD (Garc\u00eda-Garz\u00f3n et al., 2019) starts from Schmid-Leiman and rotates towards a target matrix",
                                  "that is updated until it does not change. Schmid-Leiman imposes proportional loadings; bi-quartimin",
                                  "may fall into local minima.")),
                   show_if = is_bifactor_efa),
        opt_choice("rotation", L("Rotaci\u00f3n", "Rotation"),
                   list(oblimin = L("Oblimin (cuartim\u00edn)", "Oblimin (quartimin)"), geomin = L("Geom\u00edn", "Geomin"),
                        promax = "Promax", target = L("Target (parcialmente especificada)", "Target (partially specified)"),
                        varimax = L("(Varimax)", "(Varimax)"), quartimax = L("(Cuartimax)", "(Quartimax)"),
                        geomin_orth = L("(Geom\u00edn ortogonal)", "(Orthogonal geomin)"),
                        target_orth = L("(Target ortogonal)", "(Orthogonal target)"),
                        none = L("Sin rotar", "Unrotated")),
                   help = L(paste("Primero las oblicuas; entre par\u00e9ntesis, las ortogonales. Con target, los factores se definen abajo.",
                                  "Con segundo orden o bifactor (SLiD y Schmid-Leiman), la rotaci\u00f3n oblicua de primer orden."),
                            paste("Oblique first; orthogonal ones in parentheses. With target, the factors are defined below.",
                                  "With second order or bifactor (SLiD and Schmid-Leiman), the oblique first-order rotation.")),
                   show_if = function(v) v$model %in% c("efa", "ecfa") && !(is_bifactor_efa(v) && identical(v$bifactor_method, "jb"))),
        opt_subscales("factors", L("Factores y sus \u00edtems", "Factors and their items"),
                      of = "items", add_label = L("A\u00f1adir factor", "Add factor"),
                      help = L(paste("En el AFC y el regularizado, el modelo: cada factor con sus \u00edtems (en el regularizado, las dem\u00e1s",
                                     "cargas son las cruzadas, que se penalizan). Con rotaci\u00f3n target, la matriz objetivo:",
                                     "cada \u00edtem deber\u00eda cargar en su factor y no en los dem\u00e1s."),
                               paste("In CFA and the regularized model, the model: each factor with its items (in the regularized model,",
                                     "the other loadings are the cross-loadings, which are penalized). With target rotation, the target",
                                     "matrix: each item should load on its factor and not on the others.")),
                      show_if = function(v) v$model %in% c("cfa", "reg") || (v$model %in% c("efa", "ecfa") && is_target(v) && !is_bifactor_efa(v))),
        opt_subscales("generals", L("Factores generales y sus \u00edtems", "General factors and their items"),
                      of = "items", add_label = L("A\u00f1adir factor general", "Add general factor"),
                      help = L(paste("Bifactor: los factores de arriba son los espec\u00edficos. Vac\u00edo: un factor general con todos los \u00edtems.",
                                     "Puede haber varios generales, cada uno con sus \u00edtems."),
                               paste("Bifactor: the factors above are the specific ones. Empty: one general factor with all the items.",
                                     "There can be several general factors, each with its items.")),
                      show_if = function(v) v$model == "cfa" && identical(v$structure, "bifactor")),
        opt_checkbox("generals_cor", L("Factores generales correlacionados entre s\u00ed", "Correlated general factors"), FALSE,
                     show_if = function(v) v$model == "cfa" && identical(v$structure, "bifactor") && length(v$generals) > 1),
        opt_subscales("higher", L("Factores de segundo orden y sus factores", "Second-order factors and their factors"),
                      of = "factors", add_label = L("A\u00f1adir factor de segundo orden", "Add second-order factor"),
                      choices = function(v) vapply(v$factors %||% list(), function(f) f$name %||% "", ""),
                      help = L(paste("Vac\u00edo: un factor de segundo orden con todos los factores de arriba. Con solo dos factores de primer",
                                     "orden, sus dos cargas se igualan para identificar el modelo."),
                               paste("Empty: one second-order factor with all the factors above. With only two first-order factors,",
                                     "their two loadings are set equal to identify the model.")),
                      show_if = function(v) v$model == "cfa" && identical(v$structure, "higher")),
        opt_text("syntax", L("Sintaxis de lavaan (opcional)", "lavaan syntax (optional)"), rows = 4,
                 placeholder = L("F1 =~ item1 + item2 + item3", "F1 =~ item1 + item2 + item3"),
                 help = L(paste("Si se escribe, sustituye a los factores definidos arriba. Se aplica al salir del cuadro o con Ctrl + Intro.",
                                "Usa los nombres de las variables."),
                          paste("If written, it replaces the factors defined above. It is applied on leaving the box or with Ctrl + Enter.",
                                "Use the variable names.")),
                 show_if = function(v) v$model == "cfa" && identical(v$structure, "corr")),
        opt_checkbox("reg_bic", L("Elegir la penalizaci\u00f3n por BIC", "Choose the penalty by BIC"), TRUE,
                     show_if = model_in("reg")),
        opt_slider("reg_position", L("Penalizaci\u00f3n de las cargas cruzadas", "Penalty on the cross-loadings"), 50,
                   min = 0, max = 100, step = 1, left = L("AFE", "EFA"), right = L("AFC", "CFA"),
                   help = L("0: la menor penalizaci\u00f3n de la rejilla (cerca del AFE); 100: todas las cargas cruzadas en 0 (el AFC).",
                            "0: the smallest penalty in the grid (close to EFA); 100: all cross-loadings at 0 (CFA)."),
                   show_if = function(v) v$model == "reg" && !isTRUE(v$reg_bic)),
        opt_pick("error_cors", L("Correlaciones entre errores", "Error correlations"), of = "items",
                 choices = function(values) {
                   v <- as.character(values$items)
                   if (length(v) < 2) return(character(0))
                   cb <- utils::combn(v, 2)
                   paste(cb[1, ], cb[2, ], sep = " \u2013 ")
                 }, placeholder = L("Parejas de \u00edtems\u2026", "Pairs of items\u2026"))),
      opt_section("custom", label = L("Resultados", "Results"),
        opt_group(L("Adecuaci\u00f3n de los datos", "Data adequacy"),
          opt_checkbox("kmo", L("KMO global", "Overall KMO"), TRUE),
          opt_checkbox("kmo_items", L("KMO de cada \u00edtem", "KMO of each item"), FALSE),
          opt_checkbox("bartlett", L("Prueba de esfericidad de Bartlett", "Bartlett's test of sphericity"), TRUE)),
        opt_group(L("Ajuste", "Fit"),
          opt_checkbox("fit", L("\u00cdndices de ajuste (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)", "Fit indices (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)"), TRUE),
          opt_checkbox("chisq_bartlett", L("Correcci\u00f3n de Bartlett del \u03c7\u00b2 (AFE con ML)", "Bartlett's correction of \u03c7\u00b2 (EFA with ML)"), TRUE,
                       help = L(paste("Ajusta el \u03c7\u00b2 al tama\u00f1o de la muestra, al n\u00famero de \u00edtems y al de factores: sin ella, el modelo se rechaza",
                                      "m\u00e1s de lo debido con muestras peque\u00f1as. Tambi\u00e9n se aplica a CFI, TLI y RMSEA."),
                                paste("Adjusts \u03c7\u00b2 for the sample size and the numbers of items and factors: without it, the model is rejected",
                                      "too often in small samples. It also applies to CFI, TLI and RMSEA.")),
                       show_if = function(v) v$model %in% c("efa", "ecfa") && v$estimator %in% c("auto", "ML") && !length(v$error_cors) && isTRUE(v$fit)),
          opt_choice("fit_version", L("CFI, TLI y RMSEA con estimadores robustos", "CFI, TLI and RMSEA with robust estimators"),
                     list(robust = L("Robustos", "Robust"), scaled = L("Escalados", "Scaled")),
                     help = L(paste("Robustos: estiman el \u00edndice de la poblaci\u00f3n (Brosseau-Liard y Savalei, 2014; Savalei, 2021).",
                                    "Escalados: con el \u03c7\u00b2 corregido; con \u00edtems ordinales suelen parecer mejores de lo que son."),
                              paste("Robust: they estimate the population index (Brosseau-Liard & Savalei, 2014; Savalei, 2021).",
                                    "Scaled: from the corrected \u03c7\u00b2; with ordinal items they tend to look better than they are.")),
                     show_if = function(v) v$model != "reg" && isTRUE(v$fit) && !v$estimator %in% c("ML", "ULS", "WLS")),
          opt_checkbox("usrmr", L("SRMR insesgado (con IC)", "Unbiased SRMR (with CI)"), TRUE, show_if = function(v) v$model != "reg"),
          opt_checkbox("fit_trad", L("\u00cdndices tradicionales (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)", "Traditional indices (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)"), FALSE,
                       show_if = function(v) v$model != "reg"),
          opt_checkbox("fit_info", L("AIC y BIC", "AIC and BIC"), FALSE),
          opt_checkbox("residuals", L("Correlaciones residuales", "Residual correlations"), FALSE),
          opt_number("resid_cut", L("Resaltar las correlaciones residuales mayores que", "Highlight residual correlations larger than"), .10,
                     min = 0, max = 1, step = .01, help = L("En valor absoluto (Kline, 2016: .10).", "In absolute value (Kline, 2016: .10)."),
                     show_if = function(v) isTRUE(v$residuals)),
          opt_checkbox("mod_indices", L("\u00cdndices de modificaci\u00f3n", "Modification indices"), FALSE,
                       show_if = function(v) v$model != "reg"),
          opt_number("mi_min", L("Mostrar los \u00edndices de modificaci\u00f3n mayores o iguales que", "Show modification indices greater than or equal to"), 10.83,
                     min = 0, step = .01, help = L("10.83: \u03c7\u00b2 con 1 *gl* para *p* = .001.", "10.83: \u03c7\u00b2 with 1 *df* for *p* = .001."),
                     show_if = function(v) v$model != "reg" && isTRUE(v$mod_indices))),
        opt_group(L("Soluci\u00f3n", "Solution"),
          opt_checkbox("reg_table", L("Resumen de la trayectoria", "Path summary"), TRUE, show_if = model_in("reg")),
          opt_checkbox("ecfa_table", L("Primer paso (AFE) con las cargas retenidas", "First step (EFA) with the retained loadings"), TRUE,
                       show_if = model_in("ecfa")),
          opt_checkbox("load_extra", L("Informaci\u00f3n adicional de las cargas (significaci\u00f3n, *B*, *ET*, *z*, *p*)",
                                       "Additional loading information (significance, *B*, *SE*, *z*, *p*)"), FALSE,
                       show_if = function(v) v$model != "reg"),
          opt_checkbox("variance", L("Varianza explicada", "Explained variance"), TRUE, show_if = model_in("efa")),
          opt_checkbox("color", L("Colorear las cargas", "Color the loadings"), TRUE),
          opt_checkbox("unstd", L("Soluci\u00f3n sin estandarizar", "Unstandardized solution"), FALSE, show_if = function(v) v$model != "reg"),
          opt_checkbox("factor_cor", L("Correlaciones entre factores", "Factor correlations"), TRUE),
          opt_checkbox("simplicity", L("\u00cdndice de simplicidad de Bentler", "Bentler's simplicity index"), FALSE,
                       show_if = model_in("efa", "reg")))),
      opt_section("custom", label = L("Invarianza de medida", "Measurement invariance"), show_if = model_in("cfa"),
        opt_choice("inv_type", L("Invarianza", "Invariance"),
                   list(none = L("No", "No"), groups = L("Entre grupos", "Across groups"),
                        long = L("Longitudinal (los mismos \u00edtems en varias ocasiones)", "Longitudinal (the same items on several occasions)")),
                   help = L(paste("Entre grupos: elige la variable de grupos en Variables (aparece al marcar esta opci\u00f3n).",
                                  "Longitudinal: define abajo las ocasiones; el modelo, con los \u00edtems de la primera."),
                            paste("Across groups: choose the grouping variable in Variables (it appears when this option is selected).",
                                  "Longitudinal: define the occasions below; the model, with the items of the first one."))),
        opt_subscales("occasions", L("Ocasiones y sus \u00edtems", "Occasions and their items"), of = "items",
                      add_label = L("A\u00f1adir ocasi\u00f3n", "Add occasion"),
                      help = L(paste("Una fila por ocasi\u00f3n, con sus \u00edtems en el mismo orden (el primero de cada ocasi\u00f3n es el mismo \u00edtem, etc.).",
                                     "El modelo (factores y sus \u00edtems) se define con los \u00edtems de la primera ocasi\u00f3n."),
                               paste("One row per occasion, with its items in the same order (the first of each occasion is the same item, etc.).",
                                     "The model (factors and their items) is defined with the items of the first occasion.")),
                      show_if = function(v) identical(v$inv_type, "long")),
        opt_checkbox("inv_long_cor", L("Correlacionar los errores del mismo \u00edtem entre ocasiones", "Correlate the errors of the same item across occasions"), TRUE,
                     show_if = function(v) identical(v$inv_type, "long")),
        opt_group(L("Pasos (cada uno a\u00f1ade igualdades al anterior)", "Steps (each adds equalities to the previous one)"),
                  show_if = function(v) !identical(v$inv_type, "none"),
          opt_checkbox("inv_metric", L("M\u00e9trica (cargas)", "Metric (loadings)"), TRUE),
          opt_checkbox("inv_scalar", L("Escalar (intersecciones o umbrales)", "Scalar (intercepts or thresholds)"), TRUE),
          opt_checkbox("inv_strict", L("Estricta (varianzas residuales)", "Strict (residual variances)"), FALSE)),
        opt_choice("inv_criteria", L("Criterios", "Criteria"),
                   list(chen = L("Chen (2007): \u0394CFI, \u0394RMSEA y \u0394SRMR", "Chen (2007): \u0394CFI, \u0394RMSEA and \u0394SRMR"),
                        cheung = L("Cheung y Rensvold (2002): \u0394CFI", "Cheung and Rensvold (2002): \u0394CFI")),
                   show_if = function(v) !identical(v$inv_type, "none")),
        opt_pick("inv_free", L("Liberar par\u00e1metros (invarianza parcial)", "Free parameters (partial invariance)"), of = "items",
                 choices = function(values) inv_free_choices(as.character(values$items)),
                 placeholder = L("Cargas, intersecciones o residuos\u2026", "Loadings, intercepts or residuals\u2026"),
                 help = L("\u03bb: carga; \u03bd/\u03c4: intersecci\u00f3n (o umbrales, con \u00edtems ordinales); \u03b8: varianza residual. Se liberan en todos los grupos u ocasiones.",
                          "\u03bb: loading; \u03bd/\u03c4: intercept (or thresholds, with ordinal items); \u03b8: residual variance. They are freed in all groups or occasions."),
                 show_if = function(v) !identical(v$inv_type, "none")),
        opt_group(L("Resultados de la invarianza", "Invariance results"), show_if = function(v) !identical(v$inv_type, "none"),
          opt_checkbox("inv_score", L("Par\u00e1metros que m\u00e1s mejoran el ajuste al liberarlos", "Parameters whose release most improves fit"), FALSE),
          opt_checkbox("inv_means", L("Medias y varianzas latentes", "Latent means and variances"), TRUE),
          opt_checkbox("inv_dmacs", L("dMACS (tama\u00f1o del efecto de la no invarianza)", "dMACS (effect size of non-invariance)"), FALSE,
                       show_if = function(v) identical(v$inv_type, "groups")),
          opt_checkbox("inv_by_group", L("Cargas en cada grupo u ocasi\u00f3n", "Loadings in each group or occasion"), FALSE))),
      opt_section("custom", label = L("Fiabilidad y puntuaciones", "Reliability and scores"),
        opt_group(L("Bifactor y segundo orden", "Bifactor and second order"),
                  show_if = function(v) v$model %in% c("efa", "cfa") && !identical(v$structure, "corr"),
          opt_checkbox("bf_indices", L("\u00cdndices bifactor (\u03c9h, \u03c9s, ECV, PUC, *H*, FDI\u00b2)", "Bifactor indices (\u03c9h, \u03c9s, ECV, PUC, *H*, FDI\u00b2)"), TRUE),
          opt_checkbox("bf_iecv", L("I-ECV de cada \u00edtem", "I-ECV of each item"), FALSE),
          opt_checkbox("bf_arpb", L("Sesgo de las cargas con un modelo unidimensional (ARPB)", "Loading bias with a unidimensional model (ARPB)"), FALSE),
          opt_checkbox("bf_compare", L("Comparar con las otras estructuras", "Compare with the other structures"), FALSE,
                       show_if = model_in("cfa"))),
        opt_checkbox("rel_alpha", L("\u03b1 de Cronbach", "Cronbach's \u03b1"), TRUE),
        opt_checkbox("rel_omega", L("\u03c9 de McDonald", "McDonald's \u03c9"), TRUE),
        opt_checkbox("rel_h", L("*H* de Hancock y Mueller", "Hancock and Mueller's *H*"), TRUE),
        opt_checkbox("rel_fdi", L("FDI\u00b2 (ORION)", "FDI\u00b2 (ORION)"), TRUE),
        opt_checkbox("rel_sr", L("SR (sensitivity ratio)", "SR (sensitivity ratio)"), FALSE),
        opt_checkbox("rel_eptd", L("EPTD (% esperado de diferencias verdaderas)", "EPTD (expected % of true differences)"), FALSE),
        opt_checkbox("haberman", L("Valor a\u00f1adido de las subpuntuaciones (Haberman)", "Added value of subscores (Haberman)"), FALSE,
                     show_if = model_in("cfa", "reg", "ecfa"))),
      opt_section("advanced",
        opt_number("jb_starts", L("Arranques aleatorios del bi-cuartim\u00edn", "Random starts of bi-quartimin"), 30, min = 1, max = 500, step = 1,
                   show_if = function(v) is_bifactor_efa(v) && identical(v$bifactor_method, "jb")),
        opt_group(L("AFR (regularizado)", "RFA (regularized)"), show_if = model_in("reg"),
          opt_choice("reg_penalty", L("Penalizaci\u00f3n", "Penalty"), list(lasso = L("Lazo", "Lasso"), mcp = "MCP"),
                     help = L("MCP penaliza menos las cargas grandes, por lo que las sesga menos hacia 0.",
                              "MCP penalizes large loadings less, so it biases them less towards 0.")),
          opt_number("reg_gamma", L("\u03b3 de MCP", "MCP \u03b3"), 3, min = 1.01, max = 100, step = .1,
                     show_if = function(v) v$reg_penalty == "mcp"),
          opt_choice("reg_mlr", L("Correcci\u00f3n robusta con MLR", "Robust correction with MLR"),
                     list(yb = L("Yuan-Bentler (como MLR en lavaan y Mplus)", "Yuan-Bentler (as MLR in lavaan and Mplus)"),
                          sb = L("Satorra-Bentler (como MLM en lavaan)", "Satorra-Bentler (as MLM in lavaan)")),
                     help = L("Con datos completos, las dos son asint\u00f3ticamente equivalentes.", "With complete data, both are asymptotically equivalent."),
                     show_if = function(v) identical(v$estimator, "MLR")),
          opt_number("reg_n_lambda", L("N\u00famero de valores de \u03bb", "Number of \u03bb values"), 50, min = 10, max = 200, step = 1),
          opt_choice("reg_min", L("Con la menor penalizaci\u00f3n (posici\u00f3n 0)", "With the smallest penalty (position 0)"),
                     list(target = L("Rotaci\u00f3n target (AFE)", "Target rotation (EFA)"),
                          regularized = L("Cargas regularizadas (con ceros)", "Regularized loadings (with zeros)")),
                     help = L(paste("Las dos tienen el ajuste del AFE. Target: el AFE rotado hacia el modelo (cargas cruzadas con objetivo 0), sin ceros forzados.",
                                    "Regularizadas: la penalizaci\u00f3n elige la rotaci\u00f3n y deja en 0 hasta k(k \u2212 1) cargas cruzadas."),
                              paste("Both have the EFA fit. Target: the EFA rotated towards the model (cross-loadings with target 0), without forced zeros.",
                                    "Regularized: the penalty chooses the rotation and sets up to k(k \u2212 1) cross-loadings to 0."))),
          opt_checkbox("reg_smooth", L("Transici\u00f3n suave hacia la target (experimental)", "Smooth transition towards the target (experimental)"), FALSE,
                       help = L("Red el\u00e1stica: del lazo (cerca del AFC) a una penalizaci\u00f3n cuadr\u00e1tica (cerca del AFE), cuyo criterio de rotaci\u00f3n es el de la target.",
                                "Elastic net: from the lasso (near CFA) to a quadratic penalty (near EFA), whose rotation criterion is that of the target."),
                       show_if = function(v) v$reg_penalty == "lasso"),
          opt_number("reg_ratio", L("\u03bb m\u00ednimo (proporci\u00f3n del m\u00e1ximo)", "Minimum \u03bb (proportion of the maximum)"), .01,
                     min = .0001, max = .5, step = .001,
                     help = L("El \u03bb m\u00e1ximo es el menor que deja todas las cargas cruzadas en 0 (el AFC). Los valores se reparten en escala logar\u00edtmica.",
                              "The maximum \u03bb is the smallest that sets all cross-loadings to 0 (CFA). The values are spaced on a log scale."))),
        opt_group(L("AFEC", "ECFA"), show_if = model_in("ecfa"),
          opt_choice("ecfa_rule", L("Cargas relevantes", "Relevant loadings"),
                     list(r2 = L("Por su aporte a la *R*\u00b2 del \u00edtem", "By their contribution to the item's *R*\u00b2"),
                          sig = L("Significativas (\u03b1 nominal)", "Significant (nominal \u03b1)"),
                          bonf = L("Significativas (Bonferroni)", "Significant (Bonferroni)"))),
          opt_checkbox("ecfa_bic", L("Elegir \u03c6 por BIC", "Choose \u03c6 by BIC"), TRUE,
                       show_if = function(v) v$ecfa_rule == "r2"),
          opt_number("ecfa_phi", L("\u03c6 (proporci\u00f3n m\u00ednima de la comunalidad)", "\u03c6 (minimum proportion of the communality)"), .90,
                     min = .01, max = 1, step = .01,
                     help = L("Para cada \u00edtem se eligen los factores m\u00e1s sencillos que explican al menos esa proporci\u00f3n de su comunalidad (PVAF).",
                              "For each item, the simplest set of factors that explains at least that proportion of its communality (PVAF) is chosen."),
                     show_if = function(v) v$ecfa_rule == "r2" && !isTRUE(v$ecfa_bic)),
          opt_number("ecfa_alpha", L("Nivel de significaci\u00f3n (\u03b1)", "Significance level (\u03b1)"), .05, min = .0001, max = .5, step = .01,
                     show_if = function(v) v$ecfa_rule %in% c("sig", "bonf")),
          opt_checkbox("ecfa_split", L("Dividir la muestra al azar (AFE en una parte, AFC en la otra)", "Split the sample at random (EFA in one part, CFA in the other)"), FALSE,
                       help = L("Se repite en muchas r\u00e9plicas: en cada una, el AFE y la elecci\u00f3n de las cargas se hacen en una parte de la muestra y el AFC, en la otra. Muestra la estabilidad de las cargas y un ajuste del AFC que no es optimista.",
                                "Repeated over many replications: in each, the EFA and the choice of loadings use one part of the sample and the CFA the other. It shows how stable the loadings are and a CFA fit that is not optimistic.")),
          opt_number("ecfa_reps", L("R\u00e9plicas", "Replications"), 100, min = 1, max = 5000, step = 1,
                     show_if = function(v) isTRUE(v$ecfa_split)),
          opt_number("ecfa_split_prop", L("Proporci\u00f3n de la muestra para el AFE", "Proportion of the sample for the EFA"), .5, min = .2, max = .8, step = .05,
                     show_if = function(v) isTRUE(v$ecfa_split)),
          opt_number("ecfa_seed", L("Semilla", "Seed"), 1234, min = 1, max = 1e9, step = 1,
                     show_if = function(v) isTRUE(v$ecfa_split)))),
      opt_section("plots",
        opt_checkbox("plot_path", L("Trayectoria de las cargas cruzadas", "Cross-loading path"), FALSE, show_if = model_in("reg")),
        opt_checkbox("plot_ecfa_split", L("Cargas en las r\u00e9plicas (AFEC con divisi\u00f3n de la muestra)", "Loadings across replications (ECFA with sample splitting)"), TRUE,
                     show_if = function(v) v$model == "ecfa" && isTRUE(v$ecfa_split)),
        opt_checkbox("ecfa_split_points", L("Mostrar cada r\u00e9plica", "Show each replication"), TRUE,
                     show_if = function(v) v$model == "ecfa" && isTRUE(v$ecfa_split) && isTRUE(v$plot_ecfa_split))),
      opt_section("save",
        opt_checkbox("save_scores", L("Puntuaciones factoriales", "Factor scores"), FALSE),
        opt_choice("score_method", L("M\u00e9todo de las puntuaciones factoriales", "Factor score method"),
                   list(regression = L("Regresi\u00f3n", "Regression"), bartlett = "Bartlett"),
                   show_if = function(v) isTRUE(v$save_scores)))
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
    varimax = list(rotation = "varimax", orthogonal = TRUE),
    quartimax = list(rotation = "quartimax", orthogonal = TRUE), geomin_orth = list(rotation = "geomin", orthogonal = TRUE),
    target_orth = list(rotation = "pst", orthogonal = TRUE), none = list(rotation = "none", orthogonal = TRUE))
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
    # Target parcialmente especificada: los NA son libres. Se pasa también la
    # máscara (1 = especificado), que lavaan < 0.6-18 exige.
    if (!is.null(target)) {
      ra$target.mask <- 1 * !is.na(target)
      ra$target <- ifelse(is.na(target), 0, target)
    }
    args$rotation.args <- ra
  }
  warns <- character(0)
  fit <- withCallingHandlers(lav_call("cfa", args), warning = function(w) {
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
  sgn[is.na(sgn)] <- 1
  Ls <- sweep(Ls, 2, sgn, "*"); Lu <- sweep(Lu, 2, sgn, "*")
  Phi <- Phi * outer(sgn, sgn)
  Phi_u <- unclass(est$psi) * outer(sgn, sgn); Theta_u <- unclass(est$theta)
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)
  list(L = Ls, Lu = Lu, Phi = Phi, Theta = Theta, Phi_u = Phi_u, Theta_u = Theta_u, sign = sgn, ov = ov, items = item_names[match(ov, names(item_names))],
       factors = factor_names, pe = pe, n = lavaan::lavInspect(fit, "nobs"),
       # Sin convergencia, lavaan no da los índices de ajuste: la tabla los deja en blanco.
       fm = tryCatch(lavaan::fitMeasures(fit), error = function(e) c(npar = NA_real_)),
       S = unclass(lavaan::lavInspect(fit, "sampstat")$cov), implied = unclass(lavaan::lavInspect(fit, "implied")$cov),
       converged = lavaan::lavInspect(fit, "converged"), case_idx = lavaan::lavInspect(fit, "case.idx"))
}

# Ejecución -----------------------------------------------------------------------------------

run_factor <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) format_number(x, d, lang, leading_zero = lead)
  model <- options$model
  items <- options$items
  if (length(items) < 3) return(results(error_message(T("Elige al menos tres \u00edtems.", "Choose at least three items."))))
  ds <- ctx$dataset
  ordinal <- items[vapply(items, function(v) is.factor(data[[v]]), TRUE)]
  notes_pre <- character(0)
  if (model == "reg") {
    # Regularizado: ML, ULS o DWLS (WLS completo no); con M o MV, el
    # estadístico y los índices corregidos de la solución elegida.
    estimator <- fa_estimator(options$estimator, length(ordinal) > 0)
    categorical <- length(ordinal) == length(items)
    if (length(ordinal) && !categorical)
      notes_pre <- c(notes_pre, T("Con \u00edtems ordinales y cuantitativos a la vez, se usan correlaciones de Pearson.",
                                  "With both ordinal and quantitative items, Pearson correlations are used."))
  } else {
    estimator <- fa_estimator(options$estimator, length(ordinal) > 0)
    categorical <- estimator %in% c("ULS", "ULSM", "ULSMV", "WLS", "WLSM", "WLSMV") && length(ordinal) > 0
    if (length(ordinal) && !categorical)
      notes_pre <- c(notes_pre, T("Con este estimador, los \u00edtems ordinales se tratan como cuantitativos.",
                                  "With this estimator, ordinal items are treated as quantitative."))
  }
  X <- as.data.frame(item_matrix(data, items, ds))
  alias <- paste0("v", seq_along(items)); names(alias) <- items
  names(X) <- alias
  if (model == "reg" || options$missing == "listwise" || categorical || !estimator %in% c("ML", "MLR")) {
    if (model != "reg" && options$missing == "fiml" && !(estimator %in% c("ML", "MLR") && !categorical))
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
  constant <- items[vapply(Xf, function(x) length(unique(stats::na.omit(x))) < 2, TRUE)]
  if (length(constant)) return(results(error_message(T(
    paste0("Alg\u00fan \u00edtem no var\u00eda (todos los casos tienen la misma respuesta): ", paste(constant, collapse = ", "), "."),
    paste0("Some item does not vary (all cases give the same answer): ", paste(constant, collapse = ", "), ".")))))
  ordered <- if (categorical) alias[ordinal] else character(0)

  # Correlaciones entre errores.
  ep <- strsplit(options$error_cors, " \u2013 ", fixed = TRUE)
  errors <- if (length(ep)) do.call(rbind, lapply(ep, function(x) match(x, items))) else matrix(integer(0), 0, 2)
  errors <- errors[stats::complete.cases(errors), , drop = FALSE]

  inames <- stats::setNames(items, alias)
  structure <- if (model %in% c("efa", "cfa")) options$structure %||% "corr" else "corr"
  inv_on <- model == "cfa" && !identical(options$inv_type %||% "none", "none")
  bif <- NULL                   # solución bifactor (o de Schmid-Leiman) para los índices
  lat_alias <- NULL             # alias de los factores de la matriz de cargas (F1, G1...)
  lat_extra <- character(0)     # nombres de los factores de segundo orden (por alias H1...)
  sl_info <- NULL               # SLiD: iteraciones y convergencia
  model_items <- items          # ítems del modelo (con la invarianza longitudinal, los de la primera ocasión)
  if (inv_on && identical(options$inv_type, "long") && length(options$occasions))
    model_items <- items[items %in% options$occasions[[1]]$items]
  out <- list(); report <- character(0)
  pre_out <- list()             # tablas propias del ECFA o del regularizado, antes del ajuste
  fit <- NULL; fa_warnings <- character(0); reg_robust <- FALSE
  use_syntax <- FALSE
  groups <- NULL
  fit_rows <- list()            # filas de la tabla de ajuste: list(label, fm)
  extra_notes <- character(0)
  split_res <- NULL; split_info <- NULL
  rot_txt <- NULL
  rot_label <- function() paste0(T("Rotaci\u00f3n: ", "Rotation: "),
    localize(list(es = c(oblimin = "oblimin (cuartim\u00edn)", geomin = "geom\u00edn", promax = "promax",
                         target = "target parcialmente especificada", varimax = "varimax", quartimax = "cuartimax",
                         geomin_orth = "geom\u00edn ortogonal", target_orth = "target ortogonal", none = "sin rotar")[[options$rotation]],
                  en = c(oblimin = "oblimin (quartimin)", geomin = "geomin", promax = "promax",
                         target = "partially specified target", varimax = "varimax", quartimax = "quartimax",
                         geomin_orth = "orthogonal geomin", target_orth = "orthogonal target", none = "unrotated")[[options$rotation]]), lang), ".")
  lav_error <- function(e) {
    # WLSM/WLSMV con variables tratadas como continuas: lavaan da un error interno poco claro.
    if (options$estimator %in% c("WLSM", "WLSMV") && !length(ordinal) && grepl("lav_step|lav_options", conditionMessage(e)))
      return(results(error_message(T(
        "Los estimadores WLSM y WLSMV requieren tratar los \u00edtems como ordinales. Cambia el tipo de los \u00edtems a ordinal o elige otro estimador (p. ej., ML o MLR).",
        "The WLSM and WLSMV estimators require treating the items as ordinal. Change the type of the items to ordinal or choose another estimator (e.g., ML or MLR)."))))
    results(error_message(paste(T("lavaan no pudo estimar el modelo:", "lavaan could not fit the model:"), conditionMessage(e))))
  }

  # Primer paso del AFE (también para el ECFA).
  efa_setup <- function() {
    k <- options$n_factors
    rot <- fa_rotation(options$rotation)
    target <- NULL; fnames <- NULL
    if (options$rotation %in% c("target", "target_orth")) {
      if (!length(options$factors))
        return(list(error = T("Para la rotaci\u00f3n target, define los factores y sus \u00edtems.",
                              "For target rotation, define the factors and their items.")))
      subs <- options$factors
      k <- length(subs)
      target <- matrix(0, length(items), k)
      for (f in seq_len(k)) target[match(subs[[f]]$items, items), f] <- NA_real_
      unassigned <- which(rowSums(is.na(target)) == 0)
      target[unassigned, ] <- NA_real_
      fnames <- vapply(subs, `[[`, "", "name")
      fnames[!nzchar(fnames)] <- paste0("Factor ", which(!nzchar(fnames)))
    }
    if (efa_df(length(items), k) < 0)
      return(list(error = T("Demasiados factores para el n\u00famero de \u00edtems.", "Too many factors for the number of items.")))
    if (is.null(fnames)) fnames <- paste0("Factor ", seq_len(k))
    list(k = k, rot = rot, target = target, factor_names = fnames,
         syntax = paste(fa_syntax("efa", alias, k, NULL, errors), collapse = "\n"))
  }
  # Corrección de Bartlett del χ² del AFE con ML y datos completos.
  use_bart <- isTRUE(options$chisq_bartlett) && model %in% c("efa", "ecfa") && estimator == "ML" && miss != "fiml" && !length(errors)
  bart <- function(fm, k) if (use_bart) bartlett_fit(fm, length(items), k) else fm
  fit_lavaan <- function(syntax, rot = NULL, target = NULL)
    cached("lavaan", list(syntax, Xf, estimator, ordered, miss, rot, target), fa_fit(syntax, Xf, estimator, ordered, miss, rot, target))

  if (model == "efa" && structure == "bifactor") {
    # AFE bifactor: un general y k específicos, ortogonales.
    k <- options$n_factors
    method <- options$bifactor_method %||% "slid"
    if (efa_df(length(items), k + 1) < 0)
      return(results(error_message(T("Demasiados factores para el n\u00famero de \u00edtems.", "Too many factors for the number of items."))))
    if (method != "jb" && k < 3)
      return(results(error_message(T("SLiD y Schmid-Leiman necesitan al menos tres factores espec\u00edficos (con menos, usa el bi-cuartim\u00edn).",
                                     "SLiD and Schmid-Leiman need at least three specific factors (with fewer, use bi-quartimin)."))))
    factor_names <- c(T("General", "General"), paste0(T("Espec\u00edfico ", "Specific "), seq_len(k)))
    gamma <- NULL
    if (method != "jb") {
      rot1 <- options$rotation
      if (!rot1 %in% c("oblimin", "geomin", "promax")) {
        rot1 <- "oblimin"
        notes_pre <- c(notes_pre, T("La soluci\u00f3n de primer orden se rota con oblimin (Schmid-Leiman necesita una rotaci\u00f3n oblicua).",
                                    "The first-order solution is rotated with oblimin (Schmid-Leiman needs an oblique rotation)."))
      }
      f1 <- tryCatch(fit_lavaan(paste(fa_syntax("efa", alias, k, NULL, errors), collapse = "\n"), fa_rotation(rot1)), error = function(e) e)
      if (inherits(f1, "error")) return(lav_error(f1))
      x1 <- fa_extract(f1$fit, inames, paste0("F", seq_len(k)))
      sl <- tryCatch(schmid_leiman(x1$L, x1$Phi), error = function(e) e)
      if (inherits(sl, "error")) return(results(error_message(paste(T("No se pudo calcular Schmid-Leiman:", "Schmid-Leiman could not be computed:"), conditionMessage(sl)))))
      gamma <- sl$gamma
      rot1_txt <- c(oblimin = "oblimin", geomin = T("geom\u00edn", "geomin"), promax = "promax")[[rot1]]
    }
    if (method == "sl") {
      fit <- f1$fit; fa_warnings <- f1$warnings
      fx <- x1
      Lb <- orient_bifactor(sl$loadings)
      rot_txt <- T(sprintf("Bifactor por la ortogonalizaci\u00f3n de Schmid-Leiman (1957) de la soluci\u00f3n de primer orden (rotaci\u00f3n %s).", rot1_txt),
                   sprintf("Bifactor by the Schmid-Leiman (1957) orthogonalization of the first-order solution (%s rotation).", rot1_txt))
      fit_rows[[1]] <- list(label = T("AFE de primer orden", "First-order EFA"), fm = bart(fx$fm, k))
    } else {
      f0 <- tryCatch(fit_lavaan(paste(fa_syntax("efa", alias, k + 1, NULL, errors), collapse = "\n"), fa_rotation("none")), error = function(e) e)
      if (inherits(f0, "error")) return(lav_error(f0))
      fit <- f0$fit; fa_warnings <- f0$warnings
      fx <- fa_extract(fit, inames, factor_names)
      A0 <- unclass(lavaan::lavInspect(fit, "std")$lambda)
      if (method == "jb") {
        Lb <- bifactor_jb(A0, starts = options$jb_starts)$loadings
        rot_txt <- T(sprintf("Rotaci\u00f3n bi-cuartim\u00edn ortogonal de Jennrich y Bentler (2011), con %d arranques aleatorios.", options$jb_starts),
                     sprintf("Jennrich and Bentler's (2011) orthogonal bi-quartimin rotation, with %d random starts.", options$jb_starts))
      } else {
        sl_info <- slid(A0, sl$loadings)
        Lb <- sl_info$loadings
        rot_txt <- T(sprintf(paste("Bifactor por SLiD (Garc\u00eda-Garz\u00f3n et al., 2019): rotaci\u00f3n target ortogonal iterativa a partir de",
                                   "Schmid-Leiman (primer orden con rotaci\u00f3n %s); %d iteraciones%s."), rot1_txt, sl_info$iterations,
                             if (sl_info$converged) "" else ", sin que la matriz objetivo se estabilizara"),
                     sprintf(paste("Bifactor by SLiD (Garc\u00eda-Garz\u00f3n et al., 2019): iterative orthogonal target rotation starting from",
                                   "Schmid-Leiman (first order with %s rotation); %d iterations%s."), rot1_txt, sl_info$iterations,
                             if (sl_info$converged) "" else ", without the target matrix stabilizing"))
      }
      fit_rows[[1]] <- list(label = T(sprintf("AFE con %d factores", k + 1), sprintf("EFA with %d factors", k + 1)), fm = bart(fx$fm, k + 1))
    }
    Lb <- unname(Lb)
    fx$L <- fx$Lu <- Lb; fx$Phi <- fx$Phi_u <- diag(k + 1); fx$sign <- rep(1, k + 1); fx$pe <- NULL
    colnames(fx$L) <- colnames(fx$Lu) <- factor_names
    bif <- list(gen = 1, spec = 1 + seq_len(k), gamma = gamma)
  } else if (model %in% c("efa", "ecfa")) {
    es <- efa_setup()
    if (!is.null(es$error)) return(results(error_message(es$error)))
    ff <- tryCatch(fit_lavaan(es$syntax, es$rot, es$target), error = function(e) e)
    if (inherits(ff, "error")) return(lav_error(ff))
    k <- es$k
    factor_names <- es$factor_names
    if (k > 1) rot_txt <- rot_label()
    if (model == "efa") {
      fit <- ff$fit; fa_warnings <- ff$warnings
      fx <- fa_extract(fit, inames, factor_names)
      colnames(fx$L) <- colnames(fx$Lu) <- factor_names
      fit_rows[[1]] <- list(label = T("AFE", "EFA"), fm = bart(fx$fm, k))
      if (structure == "higher") {
        if (k < 3) return(results(error_message(T("El segundo orden necesita al menos tres factores de primer orden.",
                                                   "Second order needs at least three first-order factors."))))
        if (isTRUE(es$rot$orthogonal)) return(results(error_message(T("El segundo orden necesita una rotaci\u00f3n oblicua de los factores de primer orden.",
                                                                       "Second order needs an oblique rotation of the first-order factors."))))
        dimnames(fx$Phi) <- list(factor_names, factor_names)
        sl <- tryCatch(schmid_leiman(fx$L, fx$Phi), error = function(e) e)
        if (inherits(sl, "error")) return(results(error_message(paste(T("No se pudo calcular Schmid-Leiman:", "Schmid-Leiman could not be computed:"), conditionMessage(sl)))))
        hname <- T("Segundo orden", "Second order")
        Gam <- matrix(sl$gamma, k, 1, dimnames = list(factor_names, hname))
        hb <- higher_to_bifactor(fx$L, Gam)
        bif <- list(L = hb$loadings, gen = hb$gen, spec = hb$spec, Phi = hb$Phi, gamma = Gam, Phi2 = diag(1), higher = TRUE,
                    spec_items = NULL, gen_items = NULL)
      }
    } else {
      # ECFA: cargas relevantes del AFE y AFC con ellas.
      fe <- fa_extract(ff$fit, inames, factor_names)
      Le <- fe$L; colnames(Le) <- factor_names; rownames(Le) <- fe$items
      pe <- fe$pe[fe$pe$op == "=~", ]
      P <- matrix(NA_real_, length(items), k)
      P[cbind(match(pe$rhs, alias), as.integer(sub("^F", "", pe$lhs)))] <- pe$pvalue %||% rep(NA_real_, nrow(pe))
      rule <- options$ecfa_rule
      fit_q <- function(Q) {
        grp <- ecfa_groups(Q, Le)
        if (any(lengths(grp) == 0)) return(NULL)
        syn <- paste(fa_syntax("cfa", alias, k, grp, errors), collapse = "\n")
        r <- tryCatch(fit_lavaan(syn), error = function(e) NULL)
        if (is.null(r) || !isTRUE(lavaan::lavInspect(r$fit, "converged"))) return(NULL)
        fm <- lavaan::fitMeasures(r$fit)
        bic <- if ("bic" %in% names(fm) && !is.na(fm[["bic"]])) unname(fm[["bic"]])
               else unname(fm[["chisq"]] + log(lavaan::lavInspect(r$fit, "nobs")) * fm[["npar"]])
        list(fit = r, groups = grp, bic = bic, df = unname(fm[["df"]]))
      }
      cands <- if (rule == "r2") ecfa_candidates(Le, fe$Phi) else NULL
      models_tab <- NULL
      if (rule == "r2" && isTRUE(options$ecfa_bic)) {
        phis <- seq(.01, .99, by = .01)
        Qs <- lapply(phis, function(ph) ecfa_q_r2(cands, k, ph))
        keyq <- vapply(Qs, function(Q) paste(which(Q), collapse = ","), "")
        uk <- unique(keyq)
        prog <- make_progress(T("AFEC, modelos", "ECFA, models"), T("de", "of"))
        fits <- lapply(seq_along(uk), function(i) { if (!is.null(prog)) prog(i, length(uk)); fit_q(Qs[[match(uk[i], keyq)]]) })
        ok <- !vapply(fits, is.null, TRUE)
        if (!any(ok)) return(results(error_message(T("Ninguno de los modelos del AFEC se pudo estimar.", "None of the ECFA models could be fitted."))))
        bics <- vapply(fits, function(f) if (is.null(f)) NA_real_ else f$bic, 0)
        best <- which.min(bics)
        Q <- Qs[[match(uk[best], keyq)]]
        chosen <- fits[[best]]
        rng <- vapply(uk, function(u) { ph <- phis[keyq == u]; paste0(fnum(min(ph), 2, FALSE), if (max(ph) > min(ph)) paste0("\u2013", fnum(max(ph), 2, FALSE))) }, "")
        models_tab <- data.frame(phi = rng, free = vapply(uk, function(u) sum(Qs[[match(u, keyq)]]), 0),
                                 cross = vapply(uk, function(u) sum(Qs[[match(u, keyq)]]) - length(items), 0),
                                 df = vapply(fits, function(f) if (is.null(f)) NA_real_ else f$df, 0), bic = bics,
                                 chosen = ifelse(seq_along(uk) == best, "\u2713", ""), stringsAsFactors = FALSE)
        phi_used <- phis[keyq == uk[best]]
        extra_notes <- c(extra_notes, T(sprintf("\u03c6 elegido por BIC (%s; modelos de una rejilla de \u03c6 de ,01 a ,99).", rng[best]),
                                        sprintf("\u03c6 chosen by BIC (%s; models from a grid of \u03c6 from .01 to .99).", rng[best])))
      } else {
        Q <- if (rule == "r2") ecfa_q_r2(cands, k, options$ecfa_phi)
             else ecfa_q_sig(Le, P, options$ecfa_alpha, bonferroni = rule == "bonf")
        chosen <- fit_q(Q)
        if (is.null(chosen)) {
          grp <- ecfa_groups(Q, Le)
          if (any(lengths(grp) == 0)) return(results(error_message(T("Con esta regla, alg\u00fan factor se queda sin \u00edtems.",
                                                                       "With this rule, some factor has no items."))))
          r <- tryCatch(fit_lavaan(paste(fa_syntax("cfa", alias, k, grp, errors), collapse = "\n")), error = function(e) e)
          if (inherits(r, "error")) return(lav_error(r))
          chosen <- list(fit = r, groups = grp)
        }
        extra_notes <- c(extra_notes, if (rule == "r2") T(sprintf("\u03c6 = %s.", fnum(options$ecfa_phi, 2, FALSE)), sprintf("\u03c6 = %s.", fnum(options$ecfa_phi, 2, FALSE)))
                                      else T(sprintf("Cargas significativas con \u03b1 = %s%s; cada \u00edtem conserva su carga mayor.", fnum(options$ecfa_alpha, 3, FALSE),
                                                     if (rule == "bonf") paste0(" / ", length(Le), " (Bonferroni)") else ""),
                                             sprintf("Significant loadings with \u03b1 = %s%s; each item keeps its largest loading.", fnum(options$ecfa_alpha, 3, FALSE),
                                                     if (rule == "bonf") paste0(" / ", length(Le), " (Bonferroni)") else "")))
      }
      if (isTRUE(options$ecfa_split)) {
        # AFEC con división de la muestra (R/ecfa.R).
        bic_of <- function(r) {
          fm <- lavaan::fitMeasures(r$fit)
          if ("bic" %in% names(fm) && !is.na(fm[["bic"]])) unname(fm[["bic"]])
          else unname(fm[["chisq"]] + log(lavaan::lavInspect(r$fit, "nobs")) * fm[["npar"]])
        }
        fitq_on <- function(Q, L, idx) {
          grp <- ecfa_groups(Q, L)
          if (any(lengths(grp) == 0)) return(NULL)
          r <- tryCatch(fa_fit(paste(fa_syntax("cfa", alias, k, grp, errors), collapse = "\n"), Xf[idx, , drop = FALSE],
                               estimator, ordered, miss), error = function(e) NULL)
          if (is.null(r) || !isTRUE(lavaan::lavInspect(r$fit, "converged"))) NULL else r
        }
        efa_on <- function(idx) {
          r <- tryCatch(fa_fit(es$syntax, Xf[idx, , drop = FALSE], estimator, ordered, miss, es$rot, es$target), error = function(e) NULL)
          if (is.null(r) || !isTRUE(lavaan::lavInspect(r$fit, "converged"))) return(NULL)
          f <- tryCatch(fa_extract(r$fit, inames, factor_names), error = function(e) NULL)
          if (is.null(f)) return(NULL)
          pe_r <- f$pe[f$pe$op == "=~", ]
          Pr <- matrix(NA_real_, length(items), k)
          Pr[cbind(match(pe_r$rhs, alias), as.integer(sub("^F", "", pe_r$lhs)))] <- pe_r$pvalue
          Lr <- matrix(0, length(items), k); Lr[match(rownames(f$L), alias), ] <- f$L
          list(L = Lr, Phi = unname(f$Phi), P = Pr)
        }
        select_on <- function(L, Phi, P, idx) {
          if (rule == "r2") {
            cd <- ecfa_candidates(L, Phi)
            if (!isTRUE(options$ecfa_bic)) return(ecfa_q_r2(cd, k, options$ecfa_phi))
            Qs <- lapply(seq(.01, .99, by = .01), function(ph) ecfa_q_r2(cd, k, ph))
            keyq <- vapply(Qs, function(Q) paste(which(Q), collapse = ","), "")
            uk <- unique(keyq)
            b <- vapply(uk, function(u) { r <- fitq_on(Qs[[match(u, keyq)]], L, idx); if (is.null(r)) NA_real_ else bic_of(r) }, 0)
            if (all(is.na(b))) return(NULL)
            return(Qs[[match(uk[which.min(b)], keyq)]])
          }
          ecfa_q_sig(L, P, options$ecfa_alpha, bonferroni = rule == "bonf")
        }
        cfa_on <- function(Q, L, idx) {
          r <- fitq_on(Q, L, idx)
          if (is.null(r)) return(NULL)
          f <- tryCatch(fa_extract(r$fit, inames, factor_names), error = function(e) NULL)
          if (is.null(f)) return(NULL)
          Lc <- matrix(0, length(items), k); Lc[match(rownames(f$L), alias), ] <- f$L
          list(L = Lc, fm = f$fm)
        }
        Le_items <- matrix(0, length(items), k); Le_items[match(rownames(fe$L), alias), ] <- fe$L
        split_res <- cached("ecfa_split", list(Xf, estimator, ordered, miss, es$syntax, es$rot, es$target, errors, rule, options$ecfa_bic,
                                               options$ecfa_phi, options$ecfa_alpha, options$ecfa_reps, options$ecfa_split_prop, options$ecfa_seed),
          ecfa_split_run(nrow(Xf), options$ecfa_reps, options$ecfa_split_prop, options$ecfa_seed, Le_items, Q, efa_on, select_on, cfa_on,
                         make_progress(T("AFEC, r\u00e9plicas", "ECFA, replications"), T("de", "of"))))
        split_info <- list(Lefa = Le_items, Q = Q)
      }
      groups <- chosen$groups
      fit <- chosen$fit$fit; fa_warnings <- chosen$fit$warnings
      fx <- fa_extract(fit, inames, factor_names)
      colnames(fx$L) <- colnames(fx$Lu) <- factor_names
      fit_rows <- list(list(label = T("AFE (primer paso)", "EFA (first step)"), fm = bart(fe$fm, k)),
                       list(label = T("AFC (AFEC)", "CFA (ECFA)"), fm = fx$fm))
      extra_notes <- c(extra_notes, T("El AFC se estima con los mismos datos que el AFE, por lo que su ajuste es optimista.",
                                      "The CFA is fitted to the same data as the EFA, so its fit is optimistic."))
      if (isTRUE(options$ecfa_table)) {
        # Matriz del AFE con las cargas retenidas en negrita.
        et <- data.frame(item = fe$items, stringsAsFactors = FALSE)
        ev <- et
        for (j in seq_len(k)) {
          et[[paste0("f", j)]] <- lapply(seq_len(nrow(Le)), function(i) {
            v <- Le[i, j]
            if (Q[i, j]) paste0("**", fnum(v, lead = FALSE), "**") else v
          })
          ev[[paste0("f", j)]] <- Le[, j]
        }
        et$h2 <- ev$h2 <- rowSums((Le %*% fe$Phi) * Le)
        if (rule == "r2") et$pvaf <- ev$pvaf <- vapply(seq_len(nrow(Q)), function(j) cands[[j]]$pvaf[sum(Q[j, ])], 0)
        attr(et, "values") <- ev
        pre_out[[length(pre_out) + 1]] <- result_table(et, c(
          list(res_col("item", T("\u00cdtem", "Item"), "text")),
          lapply(seq_len(k), function(j) res_col(paste0("f", j), factor_names[j], "number_nolead", heat = isTRUE(options$color), markup = TRUE)),
          list(res_col("h2", "*h*\u00b2", "number_nolead")),
          if (rule == "r2") list(res_col("pvaf", "PVAF", "number_nolead"))),
          title = T("AFEC: primer paso (AFE)", "ECFA: first step (EFA)"),
          notes = c(T("Cargas estandarizadas del AFE. En negrita, las cargas retenidas para el AFC.",
                      "Standardized EFA loadings. In bold, the loadings retained for the CFA."), rot_txt,
                    if (rule == "r2") T("Cargas retenidas: el conjunto de factores m\u00e1s sencillo cuyo PVAF (proporci\u00f3n de la comunalidad explicada) alcanza \u03c6.",
                                        "Retained loadings: the simplest set of factors whose PVAF (proportion of the communality explained) reaches \u03c6."),
                    extra_notes[1]))
        if (!is.null(models_tab)) {
          attr(models_tab, "values") <- models_tab
          pre_out[[length(pre_out) + 1]] <- result_table(models_tab, list(
            res_col("phi", "\u03c6", "text"), res_col("free", T("Cargas", "Loadings"), "integer"),
            res_col("cross", T("Cargas cruzadas", "Cross-loadings"), "integer"), res_col("df", T("*gl*", "*df*"), "integer"),
            res_col("bic", "BIC", "number"), res_col("chosen", T("Elegido", "Chosen"), "text")),
            title = T("AFEC: modelos evaluados", "ECFA: models evaluated"),
            notes = if (!categorical && estimator %in% c("ML", "MLR")) NULL
                    else T("Sin verosimilitud con este estimador: BIC = \u03c7\u00b2 + *q* ln *N* (comparable entre los modelos).",
                           "No likelihood with this estimator: BIC = \u03c7\u00b2 + *q* ln *N* (comparable across models)."))
        }
      }
    }
  } else if (model == "cfa") {
    use_syntax <- nzchar(trimws(options$syntax))
    if (use_syntax) {
      syntax <- options$syntax
      lat <- tryCatch(safe_lavaanify(syntax), error = function(e) NULL)
      if (is.null(lat)) return(results(error_message(T("La sintaxis de lavaan no es v\u00e1lida.", "The lavaan syntax is not valid."))))
      used <- unique(lat$rhs[lat$op == "=~"])
      missing_vars <- setdiff(used, c(items, unique(lat$lhs[lat$op == "=~"])))
      if (length(missing_vars)) return(results(error_message(T(
        paste0("La sintaxis usa variables que no est\u00e1n entre los \u00edtems: ", paste(missing_vars, collapse = ", "), "."),
        paste0("The syntax uses variables that are not among the items: ", paste(missing_vars, collapse = ", "), ".")))))
      names(Xf) <- items
      alias <- stats::setNames(items, items)
      inames <- stats::setNames(items, items)
      if (length(ordered)) ordered <- ordinal
      factor_names <- unique(lat$lhs[lat$op == "=~"])
      syntax <- c(syntax, if (nrow(errors)) paste(items[errors[, 1]], "~~", items[errors[, 2]]))
    } else {
      if (!length(options$factors))
        return(results(note(T("Define los factores y sus \u00edtems (o escribe la sintaxis de lavaan).",
                              "Define the factors and their items (or write the lavaan syntax)."))))
      sc <- check_subscales(options$factors, model_items, lang)
      if (!is.null(sc$error)) return(results(error_message(sc$error)))
      groups <- lapply(sc$subs, function(su) match(su$items, items))
      factor_names <- vapply(sc$subs, `[[`, "", "name")
      syntax <- fa_syntax("cfa", alias, length(groups), groups, errors)
      lat_alias <- paste0("F", seq_along(groups))
      if (structure == "bifactor") {
        used <- items[sort(unique(unlist(groups)))]
        gsubs <- if (length(options$generals)) {
          gc <- check_subscales(options$generals, used, lang)
          if (!is.null(gc$error)) return(results(error_message(gc$error)))
          gc$subs
        } else list(list(name = T("General", "General"), items = used))
        ggroups <- lapply(gsubs, function(su) match(su$items, items))
        bs <- bifactor_syntax(alias, ggroups, groups, errors, isTRUE(options$generals_cor))
        syntax <- bs$lines; lat_alias <- bs$latents
        factor_names <- c(vapply(gsubs, `[[`, "", "name"), factor_names)
        bif <- list(gen = seq_along(ggroups), spec = length(ggroups) + seq_along(groups), gen_items = ggroups, spec_items = groups)
      } else if (structure == "higher") {
        hs <- options$higher
        if (!length(hs)) hs <- list(list(name = T("Segundo orden", "Second order"), items = factor_names))
        hn <- vapply(hs, `[[`, "", "name")
        if (any(!nzchar(hn)) || anyDuplicated(c(hn, factor_names)))
          return(results(error_message(T("Escribe un nombre distinto para cada factor de segundo orden (y distinto de los de primer orden).",
                                         "Write a different name for each second-order factor (and different from the first-order ones)."))))
        hgroups <- lapply(hs, function(h) match(h$items, factor_names))
        if (any(lengths(hgroups) == 0) || anyNA(unlist(hgroups)))
          return(results(error_message(T("Cada factor de segundo orden necesita factores de primer orden.", "Each second-order factor needs first-order factors."))))
        if (anyDuplicated(unlist(hgroups)))
          return(results(error_message(T("Cada factor de primer orden puede depender de un solo factor de segundo orden.",
                                         "Each first-order factor can depend on a single second-order factor."))))
        if (any(lengths(hgroups) < 2) || (length(hgroups) == 1 && length(hgroups[[1]]) < 2))
          return(results(error_message(T("Cada factor de segundo orden necesita al menos dos factores de primer orden.",
                                         "Each second-order factor needs at least two first-order factors."))))
        syntax <- c(syntax, higher_syntax(hgroups))
        lat_extra <- stats::setNames(hn, paste0("H", seq_along(hgroups)))
        if (any(lengths(hgroups) == 2))
          notes_pre <- c(notes_pre, T("Con dos factores de primer orden, sus cargas en el de segundo orden se igualan para identificar el modelo.",
                                      "With two first-order factors, their loadings on the second-order factor are set equal to identify the model."))
        bif <- list(higher = TRUE, hgroups = hgroups, spec_items = groups)
      }
    }
    ff <- tryCatch(fit_lavaan(paste(syntax, collapse = "\n")), error = function(e) e)
    if (inherits(ff, "error")) return(lav_error(ff))
    fit <- ff$fit; fa_warnings <- ff$warnings
    fx <- fa_extract(fit, inames, factor_names)
    if (structure == "higher" && !use_syntax) {
      fx <- higher_extract(fit, fx, lat_alias, names(lat_extra))
      Gam <- fx$Gam; dimnames(Gam) <- list(factor_names, unname(lat_extra))
      hb <- higher_to_bifactor(stats::setNames(fx$L, NULL), Gam, fx$Phi2)
      colnames(hb$loadings) <- c(unname(lat_extra), factor_names)
      bif <- c(list(L = hb$loadings, gen = hb$gen, spec = hb$spec, Phi = hb$Phi, gamma = Gam, Phi2 = fx$Phi2,
                    gen_items = lapply(bif$hgroups, function(h) sort(unique(unlist(groups[h]))))), bif)
    }
    if (!use_syntax) colnames(fx$L) <- colnames(fx$Lu) <- factor_names
    fit_rows[[1]] <- list(label = switch(structure, bifactor = T("AFC bifactor", "Bifactor CFA"), higher = T("AFC de segundo orden", "Second-order CFA"),
                                         T("AFC", "CFA")), fm = fx$fm)
  } else {
    # Regularizado.
    if (!length(options$factors))
      return(results(note(T("Define los factores y sus \u00edtems: sus cargas no se penalizan; las cargas cruzadas, s\u00ed.",
                            "Define the factors and their items: their loadings are not penalized; the cross-loadings are."))))
    sc <- check_subscales(options$factors, items, lang)
    if (!is.null(sc$error)) return(results(error_message(sc$error)))
    groups <- lapply(sc$subs, function(su) match(su$items, items))
    factor_names <- vapply(sc$subs, `[[`, "", "name")
    k <- length(groups)
    Xn <- as.matrix(Xf)
    n <- nrow(Xn)
    family <- if (estimator %in% c("ML", "MLR")) "ML" else if (estimator %in% c("ULS", "ULSM", "ULSMV")) "ULS" else "DWLS"
    robust_type <- if (estimator == "MLR") (if (identical(options$reg_mlr, "sb")) "sb" else "yb")
                   else if (estimator %in% c("ULSM", "WLSM")) "sb" else if (estimator %in% c("ULSMV", "WLSMV")) "ss" else NULL
    if (estimator == "WLS")
      notes_pre <- c(notes_pre, T("WLS con la matriz de pesos completa no est\u00e1 disponible en el regularizado: se usa DWLS.",
                                  "WLS with the full weight matrix is not available in the regularized model: DWLS is used."))
    Gamma <- NULL
    if (categorical && family != "ML") {
      os <- tryCatch(cached("regpoly", Xf, reg_ordinal_stats(Xf)), error = function(e) e)
      if (inherits(os, "error")) return(lav_error(os))
      R <- os$R; Gamma <- os$Gamma
    } else {
      R <- if (categorical) dim_cor(Xn, "polychoric") else stats::cor(Xn)
      if (!categorical && (family == "DWLS" || !is.null(robust_type)))
        Gamma <- reg_gamma_continuous(Xn, if (family == "ML") "N" else "N-1")
    }
    if (categorical && family == "ML" && !is.null(robust_type)) {
      robust_type <- NULL
      notes_pre <- c(notes_pre, T("Con ML sobre correlaciones polic\u00f3ricas no se dan las correcciones robustas.",
                                  "With ML on polychoric correlations, no robust corrections are given."))
    }
    loss <- if (family == "ML") reg_make_loss(R)
            else reg_make_loss(R, "LS", w = if (family == "DWLS") 1 / diag(Gamma) else NULL, diag = !categorical)
    gamma <- if (options$reg_penalty == "mcp") options$reg_gamma else 3
    smooth <- isTRUE(options$reg_smooth) && options$reg_penalty == "lasso"
    min_target <- identical(options$reg_min, "target") && k > 1
    path <- tryCatch(cached("regfa", list(R, n, groups, errors, options$reg_penalty, gamma, options$reg_n_lambda, options$reg_ratio,
                                         loss$type, loss$w, loss$diag, smooth, min_target),
                            reg_path(R, n, groups, errors, penalty = options$reg_penalty, gamma = gamma,
                                     n_lambda = options$reg_n_lambda, ratio = options$reg_ratio, loss = loss,
                                     smooth = smooth, min_target = min_target,
                                     progress = make_progress(T("trayectoria, \u03bb", "path, \u03bb"), T("de", "of")))),
                     error = function(e) e)
    if (inherits(path, "error")) return(results(error_message(paste(T("No se pudo estimar el modelo regularizado:", "The regularized model could not be fitted:"),
                                                                     conditionMessage(path)))))
    nl <- length(path$lambda)
    bics <- vapply(path$solutions, `[[`, 0, "bic")
    idx <- if (isTRUE(options$reg_bic)) which.min(bics) else nl - round(options$reg_position / 100 * (nl - 1))
    pos_of <- function(i) round(100 * (nl - i) / (nl - 1))
    sol <- path$solutions[[idx]]
    std <- reg_standardize(sol)
    rob <- if (identical(robust_type, "yb")) list(type = "yb", X = Xn)
           else if (!is.null(robust_type) && !is.null(Gamma)) list(Gamma = Gamma, type = robust_type)
    fi <- reg_fit_indices(sol, R, n, loss, robust = rob, lay = path$layout)
    if (isTRUE(fi$browne))
      extra_notes <- c(extra_notes, T("\u03c7\u00b2: estad\u00edstico de los residuos de Browne (1984) con teor\u00eda normal, como lavaan con ULS y DWLS.",
                                      "\u03c7\u00b2: Browne's (1984) residual-based statistic under normal theory, as in lavaan with ULS and DWLS."))
    fm <- c(chisq = fi$chisq, df = fi$df, pvalue = fi$pvalue, cfi = fi$cfi, tli = fi$tli, rmsea = fi$rmsea,
            rmsea.ci.lower = fi$rmsea_lo, rmsea.ci.upper = fi$rmsea_hi, srmr = fi$srmr, aic = fi$aic, bic = fi$bic)
    if (!is.null(fi$chisq.scaled))
      fm <- c(fm, chisq.scaled = fi$chisq.scaled, pvalue.scaled = fi$pvalue.scaled, cfi.scaled = fi$cfi.scaled,
              tli.scaled = fi$tli.scaled, rmsea.scaled = fi$rmsea.scaled, rmsea.ci.lower.scaled = fi$rmsea_lo.scaled,
              rmsea.ci.upper.scaled = fi$rmsea_hi.scaled)
    reg_robust <- !is.null(fi$chisq.scaled)
    Ls <- std$L; dimnames(Ls) <- list(items, factor_names)
    fx <- list(L = Ls, Lu = sol$L, Phi = sol$Phi, Theta = std$Theta, Phi_u = sol$Phi, Theta_u = sol$Theta, sign = rep(1, k),
               ov = alias, items = items, factors = factor_names, pe = NULL, fm = fm, n = n, S = R, implied = sol$Sigma,
               converged = isTRUE(sol$converged), case_idx = seq_len(n))
    fit_rows[[1]] <- list(label = T("AFR (soluci\u00f3n elegida)", "RFA (chosen solution)"), fm = fm)
    pen_txt <- if (options$reg_penalty == "lasso") T("lazo", "lasso") else paste0("MCP, \u03b3 = ", fnum(gamma, 1))
    if (smooth) pen_txt <- T("lazo con transici\u00f3n suave", "lasso with smooth transition")
    fam_txt <- switch(family, ML = T("m\u00e1xima verosimilitud penalizada", "penalized maximum likelihood"),
                      ULS = T("m\u00ednimos cuadrados no ponderados (ULS) penalizados", "penalized unweighted least squares (ULS)"),
                      DWLS = T("m\u00ednimos cuadrados ponderados en diagonal (DWLS) penalizados", "penalized diagonally weighted least squares (DWLS)"))
    extra_notes <- c(extra_notes,
      T(sprintf("Estimaci\u00f3n: %s (%s) sobre la matriz de correlaciones%s%s.", fam_txt, pen_txt,
                if (categorical) " polic\u00f3ricas" else "",
                if (estimator %in% c("MLR", "ULSM", "ULSMV", "WLSM", "WLSMV")) paste0(" (", estimator, ")") else ""),
        sprintf("Estimation: %s (%s) on the %scorrelation matrix%s.", fam_txt, pen_txt, if (categorical) "polychoric " else "",
                if (estimator %in% c("MLR", "ULSM", "ULSMV", "WLSM", "WLSMV")) paste0(" (", estimator, ")") else "")),
      T(sprintf("\u03bb = %s (posici\u00f3n %d de 0 a 100%s); %d cargas cruzadas distintas de 0.", fnum(path$lambda[idx], 4, FALSE), pos_of(idx),
                if (isTRUE(options$reg_bic)) "; elegido por BIC" else "", sol$n_cross),
        sprintf("\u03bb = %s (position %d from 0 to 100%s); %d nonzero cross-loadings.", fnum(path$lambda[idx], 4, FALSE), pos_of(idx),
                if (isTRUE(options$reg_bic)) "; chosen by BIC" else "", sol$n_cross)),
      T("Tras la regularizaci\u00f3n no se dan errores t\u00edpicos ni valores *p*: no son v\u00e1lidos con los m\u00e9todos habituales.",
        "No standard errors or *p* values are given after regularization: the usual methods are not valid."))
    if (isTRUE(options$reg_table)) {
      nc <- vapply(path$solutions, `[[`, 0, "n_cross")
      show <- sort(unique(c(which(c(TRUE, diff(nc) != 0)), idx)))
      pt <- data.frame(pos = vapply(show, pos_of, 0), lambda = path$lambda[show], cross = nc[show],
                       chisq = vapply(path$solutions[show], `[[`, 0, "chisq"), df = vapply(path$solutions[show], `[[`, 0, "df"),
                       bic = bics[show], chosen = ifelse(show == idx, "\u2713", ""), stringsAsFactors = FALSE)
      attr(pt, "values") <- pt
      pt$lambda <- lapply(pt$lambda, function(v) fnum(v, 4, FALSE))
      pre_out[[length(pre_out) + 1]] <- result_table(pt, list(
        res_col("pos", T("Posici\u00f3n", "Position"), "integer"), res_col("lambda", "\u03bb", "text"),
        res_col("cross", T("Cargas cruzadas", "Cross-loadings"), "integer"), res_col("chisq", "\u03c7\u00b2", "number"),
        res_col("df", T("*gl*", "*df*"), "integer"), res_col("bic", "BIC", "number"), res_col("chosen", T("Elegida", "Chosen"), "text")),
        title = T("Trayectoria de la penalizaci\u00f3n", "Penalty path"),
        notes = T(sprintf(paste("Una fila por cada cambio en el n\u00famero de cargas cruzadas distintas de 0 (de %d valores de \u03bb).",
                                "Posici\u00f3n: 0, la menor penalizaci\u00f3n (cerca del AFE); 100, el AFC. Los *gl* y el BIC cuentan las cargas distintas de 0 (Huang et al., 2017)."), nl),
                  sprintf(paste("One row per change in the number of nonzero cross-loadings (out of %d \u03bb values).",
                                "Position: 0, the smallest penalty (close to EFA); 100, CFA. The *df* and BIC count the nonzero loadings (Huang et al., 2017)."), nl)))
    }
  }

  dimnames(fx$Phi) <- list(colnames(fx$L), colnames(fx$L))
  rownames(fx$L) <- rownames(fx$Lu) <- fx$items
  if (is.null(lat_alias)) lat_alias <- paste0("F", seq_len(ncol(fx$L)))
  lat_names <- c(stats::setNames(colnames(fx$L), lat_alias), lat_extra)
  # Solución bifactor de los índices (en el AFE y el AFC bifactor, las propias cargas).
  if (!is.null(bif) && is.null(bif$L)) { bif$L <- fx$L; bif$Phi <- fx$Phi }
  if (!is.null(bif)) {
    bif$Theta <- fx$Theta
    rownames(bif$L) <- fx$items
  }
  dimnames(fx$Theta) <- list(fx$items, fx$items)
  k <- ncol(fx$L)
  n <- fx$n
  shape <- if (model %in% c("efa", "reg")) "matrix" else "long"
  robust <- if (model == "reg") reg_robust else estimator %in% c("MLR", "ULSM", "ULSMV", "WLSM", "WLSMV")
  est_txt <- if (model == "reg") NULL else
    paste0(T("Estimador: ", "Estimator: "), estimator, if (categorical) T(" (correlaciones polic\u00f3ricas)", " (polychoric correlations)"), ".")
  base_note <- c(T(sprintf("*N* = %d.", n), sprintf("*N* = %d.", n)), est_txt, if (model == "efa") rot_txt, notes_pre,
                 if (inv_on && identical(options$inv_type, "groups")) T("Muestra completa (sin separar por grupos).", "Whole sample (groups not separated)."),
                 if (inv_on && identical(options$inv_type, "long")) T("Modelo de la primera ocasi\u00f3n.", "Model of the first occasion."),
                 if (model == "reg") extra_notes[1:2],
                 if (model == "ecfa") c(T("Primer paso: AFE.", "First step: EFA."), rot_txt, extra_notes),
                 if (!isTRUE(fx$converged)) T("El modelo no convergi\u00f3: interpreta los resultados con cautela.",
                                              "The model did not converge: interpret the results with caution."))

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
                                                      res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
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
    # Con factores correlacionados, la suma de cargas al cuadrado de cada
    # factor es diag(Phi L'L) (como psych::fa y jamovi): reparte la varianza
    # compartida y las columnas suman la varianza común total, de modo que
    # el porcentaje acumulado tiene sentido también con rotación oblicua.
    oblique <- k > 1 && any(abs(fx$Phi[upper.tri(fx$Phi, diag = FALSE)]) > 1e-8)
    ss <- if (oblique) diag(fx$Phi %*% crossprod(fx$L)) else colSums(fx$L^2)
    vt <- data.frame(factor = colnames(fx$L), ss = unname(ss), pct = 100 * unname(ss) / nrow(fx$L),
                     cum = cumsum(100 * unname(ss) / nrow(fx$L)))
    attr(vt, "values") <- vt
    out[[length(out) + 1]] <- result_table(vt, list(res_col("factor", T("Factor", "Factor"), "text"),
                                                    res_col("ss", T("Suma de cargas al cuadrado", "Sum of squared loadings"), "number"),
                                                    res_col("pct", T("% de varianza", "% of variance"), "number"),
                                                    res_col("cum", T("% acumulado", "Cumulative %"), "number")),
      title = T("Varianza explicada", "Explained variance"),
      notes = c(T(sprintf("Comunalidad media: %s.", fnum(mean(rowSums((fx$L %*% fx$Phi) * fx$L)), lead = FALSE)),
                  sprintf("Mean communality: %s.", fnum(mean(rowSums((fx$L %*% fx$Phi) * fx$L)), lead = FALSE))),
                if (oblique) T("Con factores correlacionados, la suma de cargas al cuadrado de cada factor incluye su parte de la varianza que comparte con los dem\u00e1s (diag(\u03a6\u039b\u2032\u039b), como psych y jamovi); as\u00ed, el % acumulado llega a la varianza com\u00fan total.",
                               "With correlated factors, each factor's sum of squared loadings includes its share of the variance it shares with the others (diag(\u03a6\u039b\u2032\u039b), as in psych and jamovi); thus the cumulative % reaches the total common variance.")))
  }
  out <- c(out, pre_out)

  # Ajuste: tabla ancha, una fila por modelo; los IC, en la celda del índice.
  if (model == "cfa" && structure != "corr" && isTRUE(options$bf_compare) && !use_syntax) {
    alt <- fa_compare_structures(structure, alias, items, groups, errors, fit_lavaan, lang)
    fit_rows <- c(alt$rows, fit_rows)   # el modelo estimado, el último (como en el AFEC)
    extra_fit_notes <- alt$notes
  } else extra_fit_notes <- NULL
  if (isTRUE(options$fit) || isTRUE(options$usrmr) || isTRUE(options$fit_trad) || isTRUE(options$fit_info)) {
    ft <- fa_fit_table(fit_rows, options, robust, model, fit, s, lang)
    if (use_bart && isTRUE(options$fit)) ft$table$notes <- c(ft$table$notes, if (model == "ecfa")
      T("AFE: \u03c7\u00b2 con la correcci\u00f3n de Bartlett, tambi\u00e9n en CFI, TLI y RMSEA.", "EFA: \u03c7\u00b2 with Bartlett's correction, also in CFI, TLI and RMSEA.") else
      T("\u03c7\u00b2 con la correcci\u00f3n de Bartlett, tambi\u00e9n en CFI, TLI y RMSEA.", "\u03c7\u00b2 with Bartlett's correction, also in CFI, TLI and RMSEA."))
    if (length(extra_fit_notes)) ft$table$notes <- c(ft$table$notes, extra_fit_notes)
    if (!isTRUE(fx$converged))
      ft$table$notes <- c(ft$table$notes, T(paste0(
        "Sin \u00edndices de ajuste: el modelo no convergi\u00f3 y lavaan no los calcula.",
        if (structure == "bifactor") " En un bifactor suele indicar que alg\u00fan factor espec\u00edfico no se distingue del general (cargas extremas o casi nulas)." else
          " Suele indicar que el modelo no se ajusta a los datos (p. ej., demasiados factores o un factor con pocos \u00edtems)."),
        paste0("No fit indices: the model did not converge and lavaan does not compute them.",
               if (structure == "bifactor") " In a bifactor model this usually means that some specific factor cannot be told apart from the general one (extreme or near-zero loadings)." else
                 " It usually means that the model does not fit the data (e.g., too many factors or a factor with few items).")))
    out[[length(out) + 1]] <- ft$table
    report <- c(report, ft$report)
  }
  if (inv_on) {
    fac_of <- lapply(seq_along(items), function(i) {
      f <- which(vapply(groups %||% list(), function(g) i %in% g, TRUE))
      if (structure == "bifactor" && !is.null(bif$gen_items))
        f <- c(paste0("G", which(vapply(bif$gen_items, function(g) i %in% g, TRUE))), if (length(f)) paste0("F", f))
      else if (length(f)) f <- paste0("F", f)
      f
    })
    iv <- fa_invariance_output(if (use_syntax) syntax else syntax, Xf, data, keep, items, if (use_syntax) stats::setNames(items, items) else alias,
                               inames, lat_names, fac_of, ordered, estimator, miss, options, s, lang, robust, structure, use_syntax, model_items)
    out <- c(out, iv$items)
    report <- c(report, iv$report)
  }

  # Correlaciones residuales (en negrita, las mayores que el umbral).
  if (isTRUE(options$residuals)) {
    Rimp <- stats::cov2cor(fx$implied); res <- R - Rimp
    kk <- nrow(res)
    cut <- options$resid_cut
    tab <- data.frame(item = paste0(seq_len(kk), ". ", fx$items), stringsAsFactors = FALSE)
    for (j in seq_len(kk - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(kk), function(i) {
      if (j >= i) "" else if (abs(res[i, j]) > cut) paste0("**", fnum(res[i, j], lead = FALSE), "**") else res[i, j]
    })
    attr(tab, "values") <- res
    off <- res[lower.tri(res)]
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
                                                  lapply(seq_len(kk - 1), function(j) res_col(paste0("c", j), as.character(j), "number_nolead", markup = TRUE))),
      title = T("Correlaciones residuales", "Residual correlations"),
      notes = c(T(sprintf("Diferencia entre las correlaciones observadas y las del modelo. Media de los valores absolutos: %s; m\u00e1ximo: %s.",
                          fnum(mean(abs(off)), 3, FALSE), fnum(max(abs(off)), 3, FALSE)),
                  sprintf("Difference between observed and model correlations. Mean absolute value: %s; maximum: %s.",
                          fnum(mean(abs(off)), 3, FALSE), fnum(max(abs(off)), 3, FALSE))),
                T(sprintf("En negrita, las mayores que %s en valor absoluto (%d de %d; Kline, 2016).", fnum(cut, 2, FALSE), sum(abs(off) > cut), length(off)),
                  sprintf("In bold, those larger than %s in absolute value (%d of %d; Kline, 2016).", fnum(cut, 2, FALSE), sum(abs(off) > cut), length(off)))))
  }

  # Cargas: la matriz de pesos en todos los tipos (ítems en filas, factores en
  # columnas). Las cargas fijadas o anuladas valen "0"; con la información
  # adicional, la significación con asteriscos y una tabla con *B*, *ET*, *z*, *p*.
  h2 <- rowSums((fx$L %*% fx$Phi) * fx$L)
  lpe <- if (!is.null(fx$pe)) fx$pe[fx$pe$op == "=~", ] else NULL
  free <- matrix(model %in% c("efa"), nrow(L), k)
  P <- matrix(NA_real_, nrow(L), k)
  if (!is.null(lpe) && nrow(lpe)) {
    fcol <- if (use_syntax) match(lpe$lhs, colnames(fx$L)) else match(lpe$lhs, lat_alias)
    irow <- match(if (use_syntax) lpe$rhs else unname(inames[lpe$rhs]), fx$items)
    ok <- !is.na(fcol) & !is.na(irow)
    free[cbind(irow[ok], fcol[ok])] <- TRUE
    # Con promax, lavaan no da errores típicos (ni *p*).
    if (!is.null(lpe$pvalue)) P[cbind(irow[ok], fcol[ok])] <- lpe$pvalue[ok]
  }
  if (model == "reg") free <- L != 0
  stars <- function(p) if (is.na(p)) "" else if (p < .001) "\\*\\*\\*" else if (p < .01) "\\*\\*" else if (p < .05) "\\*" else ""
  extra <- isTRUE(options$load_extra) && model != "reg"
  lt <- data.frame(item = fx$items, stringsAsFactors = FALSE)
  lv <- lt
  for (j in seq_len(k)) {
    lt[[paste0("f", j)]] <- lapply(seq_len(nrow(L)), function(i) {
      v <- L[i, j]
      if (!free[i, j]) return("0")
      if (extra && !is.na(P[i, j])) return(paste0(fnum(v, lead = isTRUE(options$unstd)), stars(P[i, j])))
      v
    })
    lv[[paste0("f", j)]] <- L[, j]
  }
  lt$h2 <- lv$h2 <- h2
  attr(lt, "values") <- lv
  any_fixed <- any(!free)
  out[[length(out) + 1]] <- result_table(lt, c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
                                               lapply(seq_len(k), function(j) res_col(paste0("f", j), colnames(L)[j], if (isTRUE(options$unstd)) "number" else "number_nolead",
                                                                                      heat = isTRUE(options$color), markup = TRUE)),
                                               list(res_col("h2", "*h*\u00b2", "number_nolead"))),
    title = T("Cargas factoriales", "Factor loadings"),
    notes = c(base_note, if (isTRUE(options$unstd)) T("Cargas sin estandarizar; *h*\u00b2, con la soluci\u00f3n estandarizada.",
                                                      "Unstandardized loadings; *h*\u00b2 from the standardized solution.")
                         else T("Soluci\u00f3n estandarizada (cargas de configuraci\u00f3n).", "Standardized solution (pattern loadings)."),
              if (any_fixed && model %in% c("cfa", "ecfa")) T("0: carga fijada en 0 por el modelo.", "0: loading fixed at 0 by the model."),
              if (any_fixed && model == "ecfa") T("Cargas retenidas por el AFEC; las dem\u00e1s, fijadas en 0.", "Loadings retained by the ECFA; the others are fixed at 0."),
              if (model == "reg") T("0: carga cruzada anulada por la penalizaci\u00f3n.", "0: cross-loading set to zero by the penalty."),
              if (extra) stars_note(lang),
              if (extra && model %in% c("cfa", "ecfa")) T("La primera carga de cada factor se fija en 1 (sin *p*).", "The first loading of each factor is fixed at 1 (no *p*)."),
              if (isTRUE(options$load_extra) && model == "reg") T("Sin significaci\u00f3n: tras la regularizaci\u00f3n no hay errores t\u00edpicos.", "No significance: there are no standard errors after regularization."),
              if (model == "reg" && isTRUE(sol$target))
                T(paste("Posici\u00f3n 0: AFE con rotaci\u00f3n target parcialmente especificada hacia el modelo (cargas cruzadas con objetivo 0;",
                        "Browne, 2001). Tiene el ajuste del AFE; los *gl* son los del AFE."),
                  paste("Position 0: EFA with partially specified target rotation towards the model (cross-loadings with target 0;",
                        "Browne, 2001). It has the EFA fit; the *df* are those of the EFA.")),
              if (model == "reg" && smooth)
                T(paste("Transici\u00f3n suave (experimental): red el\u00e1stica con \u03b1 = posici\u00f3n / 100. Cerca del AFC domina el lazo (ceros exactos);",
                        "cerca del AFE, la penalizaci\u00f3n cuadr\u00e1tica, cuyo criterio de rotaci\u00f3n es el de la target parcialmente especificada."),
                  paste("Smooth transition (experimental): elastic net with \u03b1 = position / 100. Near CFA the lasso dominates (exact zeros);",
                        "near EFA, the quadratic penalty, whose rotation criterion is that of the partially specified target.")),
              if (model == "reg" && min_target && !isTRUE(path$solutions[[length(path$lambda)]]$target))
                T("No se pudo aplicar la rotaci\u00f3n target en la posici\u00f3n 0 (necesita el paquete GPArotation): se muestran las cargas regularizadas.",
                  "The target rotation at position 0 could not be applied (it needs the GPArotation package): the regularized loadings are shown."),
              if (model == "reg" && !isTRUE(sol$target) && !smooth && k > 1 && sum(fx$Lu[!path$layout$main] == 0) <= k * (k - 1))
                T(sprintf(paste("Con tan poca penalizaci\u00f3n el ajuste es pr\u00e1cticamente el del AFE, que tiene infinitas rotaciones con el mismo ajuste;",
                                "las cargas cruzadas que siguen en 0 (hasta k(k \u2212 1) = %d) son las restricciones que fijan la rotaci\u00f3n,",
                                "la de menos cargas cruzadas."), k * (k - 1)),
                  sprintf(paste("With so little penalty the fit is practically that of EFA, which has infinitely many rotations with the same fit;",
                                "the cross-loadings still at 0 (up to k(k \u2212 1) = %d) are the constraints that fix the rotation,",
                                "the one with the fewest cross-loadings."), k * (k - 1))),
              if (model == "reg") extra_notes[3],
              T("*h*\u00b2: comunalidad.", "*h*\u00b2: communality.")))
  if (model == "reg") report <- c(report, T(sprintf("El modelo regularizado retuvo %d cargas cruzadas distintas de 0.", sum(fx$Lu[!path$layout$main] != 0)),
                                            sprintf("The regularized model retained %d nonzero cross-loadings.", sum(fx$Lu[!path$layout$main] != 0))))
  if (model %in% c("cfa", "ecfa") && !is.null(lpe) && nrow(lpe))
    report <- c(report, paste0(T("Cargas estandarizadas entre ", "Standardized loadings between "), fnum(min(L[free]), lead = FALSE),
                               T(" y ", " and "), fnum(max(L[free]), lead = FALSE), "."))
  # Información adicional: una fila por carga estimada.
  if (extra && !is.null(lpe) && nrow(lpe) && is.null(lpe$se)) {
    out[[length(out) + 1]] <- note(T("Con esta rotaci\u00f3n, lavaan no da errores t\u00edpicos de las cargas.",
                                     "With this rotation, lavaan does not give standard errors of the loadings."))
  } else if (extra && !is.null(lpe) && nrow(lpe)) {
    sgn <- fx$sign[fcol[ok]]
    ct <- data.frame(factor = colnames(fx$L)[fcol[ok]], item = fx$items[irow[ok]], std = L[cbind(irow[ok], fcol[ok])],
                     est = lpe$est[ok] * sgn, se = lpe$se[ok], z = lpe$z[ok] * sgn, p = lpe$pvalue[ok],
                     r2 = h2[irow[ok]], stringsAsFactors = FALSE)
    ct <- ct[order(match(ct$factor, colnames(fx$L)), match(ct$item, fx$items)), ]
    attr(ct, "values") <- ct
    ct$factor[c(FALSE, ct$factor[-1] == ct$factor[-nrow(ct)])] <- ""
    out[[length(out) + 1]] <- result_table(ct, list(
      res_col("factor", T("Factor", "Factor"), "text"), res_col("item", T("\u00cdtem", "Item"), "text"),
      res_col("std", "\u03bb", if (isTRUE(options$unstd)) "number" else "number_nolead"), res_col("est", "*B*", "number"),
      res_col("se", T("*ET*", "*SE*"), "number"), res_col("z", "*z*", "number"), res_col("p", "*p*", "p"), res_col("r2", "*R*\u00b2", "number_nolead")),
      title = T("Cargas factoriales: estimaciones", "Factor loadings: estimates"),
      notes = c(T(paste0("\u03bb: carga de la matriz anterior; *B*: sin estandarizar",
                         if (model %in% c("cfa", "ecfa")) " (la primera de cada factor, fijada en 1)" else "", ". *R*\u00b2: varianza del \u00edtem explicada."),
                  paste0("\u03bb: loading of the previous matrix; *B*: unstandardized",
                         if (model %in% c("cfa", "ecfa")) " (the first of each factor, fixed at 1)" else "", ". *R*\u00b2: item variance explained.")),
                if (model == "efa") T("En el AFE, *ET* y *p* de las cargas rotadas (lavaan).", "In EFA, *SE* and *p* of the rotated loadings (lavaan).")))
  }
  # Correlaciones entre errores estimadas.
  if (nrow(errors)) {
    if (model == "reg") {
      et <- data.frame(pair = paste(items[errors[, 1]], items[errors[, 2]], sep = " \u2013 "),
                       r = fx$Theta[errors] / sqrt(diag(fx$Theta)[errors[, 1]] * diag(fx$Theta)[errors[, 2]]))
      attr(et, "values") <- et
      out[[length(out) + 1]] <- result_table(et, list(res_col("pair", T("Errores", "Errors"), "text"), res_col("r", "*r*", "number_nolead")),
                                             title = T("Correlaciones entre errores", "Error correlations"))
    } else {
      pe <- fx$pe[fx$pe$op == "~~" & fx$pe$lhs != fx$pe$rhs & fx$pe$lhs %in% fx$ov, ]
      if (nrow(pe)) {
        et <- data.frame(pair = paste(unname(inames[pe$lhs]), unname(inames[pe$rhs]), sep = " \u2013 "), r = pe$std.all, p = pe$pvalue %||% rep(NA_real_, nrow(pe)))
        attr(et, "values") <- et
        out[[length(out) + 1]] <- result_table(et, list(res_col("pair", T("Errores", "Errors"), "text"), res_col("r", "*r*", "number_nolead"),
                                                        res_col("p", "*p*", "p")),
                                               title = T("Correlaciones entre errores", "Error correlations"))
      }
    }
  }
  # Correlaciones entre factores.
  if (isTRUE(options$factor_cor) && k > 1 && !(structure == "bifactor" && isTRUE(max(abs(fx$Phi[upper.tri(fx$Phi)])) < 1e-6))) {
    P <- fx$Phi
    tab <- data.frame(factor = paste0(seq_len(k), ". ", colnames(P)), stringsAsFactors = FALSE)
    for (j in seq_len(k - 1)) tab[[paste0("c", j)]] <- lapply(seq_len(k), function(i) if (j >= i) "" else P[i, j])
    attr(tab, "values") <- P
    out[[length(out) + 1]] <- result_table(tab, c(list(res_col("factor", T("Factor", "Factor"), "text")),
                                                  lapply(seq_len(k - 1), function(j) res_col(paste0("c", j), as.character(j), "number_nolead"))),
                                           title = T("Correlaciones entre factores", "Factor correlations"))
  }
  if (isTRUE(options$simplicity) && shape == "matrix" && k > 1) {
    out[[length(out) + 1]] <- note(T(paste0("\u00cdndice de simplicidad de Bentler (1977): ", fnum(bentler_simplicity(fx$L), 3, FALSE),
                                            " (1 = estructura simple perfecta)."),
                                     paste0("Bentler's (1977) simplicity index: ", fnum(bentler_simplicity(fx$L), 3, FALSE),
                                            " (1 = perfect simple structure).")))
  }

  # Fiabilidad y calidad de las puntuaciones.
  rel_on <- structure != "bifactor" &&
    any(vapply(c("rel_alpha", "rel_omega", "rel_h", "rel_fdi", "rel_sr", "rel_eptd"), function(o) isTRUE(options[[o]]), TRUE))
  Xn <- as.matrix(Xf)[, fx$ov, drop = FALSE]; Xn <- Xn[stats::complete.cases(Xn), , drop = FALSE]
  if (rel_on) {
    fd <- tryCatch(fdi2(fx$L, fx$Phi, fx$Theta), error = function(e) rep(NA_real_, k))
    item_groups <- if (model == "reg") groups
                   else if (model %in% c("cfa", "ecfa")) lapply(seq_len(k), function(j) which(abs(fx$L[, j]) > 1e-8)) else NULL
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
      if (model == "reg" && (isTRUE(options$rel_alpha) || isTRUE(options$rel_omega)))
        T("En el regularizado, \u03b1 y \u03c9 de cada factor se calculan con los \u00edtems asignados al factor.",
          "In the regularized model, each factor's \u03b1 and \u03c9 are computed with the items assigned to it."),
      if (isTRUE(options$rel_omega)) T("\u03c9 de la puntuaci\u00f3n suma de los \u00edtems de cada factor (con las covarianzas entre sus errores) y de todos los \u00edtems (total).",
                                       "\u03c9 of the sum score of each factor's items (with the covariances among their errors) and of all items (total)."),
      if (isTRUE(options$rel_fdi)) T("FDI\u00b2: fiabilidad de las puntuaciones factoriales (Beauducel, 2011; Ferrando y Lorenzo-Seva, 2018); en el modelo lineal coincide con ORION.",
                                     "FDI\u00b2: reliability of the factor scores (Beauducel, 2011; Ferrando and Lorenzo-Seva, 2018); in the linear model it equals ORION."),
      if (isTRUE(options$rel_sr) || isTRUE(options$rel_eptd)) T("SR y EPTD, a partir de FDI\u00b2 (Ferrando y Lorenzo-Seva, 2018).", "SR and EPTD, from FDI\u00b2 (Ferrando and Lorenzo-Seva, 2018)."),
      if (categorical) T("Con \u00edtems ordinales, \u03c9, *H* y FDI\u00b2 se refieren a las variables de respuesta latentes; \u03b1, a los c\u00f3digos.",
                         "With ordinal items, \u03c9, *H* and FDI\u00b2 refer to the latent response variables; \u03b1, to the codes.")))
  }
  if (!is.null(bif)) out <- c(out, fa_structure_output(bif, fx, structure, model, options, s, lang, categorical,
                                                         arpb_fit = function() fa_unidimensional(model, alias, items, model_items, inames, fit_lavaan, errors)))
  if (isTRUE(options$haberman) && structure == "bifactor") {
    out[[length(out) + 1]] <- note(T("Con el modelo bifactor, el valor a\u00f1adido de los factores espec\u00edficos se valora con \u03c9hs y ECV.",
                                     "With the bifactor model, the added value of the specific factors is assessed with \u03c9hs and ECV."))
  } else if (isTRUE(options$haberman)) {
    grp <- if (model == "reg") groups else lapply(seq_len(k), function(j) which(abs(fx$L[, j]) > 1e-8))
    if (model == "efa" || k < 2) {
      out[[length(out) + 1]] <- note(T("El valor a\u00f1adido de las subpuntuaciones se calcula con dos o m\u00e1s factores.",
                                       "The added value of subscores is computed with two or more factors."))
    } else if (anyDuplicated(unlist(grp))) {
      out[[length(out) + 1]] <- note(T("Haberman necesita que cada \u00edtem cargue en un solo factor.", "Haberman needs each item to load on a single factor."))
    } else {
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

  # Índices de modificación.
  if (isTRUE(options$mod_indices) && !is.null(fit)) {
    mi <- tryCatch(lavaan::modindices(fit, sort. = TRUE), error = function(e) NULL)
    mi_p <- stats::pchisq(options$mi_min, 1, lower.tail = FALSE)
    mi_txt <- T(sprintf("\u00cdndices mayores o iguales que %s (\u03c7\u00b2 con 1 *gl*: *p* %s), de mayor a menor.", fnum(options$mi_min, 2), p_text(mi_p, s)),
                sprintf("Indices greater than or equal to %s (\u03c7\u00b2 with 1 *df*: *p* %s), from largest to smallest.", fnum(options$mi_min, 2), p_text(mi_p, s)))
    if (!is.null(mi)) mi <- mi[mi$op %in% c("=~", "~~") & mi$lhs != mi$rhs & mi$mi >= options$mi_min, ]
    if (!is.null(mi) && nrow(mi)) {
      mi <- mi[mi$op %in% c("=~", "~~") & mi$lhs != mi$rhs & mi$mi >= options$mi_min, ]
      nm <- function(x) ifelse(x %in% names(inames), unname(inames[x]),
                               ifelse(x %in% names(lat_names) & !use_syntax, unname(lat_names[x]), x))
      mt <- data.frame(param = paste(nm(mi$lhs), ifelse(mi$op == "=~", "\u2192", "\u2194"), nm(mi$rhs)), mi = mi$mi, epc = mi$sepc.all)
      attr(mt, "values") <- mt
      out[[length(out) + 1]] <- result_table(mt, list(res_col("param", T("Par\u00e1metro", "Parameter"), "text"), res_col("mi", "IM", "number"),
                                                      res_col("epc", T("Cambio esperado (estandarizado)", "Expected change (standardized)"), "number")),
        title = T("\u00cdndices de modificaci\u00f3n", "Modification indices"),
        notes = c(mi_txt, T("Factor \u2192 \u00edtem: carga; \u00edtem \u2194 \u00edtem: correlaci\u00f3n entre errores.",
                            "Factor \u2192 item: loading; item \u2194 item: error correlation.")))
    } else {
      out[[length(out) + 1]] <- note(T(sprintf("Ning\u00fan \u00edndice de modificaci\u00f3n alcanza %s (*p* %s).", fnum(options$mi_min, 2), p_text(mi_p, s)),
                                       sprintf("No modification index reaches %s (*p* %s).", fnum(options$mi_min, 2), p_text(mi_p, s))))
    }
  }
  if (!is.null(split_res)) {
    sp <- split_res
    kk <- length(factor_names)
    heading_txt <- T("AFEC con divisi\u00f3n de la muestra", "ECFA with sample splitting")
    out[[length(out) + 1]] <- heading(heading_txt)
    design <- T(sprintf("%d r\u00e9plicas (semilla %s): en cada una, el AFE y la elecci\u00f3n de las cargas con %d casos elegidos al azar y el AFC con los %d restantes. Factores alineados con los de la muestra completa (congruencia de Tucker).",
                        sp$reps, options$ecfa_seed, sp$nA, sp$nB),
                sprintf("%d replications (seed %s): in each, the EFA and the choice of loadings with %d randomly chosen cases and the CFA with the remaining %d. Factors aligned with those of the whole sample (Tucker congruence).",
                        sp$reps, options$ecfa_seed, sp$nA, sp$nB))
    failed <- sum(sp$fail)
    fail_txt <- if (failed == 1) T(sprintf("1 r\u00e9plica no se pudo completar (AFE sin convergencia: %d; regla: %d; AFC sin convergencia: %d).",
                                           sp$fail[["efa"]], sp$fail[["rule"]], sp$fail[["cfa"]]),
                                   sprintf("1 replication could not be completed (EFA not converged: %d; rule: %d; CFA not converged: %d).",
                                           sp$fail[["efa"]], sp$fail[["rule"]], sp$fail[["cfa"]]))
      else if (failed) T(sprintf("%d r\u00e9plicas no se pudieron completar (AFE sin convergencia: %d; regla: %d; AFC sin convergencia: %d).",
                                      failed, sp$fail[["efa"]], sp$fail[["rule"]], sp$fail[["cfa"]]),
                              sprintf("%d replications could not be completed (EFA not converged: %d; rule: %d; CFA not converged: %d).",
                                      failed, sp$fail[["efa"]], sp$fail[["rule"]], sp$fail[["cfa"]]))
    # Retención de cada carga.
    ret <- apply(sp$retained, c(1, 2), function(v) mean(v, na.rm = TRUE))
    rt <- data.frame(item = items, stringsAsFactors = FALSE); rv <- rt
    for (j in seq_len(kk)) {
      rt[[paste0("f", j)]] <- lapply(seq_along(items), function(i) {
        v <- ret[i, j]
        if (isTRUE(split_info$Q[i, j])) paste0("**", fnum(v, 2, FALSE), "**") else v
      })
      rv[[paste0("f", j)]] <- ret[, j]
    }
    attr(rt, "values") <- rv
    same <- mean(sp$same, na.rm = TRUE)
    out[[length(out) + 1]] <- result_table(rt, c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
      lapply(seq_len(kk), function(j) res_col(paste0("f", j), factor_names[j], "number_nolead", heat = isTRUE(options$color), markup = TRUE))),
      title = T("Retenci\u00f3n de las cargas en las r\u00e9plicas", "Retention of the loadings across replications"),
      notes = c(T("Proporci\u00f3n de r\u00e9plicas en que cada carga se retiene para el AFC. En negrita, las retenidas con la muestra completa.",
                  "Proportion of replications in which each loading is retained for the CFA. In bold, those retained with the whole sample."),
                T(sprintf("La estructura de la muestra completa se reproduce en el %s %% de las r\u00e9plicas.", fnum(100 * same, 1)),
                  sprintf("The whole-sample structure is reproduced in %s%% of the replications.", fnum(100 * same, 1))),
                design, fail_txt))
    # Ajuste del AFC en la otra parte de la muestra.
    if (sp$ok > 0) {
      idx_names <- c(cfi = "CFI", tli = "TLI", rmsea = "RMSEA", srmr = "SRMR")
      fm_full <- fx$fm
      full_val <- function(nm) { v <- fm_full[c(paste0(nm, ".robust"), paste0(nm, ".scaled"), nm)]; v <- v[!is.na(v)]; if (length(v)) unname(v[1]) else NA_real_ }
      ft <- data.frame(index = unname(idx_names), stringsAsFactors = FALSE)
      ft$med <- vapply(names(idx_names), function(nm) stats::median(sp$fits[, nm], na.rm = TRUE), 0)
      ft$lo <- vapply(names(idx_names), function(nm) stats::quantile(sp$fits[, nm], .025, na.rm = TRUE, names = FALSE), 0)
      ft$hi <- vapply(names(idx_names), function(nm) stats::quantile(sp$fits[, nm], .975, na.rm = TRUE, names = FALSE), 0)
      ft$full <- vapply(names(idx_names), full_val, 0)
      attr(ft, "values") <- ft
      out[[length(out) + 1]] <- result_table(ft, list(res_col("index", T("\u00cdndice", "Index"), "text"),
        res_col("med", T("Mediana", "Median"), "number_nolead"), res_col("lo", paste0("P", format_number(2.5, 1, lang)), "number_nolead"),
        res_col("hi", paste0("P", format_number(97.5, 1, lang)), "number_nolead"),
        res_col("full", T("Muestra completa", "Whole sample"), "number_nolead")),
        title = T("Ajuste del AFC en las r\u00e9plicas", "CFA fit across replications"),
        notes = c(T(sprintf("AFC estimado en la parte de la muestra que no se us\u00f3 para el AFE (%d r\u00e9plicas completas). P2.5 y P97.5: percentiles 2.5 y 97.5.", sp$ok),
                    sprintf("CFA fitted to the part of the sample not used for the EFA (%d complete replications). P2.5 and P97.5: 2.5th and 97.5th percentiles.", sp$ok)),
                  T("Muestra completa: el AFC del AFEC con todos los casos (ajuste optimista, porque usa los mismos datos que el AFE).",
                    "Whole sample: the ECFA CFA with all cases (optimistic fit, because it uses the same data as the EFA).")))
      if (isTRUE(options$plot_ecfa_split)) {
        rn <- rownames(fx$L); ri <- match(rn, alias); ri[is.na(ri)] <- match(rn[is.na(ri)], items)
        Lcfa_full <- matrix(0, length(items), kk); Lcfa_full[ri, ] <- fx$L
        out[[length(out) + 1]] <- ecfa_split_plot(sp, split_info$Lefa, Lcfa_full, items, factor_names, options$ecfa_split_points, lang)
      }
    }
  }
  if (isTRUE(options$plot_path) && model == "reg") out[[length(out) + 1]] <- reg_path_plot(path, idx, factor_names, items, lang)
  # Caso Heywood: aviso claro, al principio.
  neg <- which(diag(fx$Theta) < -1e-6)
  if (length(neg)) {
    who <- rownames(fx$L)[neg]; k_ <- match(who, alias); who[!is.na(k_)] <- items[k_[!is.na(k_)]]
    out <- c(list(note(T(
      sprintf("**Soluci\u00f3n impropia (caso Heywood).** La varianza residual de %s es negativa (comunalidad mayor que 1): no conviene interpretar esta soluci\u00f3n. Suele deberse a pocos casos, a demasiados factores o a factores con pocos \u00edtems.", paste(who, collapse = ", ")),
      sprintf("**Improper solution (Heywood case).** The residual variance of %s is negative (communality greater than 1): this solution should not be interpreted. Common causes are few cases, too many factors or factors with few items.", paste(who, collapse = ", "))))), out)
    fa_warnings <- fa_warnings[!grepl("ov variances are negative", fa_warnings)]
  }
  if (length(fa_warnings)) out[[length(out) + 1]] <- note(paste(T("Avisos de lavaan:", "lavaan warnings:"), paste(unique(fa_warnings), collapse = " ")))
  out[[length(out) + 1]] <- apa_report(report)

  # Puntuaciones factoriales.
  save <- NULL
  if (isTRUE(options$save_scores)) {
    sc_ <- NULL; rows_used <- NULL
    if (model == "reg" || (model == "efa" && structure == "bifactor")) {
      Z <- scale(as.matrix(Xf))
      Ls <- fx$L; Th <- fx$Theta
      W <- if (options$score_method == "bartlett") {
        TiL <- solve(Th, Ls); TiL %*% solve(crossprod(Ls, TiL))
      } else solve(stats::cov2cor(fx$implied), Ls %*% fx$Phi)
      sc_ <- Z %*% W
      rows_used <- which(keep)
    } else {
      method <- if (categorical) (if (options$score_method == "bartlett") "ML" else "EBM") else (if (options$score_method == "bartlett") "Bartlett" else "regression")
      sc_ <- tryCatch(lavaan::lavPredict(fit, method = method), error = function(e) NULL)
      if (!is.null(sc_)) {
        sc_ <- sweep(as.matrix(sc_), 2, fx$sign, "*")
        rows_used <- which(keep)[fx$case_idx]
      }
    }
    if (!is.null(sc_)) {
      for (j in seq_len(k)) {
        v <- rep(NA_real_, nrow(data)); v[rows_used] <- sc_[, j]
        nm <- if (model %in% c("efa", "ecfa") && structure == "corr" && !options$rotation %in% c("target", "target_orth")) paste0("fac", j)
              else paste0("fac_", save_name(colnames(fx$L)[j]))
        save[[nm]] <- list(values = v, measure = "continuous",
                           label = paste0(T("Puntuaci\u00f3n factorial: ", "Factor score: "), colnames(fx$L)[j]))
      }
    }
  }
  refs <- c(if (use_bart && isTRUE(options$fit)) "bartlett1951",
            if (robust && model != "reg" && isTRUE(options$fit) && !identical(options$fit_version, "scaled"))
              if (length(ordinal)) "savalei2021" else "brosseau2014")
  res <- do.call(results, c(out, list(save = save)))
  res$refs <- refs
  res
}

# Índices de ajuste del AFE con el χ² corregido de Bartlett (1950, 1951): el
# multiplicador N pasa a ser N − 1 − (2p + 5) / 6 − 2k / 3 (en el modelo de
# independencia, k = 0), como en factanal, psych, jamovi, JASP y SPSS.
#   fm: índices de lavaan; p: ítems; k: factores.
bartlett_fit <- function(fm, p, k) {
  g <- function(nm) if (nm %in% names(fm)) unname(fm[[nm]]) else NA_real_
  n <- g("ntotal"); x <- g("chisq"); df <- g("df"); x0 <- g("baseline.chisq"); df0 <- g("baseline.df")
  if (anyNA(c(n, x, df)) || df <= 0) return(fm)
  base <- n - 1 - (2 * p + 5) / 6
  if (base - 2 * k / 3 <= 0) return(fm)
  x <- x * (base - 2 * k / 3) / n
  x0 <- x0 * base / n
  put <- function(nm, v) if (nm %in% names(fm)) fm[[nm]] <<- v
  put("chisq", x); put("pvalue", stats::pchisq(x, df, lower.tail = FALSE))
  put("rmsea", sqrt(max(0, (x - df) / (df * n))))
  # IC del RMSEA: parámetros de no centralidad cuyos cuantiles .95 y .05 son x.
  lambda <- function(prob) {
    f <- function(l) stats::pchisq(x, df, l) - prob
    if (f(0) < 0) return(0)
    tryCatch(stats::uniroot(f, c(0, max(10 * x, 100)), extendInt = "downX", tol = 1e-8)$root, error = function(e) NA_real_)
  }
  put("rmsea.ci.lower", sqrt(lambda(.95) / (df * n))); put("rmsea.ci.upper", sqrt(lambda(.05) / (df * n)))
  if (!anyNA(c(x0, df0))) {
    d <- max(0, x - df); d0 <- max(0, x0 - df0)
    put("cfi", if (max(d, d0) == 0) 1 else 1 - d / max(d, d0))
    put("tli", (x0 / df0 - x / df) / (x0 / df0 - 1))
    put("nfi", 1 - x / x0); put("pnfi", df / df0 * (1 - x / x0)); put("rfi", 1 - (x / df) / (x0 / df0)); put("ifi", (x0 - x) / (x0 - df))
  }
  fm
}

# Tabla de ajuste ancha: una fila por modelo (p. ej., el AFE y el AFC del
# ECFA) y una columna por índice; los IC, en la misma celda.
fa_fit_table <- function(fit_rows, options, robust, model, fit, s, lang) {
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) if (is.na(x)) "\u2014" else format_number(x, d, lang, leading_zero = lead)
  ci_txt <- function(lo, hi) if (is.na(lo) || is.na(hi)) "" else paste0(" ", format_ci(lo, hi, s$decimals + 1, lang, leading_zero = FALSE))
  cols <- list(res_col("model", T("Modelo", "Model"), "text"))
  add_col <- function(name, title, fmt = "text") cols[[length(cols) + 1]] <<- res_col(name, title, fmt)
  rows <- list(); raw <- list(); report <- character(0); notes <- character(0)
  us_truncated <- FALSE
  for (r in seq_along(fit_rows)) {
    fm <- fit_rows[[r]]$fm
    g <- function(nm) if (nm %in% names(fm)) unname(fm[[nm]]) else NA_real_
    use_robust <- robust && (model == "reg" || !identical(options$fit_version, "scaled"))
    pick <- function(base) { v <- if (use_robust) g(paste0(base, ".robust")) else NA; if (is.na(v) && robust) v <- g(paste0(base, ".scaled")); if (is.na(v)) v <- g(base); v }
    row <- list(model = fit_rows[[r]]$label); rv <- list(model = fit_rows[[r]]$label)
    chisq <- if (robust) g("chisq.scaled") else g("chisq"); df <- g("df"); pv <- if (robust) g("pvalue.scaled") else g("pvalue")
    if (isTRUE(options$fit)) {
      rm_suffix <- if (use_robust && !is.na(g("rmsea.robust"))) ".robust" else if (robust) ".scaled" else ""
      rmsea <- g(paste0("rmsea", rm_suffix))
      row <- c(row, list(chisq = fnum(chisq), df = fnum(df, 0), p = if (is.na(pv)) "\u2014" else format_p(pv, s$p_decimals, lang),
                         cfi = fnum(pick("cfi"), lead = FALSE), tli = fnum(pick("tli"), lead = FALSE),
                         rmsea = paste0(fnum(rmsea, s$decimals + 1, FALSE), ci_txt(g(paste0("rmsea.ci.lower", rm_suffix)), g(paste0("rmsea.ci.upper", rm_suffix)))),
                         srmr = fnum(g("srmr"), s$decimals + 1, FALSE)))
      rv <- c(rv, list(chisq = chisq, df = df, p = pv, cfi = pick("cfi"), tli = pick("tli"), rmsea = rmsea, srmr = g("srmr")))
      if (r == length(fit_rows))
        report <- c(report, paste0("\u03c7\u00b2(", format_number(df, 0, lang), ") = ", fnum(chisq), ", *p* ", p_text(pv, s), ", CFI = ", fnum(pick("cfi"), lead = FALSE),
                                   ", TLI = ", fnum(pick("tli"), lead = FALSE), ", RMSEA = ", fnum(rmsea, s$decimals + 1, FALSE),
                                   ", SRMR = ", fnum(g("srmr"), s$decimals + 1, FALSE), "."))
    }
    if (isTRUE(options$usrmr) && model != "reg") {
      us <- NULL
      if (r == length(fit_rows) && !is.null(fit)) us <- tryCatch(lavaan::lavResiduals(fit)$summary, error = function(e) NULL)
      if (!is.null(us)) {
        u <- us[, 1]; names(u) <- rownames(us)
        est <- max(0, u[["usrmr"]]); lo <- u[["usrmr.ci.lower"]]; hi <- u[["usrmr.ci.upper"]]
        if (u[["usrmr"]] <= 0 || (!is.na(lo) && lo < 0)) us_truncated <- TRUE
        row$usrmr <- paste0(fnum(est, s$decimals + 1, FALSE), ci_txt(max(0, lo), max(0, hi)))
        rv$usrmr <- est
        notes <- c(notes, T(sprintf("SRMR insesgado (Maydeu-Olivares, 2017), con IC 90 %%; contraste de ajuste aproximado (H~0~: SRMR \u2264 %s): *p* %s.",
                                    format_number(.05, 2, lang, leading_zero = FALSE), p_text(u[["usrmr.closefit.pvalue"]], s)),
                            sprintf("Unbiased SRMR (Maydeu-Olivares, 2017), with 90%% CI; close-fit test (H~0~: SRMR \u2264 %s): *p* %s.",
                                    format_number(.05, 2, lang, leading_zero = FALSE), p_text(u[["usrmr.closefit.pvalue"]], s))))
      } else row$usrmr <- "\u2014"
    }
    if (isTRUE(options$fit_trad) && model != "reg") {
      row$gfi <- fnum(g("gfi_lisrel"), lead = FALSE); row$agfi <- fnum(g("agfi_lisrel"), lead = FALSE)
      for (ix in c("nfi", "ifi", "rfi", "pnfi")) row[[ix]] <- fnum(if (robust && !is.na(g(paste0(ix, ".scaled")))) g(paste0(ix, ".scaled")) else g(ix), lead = FALSE)
      row$pgfi <- fnum(g("pgfi"), lead = FALSE)
      rv$gfi <- g("gfi_lisrel")
    }
    if (isTRUE(options$fit_info)) {
      row$aic <- fnum(g("aic")); row$bic <- fnum(g("bic"))
      if (model != "reg") row$bic2 <- fnum(g("bic2"))
      rv$aic <- g("aic"); rv$bic <- g("bic")
    }
    rows[[r]] <- row; raw[[r]] <- rv
  }
  if (isTRUE(options$fit)) {
    add_col("chisq", if (robust) T("\u03c7\u00b2 (escalado)", "\u03c7\u00b2 (scaled)") else "\u03c7\u00b2"); add_col("df", T("*gl*", "*df*")); add_col("p", "*p*")
    add_col("cfi", "CFI"); add_col("tli", "TLI"); add_col("rmsea", T("RMSEA [IC 90 %]", "RMSEA [90% CI]")); add_col("srmr", "SRMR")
  }
  if (isTRUE(options$usrmr) && model != "reg") add_col("usrmr", T("SRMR insesgado [IC 90 %]", "Unbiased SRMR [90% CI]"))
  if (isTRUE(options$fit_trad) && model != "reg") for (ix in c("gfi", "agfi", "nfi", "ifi", "rfi", "pnfi", "pgfi")) add_col(ix, toupper(ix))
  if (isTRUE(options$fit_info)) {
    add_col("aic", "AIC"); add_col("bic", "BIC")
    if (model != "reg") add_col("bic2", T("BIC ajustado", "Adjusted BIC"))
  }
  keys <- vapply(cols, `[[`, "", "name")
  tab <- do.call(rbind, lapply(rows, function(r) {
    as.data.frame(stats::setNames(lapply(keys, function(k) if (is.null(r[[k]])) "" else r[[k]]), keys), stringsAsFactors = FALSE)
  }))
  # Las filas pueden no tener los mismos valores (p. ej., el SRMR insesgado solo se calcula
  # para el último modelo del AFEC): se completan con NA antes de unirlas.
  vkeys <- unique(unlist(lapply(raw, names)))
  attr(tab, "values") <- do.call(rbind, lapply(raw, function(r) {
    as.data.frame(stats::setNames(lapply(vkeys, function(k) if (is.null(r[[k]])) NA else r[[k]]), vkeys), stringsAsFactors = FALSE)
  }))
  if (length(fit_rows) == 1 && model != "ecfa") cols <- cols[-1]
  notes <- c(if (robust && model != "reg") {
               if (identical(options$fit_version, "scaled")) T("Con correcciones robustas; CFI, TLI y RMSEA, escalados.", "With robust corrections; CFI, TLI and RMSEA are scaled.")
               else T("Con correcciones robustas (escaladas o robustas, seg\u00fan el \u00edndice).", "With robust corrections (scaled or robust, depending on the index).")
             },
             notes,
             if (us_truncated) T(paste("El SRMR insesgado no puede ser negativo: la estimaci\u00f3n y los l\u00edmites del IC se truncan en 0.",
                                       "Un valor de 0 indica que los residuos no superan lo esperable por el error muestral."),
                                 paste("The unbiased SRMR cannot be negative: the estimate and the CI limits are truncated at 0.",
                                       "A value of 0 means that the residuals are no larger than expected from sampling error.")),
             if (isTRUE(options$fit_trad) && model != "reg") T("GFI y AGFI como en LISREL.", "GFI and AGFI as in LISREL."),
             if (isTRUE(options$fit_info) && model != "reg" && all(vapply(raw, function(r) is.na(if (is.null(r$aic)) NA else r$aic), TRUE)))
               T("AIC y BIC solo con ML y MLR.", "AIC and BIC only with ML and MLR."),
             if (model == "reg" && robust) T(paste("Correcci\u00f3n robusta de la soluci\u00f3n elegida: Yuan-Bentler o Satorra-Bentler (MLR), Satorra-Bentler (ULSM, WLSM)",
                                                   "o escalada y desplazada (ULSMV, WLSMV); la soluci\u00f3n se eligi\u00f3 con los mismos datos."),
                                             paste("Robust correction of the chosen solution: Yuan-Bentler or Satorra-Bentler (MLR), Satorra-Bentler (ULSM, WLSM)",
                                                   "or scaled and shifted (ULSMV, WLSMV); the solution was chosen with the same data.")),
             if (model == "reg") T(paste("Ajuste de la soluci\u00f3n penalizada (\u03c7\u00b2 = *N* \u00d7 funci\u00f3n de ajuste; con ULS y DWLS, sin corregir no sigue una \u03c7\u00b2); los *gl* cuentan solo las cargas cruzadas distintas de 0.",
                                         "AIC = \u03c7\u00b2 + 2*q* y BIC = \u03c7\u00b2 + *q* ln *N* (difieren de los de lavaan en una constante)."),
                                   paste("Fit of the penalized solution (\u03c7\u00b2 = *N* \u00d7 fit function; with ULS and DWLS, uncorrected, it does not follow a \u03c7\u00b2); the *df* count only the nonzero cross-loadings.",
                                         "AIC = \u03c7\u00b2 + 2*q* and BIC = \u03c7\u00b2 + *q* ln *N* (they differ from lavaan's by a constant).")))
  list(table = result_table(tab, cols, title = T("Ajuste del modelo", "Model fit"), notes = notes), report = report)
}

# Trayectoria de las cargas cruzadas del regularizado, de la menor
# penalización (posición 0) a la mayor (100, el AFC).
reg_path_plot <- function(path, idx, factor_names, items, lang) {
  T <- function(es, en) if (lang == "es") es else en
  nl <- length(path$lambda)
  pen <- which(!path$layout$main)
  pos <- round(100 * (nl - seq_len(nl)) / (nl - 1))
  vals <- vapply(path$solutions, function(sl) reg_standardize(sl)$L[pen], numeric(length(pen)))
  vals <- matrix(vals, nrow = length(pen))
  ever <- rowSums(vals != 0) > 0
  if (!any(ever)) ever[] <- TRUE
  p <- nrow(path$layout$main)
  lab <- paste0(items[(pen - 1) %% p + 1], " \u2192 ", factor_names[(pen - 1) %/% p + 1])
  d <- data.frame(pos = rep(pos, each = sum(ever)), value = as.vector(vals[ever, , drop = FALSE]),
                  param = rep(lab[ever], times = nl))
  pl <- ggplot2::ggplot(d, ggplot2::aes(x = .data$pos, y = .data$value, group = .data$param)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70") +
    ggplot2::geom_vline(xintercept = pos[idx], linetype = "dashed", colour = "grey35") +
    ggplot2::geom_line(colour = "grey25", linewidth = .5) +
    ggplot2::scale_x_continuous(breaks = c(0, 25, 50, 75, 100),
                                labels = c(T("0 (AFE)", "0 (EFA)"), "25", "50", "75", T("100 (AFC)", "100 (CFA)"))) +
    ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
    ggplot2::labs(x = T("Penalizaci\u00f3n (posici\u00f3n)", "Penalty (position)"), y = T("Carga cruzada estandarizada", "Standardized cross-loading")) +
    theme_apa()
  result_plot(pl, title = T("Trayectoria de las cargas cruzadas", "Cross-loading path"), width = 6, height = 4,
              note = T("Cada l\u00ednea es una carga cruzada que llega a ser distinta de 0. L\u00ednea discontinua: soluci\u00f3n elegida.",
                       "Each line is a cross-loading that becomes nonzero. Dashed line: chosen solution."))
}
