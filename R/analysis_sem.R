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
  no_syntax <- function(v) !sem_uses_syntax(v)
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
                      measures = c("continuous", "ordinal", "nominal"), required = FALSE,
                      help = L(paste("Variables que entran en el modelo estructural tal cual, sin variable latente (*path analysis*).",
                                     "Las nominales entran como variables ficticias y no pueden recibir efectos (solo pueden ser predictoras o moderadoras)."),
                               paste("Variables that enter the structural model as they are, without a latent variable (path analysis).",
                                     "Nominal variables enter as dummy variables and cannot receive effects (they can only be predictors or moderators)."))),
        opt_variables("group", L("Grupos (multigrupo)", "Groups (multigroup)"), measures = c("nominal", "ordinal"), multiple = FALSE,
                      required = FALSE, help = L("Con una variable de grupos, el modelo se estima en cada grupo y se comparan sus efectos.",
                                                 "With a grouping variable, the model is fitted in each group and its effects are compared."))),
      opt_section("initial",
        opt_choice("estimator", L("Estimador", "Estimator"),
                   list(auto = L("Autom\u00e1tico", "Automatic"), ML = "ML", MLR = "MLR", ULSMV = "ULSMV", WLSMV = "WLSMV"),
                   help = L("Autom\u00e1tico: ML; ULSMV (correlaciones polic\u00f3ricas) si alg\u00fan indicador u otra variable es ordinal.",
                            "Automatic: ML; ULSMV (polychoric correlations) if any indicator or other variable is ordinal.")),
        opt_choice("missing", L("Valores perdidos", "Missing values"),
                   list(listwise = L("Excluir casos con alg\u00fan valor perdido", "Exclude cases with any missing value"),
                        fiml = L("M\u00e1xima verosimilitud con informaci\u00f3n completa (ML y MLR)", "Full-information maximum likelihood (ML and MLR)"))),
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("custom", label = L("Modelo de medida", "Measurement model"), show_if = function(v) !sem_uses_syntax(v),
        opt_import("import_af", L("Importar de un An\u00e1lisis factorial\u2026", "Import from a Factor analysis\u2026"),
                   help = L("Copia las variables latentes, sus indicadores, las correlaciones entre errores y el estimador. Es una copia: si despu\u00e9s cambia el An\u00e1lisis factorial, este modelo no cambia.",
                            "Copies the latent variables, their indicators, the error correlations and the estimator. It is a copy: if the Factor analysis changes later, this model does not.")),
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
        opt_number("single_rel", L("Fiabilidad de los indicadores \u00fanicos", "Reliability of single indicators"), NA, min = 0.01, max = 1, step = 0.01,
                   show_if = function(v) any(vapply(v$factors %||% list(), function(f) length(f$items) == 1, TRUE)),
                   help = L(paste("Para las variables latentes con un solo indicador. En blanco, la varianza de error del indicador se fija en 0",
                                  "(como lavaan); con una fiabilidad (p. ej., su \u03b1), en (1 \u2212 fiabilidad) \u00d7 su varianza."),
                            paste("For latent variables with a single indicator. Blank: the error variance of the indicator is fixed at 0",
                                  "(as in lavaan); with a reliability (e.g., its \u03b1), at (1 \u2212 reliability) \u00d7 its variance."))),
        opt_choice("latent_scale", L("Escala de las variables latentes", "Scale of the latent variables"),
                   list(var = L("Varianza fijada en 1", "Variance fixed at 1"),
                        first = L("Primera carga fijada en 1", "First loading fixed at 1")),
                   help = L(paste("El ajuste y los resultados estandarizados son los mismos con las dos opciones. Con la varianza fijada en 1, todas las cargas",
                                  "tienen *ET* y *p*; en las latentes que reciben efectos, se fija la varianza residual."),
                            paste("The fit and the standardized results are the same with both options. With the variance fixed at 1, all the loadings",
                                  "have a *SE* and *p*; in latent variables that receive effects, the residual variance is fixed.")))),
      opt_section("custom", label = L("Modelo estructural", "Structural model"),
        opt_pick("exogenous", L("Ex\u00f3genas (no reciben efectos)", "Exogenous (do not receive effects)"),
                 of = c("factors", "observed", "endogenous"), choices = role_choices("exogenous"),
                 placeholder = L("Variables latentes u observadas\u2026", "Latent or observed variables\u2026"), show_if = no_syntax),
        opt_pick("endogenous", L("End\u00f3genas (reciben efectos)", "Endogenous (receive effects)"),
                 of = c("factors", "observed", "exogenous"), choices = role_choices("endogenous"),
                 placeholder = L("Variables latentes u observadas\u2026", "Latent or observed variables\u2026"),
                 help = L(paste("Las cajas dan el papel de partida. Una ex\u00f3gena que recibe un efecto pasa a ser end\u00f3gena, y una end\u00f3gena",
                                "que adem\u00e1s produce efectos act\u00faa como mediadora; el diagrama las coloca seg\u00fan los efectos."),
                          paste("The boxes give the starting role. An exogenous variable that receives an effect becomes endogenous, and an endogenous",
                                "variable that also produces effects acts as a mediator; the diagram places them according to the effects.")),
                 show_if = no_syntax),
        opt_paths("paths", L("Efectos y covarianzas", "Effects and covariances"),
                  of = c("exogenous", "endogenous", "group"),
                  help = L(paste("Elige uno o varios or\u00edgenes y destinos y pulsa A\u00f1adir. Tambi\u00e9n se a\u00f1aden arrastrando de una variable",
                                 "a otra en el diagrama. Las covarianzas entre las ex\u00f3genas est\u00e1n por defecto; se quitan con \u00d7 o con Correlacionar en el diagrama."),
                           paste("Choose one or more sources and targets and press Add. They can also be added by dragging from one",
                                 "variable to another in the diagram. The covariances among the exogenous variables are there by default; remove them with \u00d7 or with Correlate in the diagram.")),
                  show_if = no_syntax),
        opt_equalities("equalities", L("Igualdades", "Equalities"),
                       of = c("paths", "factors", "error_cors", "exogenous", "endogenous", "observed", "group"),
                       help = L("Marca varios par\u00e1metros del mismo tipo y pulsa Igualar: se estiman iguales (sin estandarizar). Los filtros muestran solo un tipo.",
                                "Select several parameters of the same type and press Equal: they are estimated as equal (unstandardized). The filters show only one type."),
                       show_if = no_syntax),
        # Covarianzas entre las exógenas: siempre libres por defecto; se quitan
        # una a una (proyectos anteriores: ver resolve_options()).
        opt_checkbox("exo_cov", L("Covarianzas libres entre las ex\u00f3genas", "Free covariances among the exogenous variables"), TRUE,
                     show_if = function(v) FALSE),
        opt_checkbox("center", L("Centrar en la media las variables observadas de las interacciones", "Mean-center the observed variables of the interactions"), TRUE,
                     help = L("Las variables ficticias de las categ\u00f3ricas no se centran: el efecto de la otra variable es el de la categor\u00eda de referencia.",
                              "The dummy variables of categorical variables are not centered: the effect of the other variable is that of the reference category."),
                     show_if = function(v) no_syntax(v) && sem_has_int(v)),
        opt_checkbox("ord_categorical", L("Ordinales ex\u00f3genas como categ\u00f3ricas", "Exogenous ordinal variables as categorical"), FALSE,
                     help = L("Con variables ficticias (una por categor\u00eda, salvo la de referencia). Si no, las variables ordinales ex\u00f3genas del modelo estructural entran como cuantitativas (con sus c\u00f3digos).",
                              "With dummy variables (one per category, except the reference one). Otherwise, the exogenous ordinal variables of the structural model enter as quantitative (with their codes)."),
                     show_if = function(v) no_syntax(v) && length(v$observed) > 0),
        opt_checkbox("show_items", L("Mostrar los indicadores en el diagrama", "Show the indicators in the diagram"), TRUE),
        opt_choice("reference", L("Categor\u00eda de referencia de las variables categ\u00f3ricas", "Reference category of the categorical variables"),
                   list(first = L("Primera", "First"), last = L("\u00daltima", "Last")),
                   show_if = function(v) no_syntax(v) && length(v$observed) > 0),
        opt_action("to_syntax", L("Pasar a sintaxis de lavaan", "Switch to lavaan syntax"), action = "sem_to_syntax",
                   help = L("Escribe el modelo del constructor en sintaxis de lavaan, para retocarlo a mano.",
                            "Writes the model of the builder in lavaan syntax, to edit it by hand."), show_if = no_syntax),
        opt_action("to_builder", L("Volver al constructor de COMET", "Back to the COMET builder"), action = "sem_to_builder",
                   help = L("Quita la sintaxis y recupera el modelo como estaba en el constructor (sin los cambios hechos en la sintaxis). Con Deshacer se vuelve a la sintaxis.",
                            "Removes the syntax and brings back the model as it was in the builder (without the changes made in the syntax). Undo returns to the syntax."),
                   show_if = sem_uses_syntax),
        opt_text("syntax", L("Sintaxis de lavaan", "lavaan syntax"), rows = 5,
                 placeholder = L("F1 =~ item1 + item2 + item3\nY ~ F1 + edad", "F1 =~ item1 + item2 + item3\nY ~ F1 + age"),
                 help = L(paste("Si se escribe, sustituye al constructor (que se oculta, pero conserva lo que ten\u00eda: vuelve con \u00abVolver al constructor de COMET\u00bb).",
                                "Usa los nombres de las variables. Los papeles se deducen de los efectos. Se aplica al salir del cuadro o con Ctrl + Intro."),
                          paste("If written, it replaces the builder (which is hidden but keeps its contents: \u00abBack to the COMET builder\u00bb brings it back).",
                                "Use the variable names. The roles are deduced from the effects. It is applied on leaving the box or with Ctrl + Enter."))),
        opt_estimate("estimate", L("Estimar", "Estimate"))),
      opt_section("custom", label = L("Multigrupo", "Multigroup"), show_if = function(v) length(v$group) > 0,
        opt_checkbox("invariance", L("Invarianza de medida (paso a paso)", "Measurement invariance (step by step)"), TRUE,
                     help = L("Con el modelo de medida (las latentes y sus indicadores), como en el An\u00e1lisis factorial.",
                              "With the measurement model (the latent variables and their indicators), as in Factor analysis.")),
        opt_group(L("Pasos (cada uno a\u00f1ade igualdades al anterior)", "Steps (each adds equalities to the previous one)"),
                  show_if = function(v) isTRUE(v$invariance),
          opt_checkbox("inv_metric", L("M\u00e9trica (cargas)", "Metric (loadings)"), TRUE),
          opt_checkbox("inv_scalar", L("Escalar (interceptos o umbrales)", "Scalar (intercepts or thresholds)"), TRUE),
          opt_checkbox("inv_strict", L("Estricta (varianzas residuales)", "Strict (residual variances)"), FALSE)),
        opt_choice("inv_criteria", L("Criterios", "Criteria"),
                   list(chen = L("Chen (2007): \u0394CFI, \u0394RMSEA y \u0394SRMR", "Chen (2007): \u0394CFI, \u0394RMSEA and \u0394SRMR"),
                        cheung = L("Cheung y Rensvold (2002): \u0394CFI", "Cheung and Rensvold (2002): \u0394CFI")),
                   show_if = function(v) isTRUE(v$invariance)),
        opt_pick("inv_free", L("Liberar par\u00e1metros (invarianza parcial)", "Free parameters (partial invariance)"), of = "items",
                 choices = function(values) inv_free_choices(as.character(values$items)),
                 placeholder = L("Cargas, interceptos o residuos\u2026", "Loadings, intercepts or residuals\u2026"),
                 help = L("\u03bb: carga; \u03bd/\u03c4: intercepto (o umbrales); \u03b8: varianza residual. Se liberan en todos los grupos, tambi\u00e9n en el modelo final.",
                          "\u03bb: loading; \u03bd/\u03c4: intercept (or thresholds); \u03b8: residual variance. They are freed in all groups, also in the final model.")),
        opt_choice("inv_level", L("Igualdades del modelo final entre grupos", "Equalities of the final model across groups"),
                   list(scalar = L("Escalar: cargas e interceptos", "Scalar: loadings and intercepts"),
                        metric = L("M\u00e9trica: cargas", "Metric: loadings"),
                        configural = L("Configural: ninguna", "Configural: none"),
                        strict = L("Estricta: cargas, interceptos y residuos", "Strict: loadings, intercepts and residuals")),
                   help = L("El nivel de invarianza de medida sobre el que se comparan los efectos estructurales.",
                            "The level of measurement invariance on which the structural effects are compared.")),
        opt_group(L("Resultados del multigrupo", "Multigroup results"),
          opt_checkbox("struct_compare", L("Comparaci\u00f3n de los efectos entre grupos", "Comparison of the effects across groups"), TRUE),
          opt_checkbox("inv_score", L("Par\u00e1metros que m\u00e1s mejoran el ajuste al liberarlos", "Parameters whose release most improves fit"), FALSE,
                       show_if = function(v) isTRUE(v$invariance)),
          opt_checkbox("inv_means", L("Medias y varianzas latentes", "Latent means and variances"), TRUE, show_if = function(v) isTRUE(v$invariance)),
          opt_checkbox("inv_dmacs", L("dMACS (tama\u00f1o del efecto de la no invarianza)", "dMACS (effect size of non-invariance)"), FALSE,
                       show_if = function(v) isTRUE(v$invariance)),
          opt_checkbox("inv_by_group", L("Cargas en cada grupo (modelo configural)", "Loadings in each group (configural model)"), FALSE,
                       show_if = function(v) isTRUE(v$invariance)))),
      opt_section("custom", label = L("Resultados", "Results"),
        opt_group(L("Ajuste", "Fit"),
          opt_checkbox("fit", L("\u00cdndices de ajuste (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)", "Fit indices (\u03c7\u00b2, CFI, TLI, RMSEA, SRMR)"), TRUE),
          opt_checkbox("usrmr", L("SRMR insesgado (con IC)", "Unbiased SRMR (with CI)"), FALSE),
          opt_checkbox("fit_trad", L("\u00cdndices tradicionales (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)", "Traditional indices (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI)"), FALSE),
          opt_checkbox("fit_info", L("AIC y BIC", "AIC and BIC"), FALSE),
          opt_checkbox("mod_indices", L("\u00cdndices de modificaci\u00f3n", "Modification indices"), FALSE),
          opt_number("mi_min", L("Mostrar los \u00edndices de modificaci\u00f3n mayores o iguales que", "Show modification indices greater than or equal to"), 10.83,
                     min = 0, step = .01, help = L("10.83: \u03c7\u00b2 con 1 *gl* para *p* = .001.", "10.83: \u03c7\u00b2 with 1 *df* for *p* = .001."),
                     show_if = function(v) isTRUE(v$mod_indices))),
        opt_group(L("Estimaciones", "Estimates"),
          opt_checkbox("measurement", L("Modelo de medida (cargas)", "Measurement model (loadings)"), TRUE),
          opt_checkbox("reliability", L("Fiabilidad de las variables latentes (\u03c9)", "Reliability of the latent variables (\u03c9)"), TRUE),
          opt_checkbox("direct", L("Efectos directos", "Direct effects"), TRUE),
          opt_checkbox("r2", L("*R*\u00b2 de las variables end\u00f3genas", "*R*\u00b2 of the endogenous variables"), TRUE),
          opt_checkbox("indirect", L("Efectos indirectos y totales", "Indirect and total effects"), TRUE),
          opt_checkbox("plot_slopes", L("Gr\u00e1fico de pendientes simples", "Simple slopes plot"), FALSE, show_if = function(v) sem_has_int(v)),
          opt_checkbox("covariances", L("Covarianzas y varianzas residuales", "Covariances and residual variances"), FALSE),
          opt_checkbox("syntax_out", L("Sintaxis de lavaan", "lavaan syntax"), FALSE)),
        opt_group(L("Diagrama", "Diagram"),
        opt_choice("diagram_coef", L("Coeficientes en el diagrama", "Coefficients in the diagram"),
                   list(std = L("Estandarizados", "Standardized"), unstd = L("Sin estandarizar", "Unstandardized"),
                        none = L("Ninguno", "None"))),
        opt_choice("diagram_exo", L("Covarianzas entre las ex\u00f3genas en el diagrama", "Covariances among the exogenous variables in the diagram"),
                   list(faint = L("Tenues", "Faint"), normal = L("Normales", "Normal"), none = L("Sin dibujar", "Not drawn")),
                   help = L("Solo cambia el dibujo: el modelo y las estimaciones son los mismos.",
                            "It only changes the drawing: the model and the estimates are the same.")))),
      opt_section("advanced",
        opt_checkbox("boot", L("IC *bootstrap* de los efectos indirectos", "Bootstrap CIs of the indirect effects"), FALSE,
                     help = L("Si hay efectos indirectos, los IC de todos los efectos se calculan por *bootstrap*.",
                              "If there are indirect effects, the CIs of all effects are computed by bootstrap.")),
        opt_number("n_boot", L("R\u00e9plicas *bootstrap*", "Bootstrap replicates"), 1000, min = 100, max = 20000, step = 100,
                   show_if = function(v) isTRUE(v$boot)),
        opt_choice("boot_type", L("Tipo de IC *bootstrap*", "Type of bootstrap CI"),
                   list(perc = L("Percentil", "Percentile"), bca = L("BCa (corregido por sesgo)", "BCa (bias-corrected)")),
                   show_if = function(v) isTRUE(v$boot)),
        opt_choice("indirect_ci", L("IC de los efectos indirectos sin *bootstrap*", "CIs of the indirect effects without bootstrap"),
                   list(mc = L("Monte Carlo", "Monte Carlo"), delta = L("M\u00e9todo delta (sim\u00e9trico)", "Delta method (symmetric)")),
                   show_if = function(v) !isTRUE(v$boot),
                   help = L(paste("Monte Carlo: se simulan los par\u00e1metros con su distribuci\u00f3n normal estimada y se calcula el efecto en cada",
                                  "simulaci\u00f3n; el IC es asim\u00e9trico, como el del producto de efectos, y no hace falta reestimar el modelo",
                                  "(Preacher y Selig, 2012)."),
                                  paste("Monte Carlo: the parameters are simulated from their estimated normal distribution and the effect is computed",
                                  "in each simulation; the CI is asymmetric, like that of a product of effects, and the model is not re-estimated",
                                  "(Preacher & Selig, 2012)."))),
        opt_number("n_mc", L("Simulaciones de Monte Carlo", "Monte Carlo simulations"), 20000, min = 1000, max = 1e6, step = 1000,
                   show_if = function(v) !isTRUE(v$boot) && !identical(v$indirect_ci, "delta")),
        opt_number("seed", L("Semilla", "Seed"), 1234, min = 1, max = 1e9, step = 1,
                   show_if = function(v) isTRUE(v$boot) || !identical(v$indirect_ci, "delta")))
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
  syn <- NULL
  if (sem_uses_syntax(options)) {
    syn <- sem_from_syntax(options$syntax, names(data))
    if (!is.null(syn$error))
      return(results(error_message(T(paste("La sintaxis de lavaan no es v\u00e1lida o usa una variable que no est\u00e1 en los datos:", syn$error),
                                     paste("The lavaan syntax is not valid or uses a variable that is not in the data:", syn$error)))))
    spec <- syn$spec
  }
  spec$exo_cov <- isTRUE(options$exo_cov) || !is.null(syn)
  out <- list()
  latents <- spec$latents
  # Comprobaciones de la especificación.
  clash <- if (is.null(syn)) intersect(names(latents), names(data)) else character(0)
  if (length(clash))
    return(results(error_message(T(sprintf("La variable latente \u00ab%s\u00bb se llama como una variable de los datos: c\u00e1mbiale el nombre.", clash[1]),
                                   sprintf("The latent variable \u00ab%s\u00bb has the name of a variable in the data: rename it.", clash[1])))))
  if (!length(spec$vars)) {
    return(results(note(T(paste("Define las variables latentes en el modelo de medida (o elige variables observadas) y dale a cada variable",
                                "un papel en el modelo estructural: ex\u00f3gena o end\u00f3gena."),
                          paste("Define the latent variables in the measurement model (or choose observed variables) and give each variable",
                                "a role in the structural model: exogenous or endogenous.")))))
  }
  both <- intersect(spec$observed[spec$observed %in% spec$vars], unlist(latents[intersect(names(latents), spec$vars)]))
  if (length(both))
    return(results(error_message(T(sprintf("\u00ab%s\u00bb es a la vez indicador de una variable latente y variable observada del modelo estructural.", both[1]),
                                   sprintf("\u00ab%s\u00bb is both an indicator of a latent variable and an observed variable of the structural model.", both[1])))))
  # Variables categóricas: solo exógenas; entran como variables ficticias.
  spec_d <- spec
  if (is.null(syn)) {
    cats <- sem_categorical(options, data)
    bad_role <- intersect(names(cats), c(spec$roles$med, spec$roles$endo))
    if (length(bad_role))
      return(results(error_message(T(sprintf("\u00ab%s\u00bb es nominal: no puede recibir efectos (solo puede ser predictora o moderadora).", bad_role[1]),
                                     sprintf("\u00ab%s\u00bb is nominal: it cannot receive effects (it can only be a predictor or a moderator).", bad_role[1])))))
    if (length(options$group) && options$group[1] %in% intersect(names(cats), spec$vars))
      return(results(error_message(T(sprintf("\u00ab%s\u00bb no puede ser a la vez variable del modelo y variable de grupos.", options$group[1]),
                                     sprintf("\u00ab%s\u00bb cannot be both a variable of the model and the grouping variable.", options$group[1])))))
    spec <- sem_expand_categorical(spec, cats[intersect(names(cats), spec$vars)])
  }
  cyc <- sem_cycle(spec)
  if (!is.null(cyc))
    return(results(error_message(T(paste0("Los efectos forman un ciclo (", paste(cyc, collapse = " \u2192 "), "). Los modelos con ciclos (no recursivos) no est\u00e1n disponibles."),
                                   paste0("The effects form a cycle (", paste(cyc, collapse = " \u2192 "), "). Models with cycles (non-recursive) are not available.")))))
  al <- if (is.null(syn)) sem_aliases(spec) else syn$al
  sx <- if (is.null(syn)) sem_syntax(spec, al, options$latent_scale, spec$exo_cov) else syn$sx
  inv <- c(al$ov, al$lv); back <- sem_back(al)
  # Para el diagrama, cada ficticia vuelve a ser su variable categórica.
  back_d <- sem_back(al, spec$dummy_of)
  # Con sintaxis propia, la escala es la que escriba el usuario (por defecto en
  # lavaan, la primera carga).
  scale <- if (is.null(syn)) options$latent_scale else "first"
  ident <- cached("sem_ident", list(sx$syntax, scale), sem_identification(sx$syntax, scale))
  # Parámetros no identificados: claves del diagrama y descripciones.
  bad <- character(0); bad_nodes <- character(0); bad_txt <- character(0)
  if (!is.null(ident) && nrow(ident$bad)) {
    for (r in seq_len(nrow(ident$bad))) {
      l <- back_d[ident$bad$lhs[r]]; h <- back_d[ident$bad$rhs[r]]; op <- ident$bad$op[r]
      if (is.na(l) || is.na(h)) { bad_txt <- c(bad_txt, paste(ident$bad$lhs[r], op, ident$bad$rhs[r])); next }
      l <- unname(l); h <- unname(h)
      if (op == "=~") { bad <- c(bad, paste0("load:", l, ">", h)); bad_txt <- c(bad_txt, T(paste0("carga de ", h, " en ", l), paste0("loading of ", h, " on ", l))) }
      else if (op == "~") { bad <- c(bad, paste0("reg:", h, ">", l)); bad_txt <- c(bad_txt, paste0(h, " \u2192 ", l)) }
      else if (l == h) { bad_nodes <- c(bad_nodes, l); bad_txt <- c(bad_txt, T(paste0("varianza de ", l), paste0("variance of ", l))) }
      else { bad <- c(bad, paste0("cov:", paste(sort(c(l, h)), collapse = "|"))); bad_txt <- c(bad_txt, paste0(l, " \u2194 ", h)) }
    }
    bad_nodes <- intersect(bad_nodes, spec_d$vars)
  }
  identified <- is.null(ident) || isTRUE(ident$identified)
  estimated <- identical(options$estimate, sem_key(ctx$raw_options %||% options)) && identified

  est <- NULL
  if (estimated) {
    est <- sem_estimate(data, options, spec, al, sx, ctx)
    if (!is.null(est$error)) return(results(error_message(est$error)))
  }
  # Diagrama (uno por grupo, con sus coeficientes, si hay varios).
  G <- if (is.null(est)) 1 else est$G %||% 1
  coef_of_group <- function(g) {
    coef <- list(); r2 <- list()
    if (is.null(est) || options$diagram_coef == "none") return(list(coef = coef, r2 = r2))
    pe <- est$pe
    if (!is.null(pe$group) && G > 1) pe <- pe[pe$group == g, , drop = FALSE]
    stars <- function(p) if (is.na(p)) "" else if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
    val <- function(r) {
      x <- if (options$diagram_coef == "std") pe$std.all[r] else pe$est[r]
      paste0(fnum(x, s$decimals, lead = options$diagram_coef != "std"), stars(pe$pvalue[r]))
    }
    for (r in seq_len(nrow(pe))) {
      op <- pe$op[r]; l <- back_d[pe$lhs[r]]; h <- back_d[pe$rhs[r]]
      if (is.na(l) || (op != ":=" && is.na(h))) next
      # Varias ficticias de una categórica en un mismo efecto: sus valores juntos.
      put <- function(key, x) coef[[key]] <<- if (is.null(coef[[key]])) x else paste(coef[[key]], x, sep = " / ")
      if (op == "=~") put(paste0("load:", l, ">", h), val(r))
      else if (op == "~") put(paste0("reg:", h, ">", l), val(r))
      else if (op == "~~" && l != h) put(paste0("cov:", paste(sort(c(l, h)), collapse = "|")), val(r))
    }
    rr <- if (G > 1) est$r2[[g]] else est$r2
    for (v in c(spec$roles$med, spec$roles$endo)) {
      a <- inv[[v]]
      x <- if (is.list(rr)) rr[[a]] else if (a %in% names(rr)) rr[[a]] else NULL
      if (!is.null(x)) r2[[v]] <- paste0("R\u00b2 = ", fnum(x, s$decimals, FALSE))
    }
    list(coef = coef, r2 = r2)
  }
  dias <- lapply(seq_len(G), function(g) { cg <- coef_of_group(g); sem_diagram(spec_d, isTRUE(options$show_items), cg$coef, cg$r2, bad, bad_nodes, lang,
                                                                     pos = ctx$raw_options[[".sem_pos"]] %||% list(), exo_draw = options$diagram_exo) })
  dia <- dias[[1]]
  # Variables con papel que no intervienen en ningún efecto: no entran en el modelo.
  # Las latentes siempre entran (modelo de medida); las exógenas, también por
  # sus covarianzas con otras exógenas (salvo que se hayan quitado todas).
  used <- unique(c(unlist(lapply(Filter(function(p) p$type != "nocov", spec_d$paths), function(p) c(p$from, p$to))), names(latents)))
  ex <- spec_d$roles$exo
  if (length(ex) > 1 && isTRUE(options$exo_cov)) {
    off <- vapply(spec_d$nocov %||% list(), function(k) paste(sort(k), collapse = "|"), "")
    for (v in ex) if (any(vapply(setdiff(ex, v), function(w) !paste(sort(c(v, w)), collapse = "|") %in% off, TRUE))) used <- c(used, v)
  }
  loose <- setdiff(spec_d$vars, used)
  loose_note <- if (length(loose)) T(sprintf("Sin ning\u00fan efecto ni covarianza (no entran en el modelo): %s.", paste(loose, collapse = ", ")),
                                     sprintf("Without any effect or covariance (they do not enter the model): %s.", paste(loose, collapse = ", ")))
  dia_note <- c(
    if (!is.null(ident)) T(sprintf("%d momentos (varianzas y covarianzas) y %d par\u00e1metros libres: %d grados de libertad.", ident$pstar, ident$q, ident$df),
                           sprintf("%d moments (variances and covariances) and %d free parameters: %d degrees of freedom.", ident$pstar, ident$q, ident$df)),
    if (identical(options$diagram_exo, "none") && isTRUE(dia$n_exo_cov > 0))
      T("El modelo incluye covarianzas entre las ex\u00f3genas que no se dibujan.", "The model includes covariances among the exogenous variables that are not drawn."),
    if (!is.null(est) && options$diagram_coef == "std") T("Coeficientes estandarizados.", "Standardized coefficients."),
    if (!is.null(est) && options$diagram_coef != "none")
      stars_note(lang))
  if (length(options$group) && is.null(est))
    dia_note[1] <- paste(dia_note[1], T("(en cada grupo).", "(in each group)."))
  for (g in seq_along(dias)) {
    d <- dias[[g]]
    if (is.null(d)) next
    ttl <- T("Diagrama del modelo", "Model diagram")
    if (G > 1) ttl <- paste0(ttl, ": ", est$groups[g])
    it <- result_plot(d$plot, title = ttl, note = paste(dia_note, collapse = " "), width = d$width, height = d$height, keep_aspect = TRUE)
    it$sem <- list(nodes = d$nodes, items = d$items, edges = d$edges, picks = d$picks, roles = spec_d$roles, wcm = d$wcm, hcm = d$hcm, exo = if (d$n_exo_cov > 0) options$diagram_exo, moved = length(ctx$raw_options[[".sem_pos"]]) > 0)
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
  out <- c(out, sem_output(est, spec, al, est$sx, options, ctx))
  res <- do.call(results, out)
  # Efectos indirectos relativos de una predictora categórica (Hayes y Preacher, 2014).
  if (length(spec$cat) && any(vapply(est$sx$defined, function(d) d$kind %in% c("indirect", "cat_cond_indirect", "cat_index_mm"), TRUE)))
    res$refs <- "hayes2014"
  res
}

# Estimación con lavaan (con caché: cambiar solo la salida no vuelve a estimar).
sem_estimate <- function(data, options, spec, al, sx, ctx) {
  lang <- ctx$lang
  T <- function(es, en) if (lang == "es") es else en
  ov <- names(al$ov)
  dummies <- names(spec$dummy_of)
  ov_data <- setdiff(ov, dummies)
  miss_vars <- setdiff(ov_data, names(data))
  if (length(miss_vars)) return(list(error = T(paste("Falta la variable", miss_vars[1]), paste("Missing variable", miss_vars[1]))))
  X <- as.data.frame(item_matrix(data, ov_data, ctx$dataset))
  names(X) <- al$ov[ov_data]
  # Variables categóricas: una ficticia (0/1) por categoría salvo la de referencia.
  for (v in names(spec$cat)) {
    cv <- spec$cat[[v]]
    for (m in seq_along(cv$others)) {
      x <- as.character(data[[v]])
      X[[al$ov[[cv$dummies[m]]]]] <- ifelse(is.na(x), NA_real_, as.numeric(x == cv$others[m]))
    }
  }
  # Ordinales: los indicadores y las mediadoras o endógenas observadas. Las
  # exógenas observadas son predictoras: entran con sus códigos (lavaan no
  # admite exógenas ordinales).
  exo_obs <- intersect(spec$roles$exo, spec$observed)
  ordinal <- ov_data[vapply(ov_data, function(v) is.factor(data[[v]]), TRUE)]
  exo_ord <- intersect(ordinal, exo_obs)
  ordinal <- setdiff(ordinal, exo_obs)
  estimator <- if (options$estimator == "auto") (if (length(ordinal)) "ULSMV" else "ML") else options$estimator
  categorical <- estimator %in% c("ULSMV", "WLSMV") && length(ordinal) > 0
  notes <- character(0)
  if (length(exo_ord))
    notes <- c(notes, T(sprintf("Las variables ordinales ex\u00f3genas (%s) entran como cuantitativas, con sus c\u00f3digos; tambi\u00e9n se pueden tratar como categ\u00f3ricas (modelo estructural).",
                                paste(exo_ord, collapse = ", ")),
                        sprintf("The exogenous ordinal variables (%s) enter as quantitative, with their codes; they can also be treated as categorical (structural model).",
                                paste(exo_ord, collapse = ", "))))
  if (length(ordinal) && !categorical)
    notes <- c(notes, T("Con este estimador, las variables ordinales se tratan como cuantitativas.",
                        "With this estimator, ordinal variables are treated as quantitative."))
  fiml <- options$missing == "fiml" && estimator %in% c("ML", "MLR") && !categorical
  if (options$missing == "fiml" && !fiml)
    notes <- c(notes, T("FIML solo est\u00e1 disponible con ML y MLR; se excluyen los casos con alg\u00fan valor perdido.",
                        "FIML is only available with ML and MLR; cases with any missing value are excluded."))
  keep <- if (fiml) rowSums(!is.na(X)) > 0 else stats::complete.cases(X)
  # Multigrupo: casos con grupo.
  gv <- as.character(options$group)
  G <- 1; groups <- NULL
  if (length(gv) && nzchar(gv[1]) && gv[1] %in% names(data)) {
    gr <- data[[gv[1]]]
    lv <- if (is.factor(gr)) levels(droplevels(gr[keep & !is.na(gr)])) else sort(unique(as.character(gr[keep & !is.na(gr)])))
    if (any(keep & is.na(gr))) notes <- c(notes, T(sprintf("Se excluyen %d casos sin grupo.", sum(keep & is.na(gr))),
                                                   sprintf("%d cases without a group are excluded.", sum(keep & is.na(gr)))))
    keep <- keep & !is.na(gr)
    if (length(lv) < 2) return(list(error = T("La variable de grupos necesita al menos dos grupos.", "The grouping variable needs at least two groups.")))
    X$.grp <- factor(as.character(gr), levels = lv)
    G <- length(lv); groups <- lv
  }
  X <- X[keep, , drop = FALSE]
  if (any(!keep)) notes <- c(notes, T(sprintf("Se excluyen %d casos.", sum(!keep)), sprintf("%d cases are excluded.", sum(!keep))))
  if (nrow(X) <= length(ov)) return(list(error = T("Hay menos casos que variables observadas.", "There are fewer cases than observed variables.")))
  for (v in names(spec$cat)) for (m in seq_along(spec$cat[[v]]$others)) {
    if (isTRUE(stats::var(X[[al$ov[[spec$cat[[v]]$dummies[m]]]]], na.rm = TRUE) == 0))
      return(list(error = T(sprintf("En los casos analizados, la categor\u00eda \u00ab%s\u00bb de \u00ab%s\u00bb no tiene casos (o los tiene todos).", spec$cat[[v]]$others[m], v),
                            sprintf("In the analyzed cases, the category \u00ab%s\u00bb of \u00ab%s\u00bb has no cases (or all of them).", spec$cat[[v]]$others[m], v))))
  }
  # Interacciones: observadas centradas (si se pide) y productos.
  mod_sd <- list(); cat_mean <- list()
  if (length(al$prod) && !isTRUE(spec$user_syntax)) {
    if (categorical) return(list(error = T("Las interacciones necesitan variables cuantitativas: usa ML o MLR.",
                                           "Interactions need quantitative variables: use ML or MLR.")))
    comps_obs <- unique(unlist(lapply(al$prod, function(pr) pr$vars[!pr$vars %in% names(spec$latents)])))
    # Las ficticias no se centran (el efecto principal es el de la categoría de
    # referencia); su media sirve en los productos latentes (doble centrado).
    for (v in intersect(comps_obs, dummies)) cat_mean[[v]] <- mean(X[[al$ov[[v]]]], na.rm = TRUE)
    comps_obs <- setdiff(comps_obs, dummies)
    if (isTRUE(options$center)) for (v in comps_obs) X[[al$ov[[v]]]] <- X[[al$ov[[v]]]] - mean(X[[al$ov[[v]]]], na.rm = TRUE)
    for (pr in al$prod) {
      if (!pr$latent) {
        X[[pr$alias]] <- X[[al$ov[[pr$pairs[1, 1]]]]] * X[[al$ov[[pr$pairs[1, 2]]]]]
      } else for (j in seq_along(pr$ind)) {
        # Doble centrado (Lin et al., 2010): componentes centrados y producto centrado.
        cx <- X[[al$ov[[pr$pairs[j, 1]]]]]; cw <- X[[al$ov[[pr$pairs[j, 2]]]]]
        q <- (cx - mean(cx, na.rm = TRUE)) * (cw - mean(cw, na.rm = TRUE))
        X[[pr$ind[j]]] <- q - mean(q, na.rm = TRUE)
      }
    }
    for (v in comps_obs) mod_sd[[v]] <- stats::sd(X[[al$ov[[v]]]], na.rm = TRUE)
  }
  if ((length(al$prod) || G > 1) && !isTRUE(spec$user_syntax))
    sx <- sem_syntax(spec, al, options$latent_scale, isTRUE(options$exo_cov), mod_sd = mod_sd, G = G, cat_mean = cat_mean,
                     lv_free = sem_lv_free(spec, options, G))
  # Latentes con un solo indicador: lavaan fija en 0 la varianza de error del
  # indicador (medición sin error). Con una fiabilidad conocida, se fija en
  # (1 - fiabilidad) x varianza del indicador (Hayduk y Littvay, 2012).
  single <- Filter(function(f) length(spec$latents[[f]]) == 1, names(al$lv))
  if (length(single) && !isTRUE(spec$user_syntax)) {
    rel <- suppressWarnings(as.numeric(options$single_rel))
    if (length(rel) == 1 && !is.na(rel) && rel > 0 && rel <= 1) {
      fixed <- character(0)
      for (f in single) {
        a <- al$ov[[spec$latents[[f]]]]
        v <- if (G > 1) vapply(levels(X$.grp), function(g) stats::var(X[[a]][X$.grp == g], na.rm = TRUE), 0)
             else stats::var(X[[a]], na.rm = TRUE)
        ev <- signif((1 - rel) * v, 8)
        sx$syntax <- paste0(sx$syntax, "\n", a, " ~~ ", if (G > 1) paste0("c(", paste(ev, collapse = ", "), ")") else ev, "*", a)
        fixed <- c(fixed, paste0(f, " (", spec$latents[[f]], ")"))
      }
      notes <- c(notes, T(sprintf("Latentes con un solo indicador: %s. Varianza de error del indicador fijada en (1 \u2212 %s) \u00d7 su varianza (fiabilidad indicada; Hayduk y Littvay, 2012).",
                                  paste(fixed, collapse = ", "), format_number(rel, 2, ctx$lang, leading_zero = FALSE)),
                          sprintf("Latent variables with a single indicator: %s. Error variance of the indicator fixed at (1 \u2212 %s) \u00d7 its variance (given reliability; Hayduk & Littvay, 2012).",
                                  paste(fixed, collapse = ", "), format_number(rel, 2, ctx$lang, leading_zero = FALSE))))
    } else {
      notes <- c(notes, T(sprintf(paste("Latentes con un solo indicador: %s. Como en lavaan, la varianza de error del indicador se fija en 0, es decir,",
                                        "se supone medido sin error, lo que sesga sus efectos hacia 0. Si se conoce su fiabilidad, ind\u00edcala en",
                                        "\u00abFiabilidad de los indicadores \u00fanicos\u00bb (Hayduk y Littvay, 2012)."), paste(single, collapse = ", ")),
                          sprintf(paste("Latent variables with a single indicator: %s. As in lavaan, the error variance of the indicator is fixed at 0,",
                                        "that is, it is assumed to be measured without error, which biases its effects towards 0. If its reliability is",
                                        "known, enter it in \u00abReliability of single indicators\u00bb (Hayduk & Littvay, 2012)."), paste(single, collapse = ", "))))
    }
  }
  boot <- isTRUE(options$boot) && length(sx$defined) > 0
  # Covarianzas entre latentes: solo las que escribe sem_syntax() (las dibujadas).
  args <- list(model = sx$syntax, data = X, estimator = estimator, auto.cov.y = FALSE, auto.cov.lv.x = FALSE,
               fixed.x = if (isTRUE(options$exo_cov) && !isTRUE(sx$free_x)) "default" else FALSE)
  if (identical(args$fixed.x, "default")) args$fixed.x <- NULL
  if (categorical) args$ordered <- al$ov[ordinal]
  if (fiml) args$missing <- "ml"
  # Multigrupo: igualdades del modelo de medida entre grupos (y parciales).
  items <- unique(unlist(spec$latents[names(al$lv)]))
  fac_of <- lapply(items, function(it) unname(al$lv[vapply(names(al$lv), function(f) it %in% spec$latents[[f]], TRUE)]))
  nthr <- vapply(items, function(it) if (categorical && it %in% ordinal) length(unique(stats::na.omit(X[[al$ov[[it]]]]))) - 1L else NA_integer_, 0L)
  if (G > 1) {
    args$group <- ".grp"
    # Sin group.label, lavaan numera los grupos por orden de aparición en los
    # datos; las tablas los rotulan por el orden de las categorías.
    args$group.label <- groups
    eqs <- switch(options$inv_level %||% "scalar", configural = character(0), metric = "loadings",
                  scalar = c("loadings", "intercepts"), strict = c("loadings", "intercepts", "residuals"))
    if (categorical && length(eqs)) eqs <- c("thresholds", gsub("intercepts", "thresholds", eqs))
    eqs <- unique(eqs)
    if (length(eqs) && length(items)) args$group.equal <- eqs
    part <- if (length(items)) inv_partial(options$inv_free, items, al$ov[items], fac_of, nthr) else character(0)
    # Con la primera carga fijada en 1 y todas las de la latente liberadas, la
    # primera sigue en 1 en todos los grupos: sin ella no habría escala.
    if (options$latent_scale == "first" && !isTRUE(spec$user_syntax))
      for (f in setdiff(names(al$lv), sem_lv_free(spec, options, G)))
        part <- setdiff(part, paste0(al$lv[[f]], "=~", al$ov[[spec$latents[[f]][1]]]))
    if (length(part)) args$group.partial <- part
  }
  if (boot) { args$se <- "bootstrap"; args$bootstrap <- options$n_boot; args$iseed <- options$seed }
  key <- list(sx$syntax, X, args[setdiff(names(args), "data")])
  res <- cached("sem_fit", key, {
    warns <- character(0)
    fit <- tryCatch(withCallingHandlers(lav_call("sem", args), warning = function(w) {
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
  pe <- withCallingHandlers(lavaan::parameterEstimates(fit, standardized = TRUE, level = options$ci_level / 100,
                                                       boot.ci.type = if (boot && options$boot_type == "bca") "bca.simple" else "perc"),
                            warning = function(w) { pe_warn <<- c(pe_warn, conditionMessage(w)); invokeRestart("muffleWarning") })
  # Sin ninguna etiqueta en la sintaxis, lavaan no devuelve esta columna.
  if (is.null(pe$label)) pe$label <- rep("", nrow(pe))
  # Sin bootstrap, IC de Monte Carlo de los parámetros definidos (efectos
  # indirectos, condicionados y totales): el producto de efectos no es normal y
  # el IC simétrico del método delta tiene peor cobertura (MacKinnon et al., 2004).
  mc <- !boot && length(sx$defined) > 0 && !identical(options$indirect_ci, "delta")
  if (mc) {
    ci <- sem_mc_ci(fit, options$ci_level / 100, options$n_mc %||% 20000, options$seed %||% 1234)
    k <- which(pe$op == ":=")
    if (!is.null(ci)) { m <- match(pe$lhs[k], rownames(ci)); pe$ci.lower[k] <- ci[m, 1]; pe$ci.upper[k] <- ci[m, 2] }
    else mc <- FALSE
  }
  if (any(grepl("ambiguous", pe_warn)))
    notes <- c(notes, T(paste("Con efectos igualados, los efectos sin estandarizar son iguales, pero los estandarizados pueden no serlo:",
                              "el \u03b2 de los efectos indirectos que los usan se calcula con el primero de ellos (como lavaan)."),
                        paste("With equal effects, the unstandardized effects are equal, but the standardized ones may not be:",
                              "the \u03b2 of the indirect effects that use them is computed with the first one (as lavaan does).")))
  r2 <- tryCatch({ x <- lavaan::lavInspect(fit, "rsquare"); if (is.list(x)) lapply(x, as.list) else as.list(x) }, error = function(e) list())
  fm <- tryCatch(lavaan::fitMeasures(fit), error = function(e) c(npar = NA_real_))
  warn_txt <- unique(res$warnings)
  if (any(grepl("not positive definite|negative variances", warn_txt)))
    notes <- c(notes, T("lavaan avisa de varianzas negativas o de una matriz no definida positiva: revisa el modelo (puede no estar identificado emp\u00edricamente).",
                        "lavaan warns of negative variances or a non-positive-definite matrix: check the model (it may not be empirically identified)."))
  # Bootstrap: réplicas que fallan (lavaan las descarta, así que el IC se
  # calcula con menos réplicas de las pedidas) o con soluciones no admisibles
  # (varianzas negativas; se conservan).
  if (boot) {
    bt <- tryCatch(lavaan::lavInspect(fit, "boot"), error = function(e) NULL)
    nf <- length(attr(bt, "error.idx")); nna <- length(attr(bt, "nonadmissible"))
    if (nf > 0) notes <- c(notes, T(sprintf("%d r\u00e9plicas *bootstrap* no convergieron y se descartan: los IC usan las dem\u00e1s.", nf),
                                    sprintf("%d *bootstrap* replicates did not converge and are discarded: the CIs use the rest.", nf)))
    if (nna > 0) notes <- c(notes, T(sprintf("%d r\u00e9plicas *bootstrap* dieron soluciones no admisibles (p. ej., varianzas negativas); se conservan, como en lavaan.", nna),
                                     sprintf("%d *bootstrap* replicates gave nonadmissible solutions (e.g., negative variances); they are kept, as in lavaan.", nna)))
  }
  # Multigrupo: comparaci\u00f3n de los efectos estructurales y la invarianza.
  compare <- NULL; inv <- NULL
  if (G > 1) {
    compare <- if (!isTRUE(spec$user_syntax)) sem_group_compare(fit, args, spec, al, options, mod_sd, G, cat_mean)
    if (isTRUE(options$invariance) && length(items)) {
      al_m <- al; al_m$prod <- list()
      spec_m <- spec; spec_m$paths <- list(); spec_m$roles <- list(exo = names(al$lv), med = character(0), endo = character(0))
      sx_m <- sem_syntax(spec_m, al_m, "first", TRUE)
      o2 <- options; o2$inv_type <- "groups"; o2$inv_group <- gv[1]
      Xf <- as.data.frame(item_matrix(data, items, ctx$dataset))[keep, , drop = FALSE]
      names(Xf) <- al$ov[items]
      inv <- tryCatch(cached("sem_inv", list(sx_m$syntax, Xf, o2[grep("^inv_", names(o2))], estimator, fiml), {
        fa_invariance_output(strsplit(sx_m$syntax, "\n", fixed = TRUE)[[1]], Xf, data, keep, items, al$ov[items], stats::setNames(items, al$ov[items]),
                             stats::setNames(names(al$lv), al$lv), fac_of, if (categorical) al$ov[intersect(items, ordinal)] else character(0),
                             estimator, if (fiml) "fiml" else "listwise", o2, ctx$settings, lang, estimator %in% c("MLR", "ULSMV", "WLSMV"),
                             "corr", FALSE, items)
      }), error = function(e) list(items = list(error_message(conditionMessage(e))), report = character(0)))
    }
  }
  cat_tests <- if (length(spec$cat)) sem_cat_tests(fit, spec, G, groups) else NULL
  list(fit = fit, pe = pe, r2 = r2, fm = fm, estimator = estimator, boot = boot, mc = mc, n_mc = options$n_mc %||% 20000, notes = notes, n = nrow(X), sx = sx, mod_sd = mod_sd,
       cat_mean = cat_mean, cat_tests = cat_tests, G = G, groups = groups, compare = compare, inv = inv,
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
  inv <- c(al$ov, al$lv); back <- sem_back(al)
  pe <- est$pe
  prod_lv <- vapply(Filter(function(x) x$latent, al$prod), `[[`, "", "alias")
  nm <- function(a) unname(ifelse(a %in% names(back), back[a], a))
  ci_col <- T(sprintf("IC %s %%", level_text(options$ci_level, lang)), sprintf("%s%% CI", level_text(options$ci_level, lang)))
  ci_note <- if (est$boot) T(sprintf("IC *bootstrap* (%s, %d r\u00e9plicas).", if (options$boot_type == "bca") "BCa" else T("percentil", "percentile"), options$n_boot),
                             sprintf("Bootstrap CIs (%s, %d replicates).", if (options$boot_type == "bca") "BCa" else "percentile", options$n_boot)) else NULL
  # El IC de Monte Carlo solo afecta a los efectos definidos (indirectos,
  # condicionados, totales): su nota va en esas tablas.
  mc_note <- if (isTRUE(est$mc)) T(sprintf("IC de Monte Carlo (%s simulaciones; Preacher y Selig, 2012); *ET* y *p* por el m\u00e9todo delta.",
                                           format_number(est$n_mc, 0, lang)),
                                   sprintf("Monte Carlo CIs (%s simulations; Preacher & Selig, 2012); *SE* and *p* by the delta method.",
                                           format_number(est$n_mc, 0, lang))) else ci_note
  out <- list(); report <- character(0)
  if (length(est$notes)) out <- c(out, list(note(paste(est$notes, collapse = " "))))
  # Ajuste.
  if (isTRUE(options$fit) || isTRUE(options$usrmr) || isTRUE(options$fit_trad) || isTRUE(options$fit_info)) {
    ft <- fa_fit_table(list(list(label = "", fm = est$fm)), options, est$robust, "sem", est$fit, s, lang)
    ft$table$notes <- c(ft$table$notes, T(sprintf("*N* = %d. Estimador: %s.", est$n, est$estimator), sprintf("*N* = %d. Estimator: %s.", est$n, est$estimator)))
    out <- c(out, list(ft$table)); report <- c(report, ft$report)
  }
  G <- est$G %||% 1
  # Los parámetros fijados (p. ej., la primera carga) no tienen ET ni IC.
  fixed <- function(r) isTRUE(pe$se[r] == 0) && is.na(pe$z[r])
  est_row <- function(r, label, g = NULL) c(
    if (G > 1) list(group = g %||% (if (!is.null(pe$group) && pe$group[r] > 0) est$groups[pe$group[r]] else "")),
    list(label = label, b = pe$est[r], se = if (fixed(r)) NA_real_ else pe$se[r], z = pe$z[r], p = pe$pvalue[r],
         ci = if (is.na(pe$ci.lower[r]) || fixed(r)) "\u2014" else format_ci(pe$ci.lower[r], pe$ci.upper[r], s$decimals, lang),
         beta = pe$std.all[r]))
  gcol <- if (G > 1) list(res_col("group", T("Grupo", "Group"), "text")) else list()
  est_cols <- function(first) c(gcol, list(
    res_col("label", first, "text"), res_col("b", "*B*", "number"), res_col("se", T("*ET*", "*SE*"), "number"),
    res_col("ci", ci_col, "ci"), res_col("z", "*z*", "number"), res_col("p", "*p*", "p"), res_col("beta", "\u03b2", "number")))
  as_df <- function(rows) do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  # Modelo de medida.
  lat_in <- names(al$lv)
  if (isTRUE(options$measurement) && length(lat_in)) {
    rows <- list()
    for (r in which(pe$op == "=~" & !pe$lhs %in% prod_lv)) rows[[length(rows) + 1]] <- c(list(factor = nm(pe$lhs[r])), est_row(r, nm(pe$rhs[r])))
    tab <- as_df(rows)
    # (Sin grupos, x[-integer(0)] dejaría la tabla sin columnas.)
    cols <- c(gcol, list(res_col("factor", T("Variable latente", "Latent variable"), "text")), est_cols(T("Indicador", "Indicator"))[setdiff(seq_len(length(gcol) + 7), seq_along(gcol))])
    cols[[length(cols)]]$title <- "\u03bb"; cols[[length(cols)]]$format <- "number_nolead"
    out <- c(out, list(result_table(tab, cols, title = T("Modelo de medida", "Measurement model"),
                                    notes = c(T("\u03bb: carga estandarizada.", "\u03bb: standardized loading."), ci_note))))
  }
  if (isTRUE(options$reliability) && length(lat_in)) {
    om <- tryCatch(sem_omega(est$fit), error = function(e) NULL)
    if (!is.list(om)) om <- list(om)
    tab <- do.call(rbind, lapply(seq_along(om), function(g) {
      o <- om[[g]][!names(om[[g]]) %in% prod_lv]
      if (!length(o)) return(NULL)
      data.frame(group = if (G > 1) est$groups[g] else "", factor = nm(names(o)), omega = as.numeric(o), stringsAsFactors = FALSE)
    }))
    if (!is.null(tab) && nrow(tab)) {
      out <- c(out, list(result_table(tab, c(gcol, list(res_col("factor", T("Variable latente", "Latent variable"), "text"),
                                                res_col("omega", "\u03c9", "number_nolead"))),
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
    if (any(eq)) for (j in which(eq)) rows[[j]]$label <- paste0(rows[[j]]$label, " (", sub("^e_([a-z]+).*$", "\\1", pe$label[reg_rows[j]]), ")")
    geq <- G > 1 & vapply(reg_rows, function(r) nzchar(pe$label[r]) && !grepl("_g[0-9]+$", pe$label[r]), TRUE)
    if (any(geq)) for (j in which(geq)) rows[[j]]$label <- paste0(rows[[j]]$label, " [=]")
    cat_note <- if (length(spec$cat)) T(paste0("Variables categ\u00f3ricas: cada categor\u00eda frente a la de referencia (",
                                               paste(vapply(names(spec$cat), function(v) paste0(v, ": ", spec$cat[[v]]$ref), ""), collapse = "; "),
                                               "); su \u03b2 tipifica tambi\u00e9n la variable ficticia."),
                                        paste0("Categorical variables: each category against the reference one (",
                                               paste(vapply(names(spec$cat), function(v) paste0(v, ": ", spec$cat[[v]]$ref), ""), collapse = "; "),
                                               "); their \u03b2 also standardizes the dummy variable."))
    out <- c(out, list(result_table(as_df(rows), est_cols(T("Efecto", "Effect")), title = T("Efectos directos", "Direct effects"),
                                    notes = c(T("\u03b2: coeficiente estandarizado.", "\u03b2: standardized coefficient."), cat_note,
                                              if (any(eq)) T("Los efectos con la misma letra se estiman iguales (sin estandarizar).", "Effects with the same letter are estimated as equal (unstandardized)."),
                                              if (any(geq)) T("[=]: efecto igual en todos los grupos (sin estandarizar).", "[=]: effect equal in all groups (unstandardized)."),
                                              ci_note))))
    ct <- est$cat_tests
    if (!is.null(ct) && nrow(ct)) {
      out <- c(out, list(result_table(ct, c(gcol, list(res_col("label", T("Efecto", "Effect"), "text"), res_col("stat", "Wald \u03c7\u00b2", "number"),
                                                     res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"))),
                                      title = T("Pruebas conjuntas de las variables categ\u00f3ricas", "Joint tests of the categorical variables"),
                                      notes = T("Prueba de Wald de que todos los coeficientes del efecto (uno por categor\u00eda, frente a la de referencia) valen 0.",
                                                "Wald test that all the coefficients of the effect (one per category, against the reference one) are 0."))))
      for (i in seq_len(nrow(ct))) report <- c(report, paste0(ct$label[i], if (G > 1) paste0(" (", ct$group[i], ")"), ": Wald \u03c7\u00b2(",
                                                              format_number(ct$df[i], 0, lang), ") = ", fnum(ct$stat[i]), ", *p* ", p_text(ct$p[i], s), "."))
    }
    sig <- Filter(function(r) !is.na(pe$pvalue[r]) && pe$pvalue[r] < .05, reg_rows)
    if (length(sig)) report <- c(report, paste0(T("Efectos directos significativos: ", "Significant direct effects: "),
      paste(vapply(sig, function(r) paste0(nm(pe$rhs[r]), " \u2192 ", nm(pe$lhs[r]), " (\u03b2 = ", fnum(pe$std.all[r], lead = FALSE),
                                          ", *p* ", p_text(pe$pvalue[r], s), ")"), ""), collapse = "; "), "."))
  }
  dv <- c(spec$roles$med, spec$roles$endo)
  # Sin variables endógenas (p. ej., solo covarianzas entre latentes) no hay R².
  if (isTRUE(options$r2) && length(dv)) {
    r2g <- if (G > 1) est$r2 else list(est$r2)
    tab <- do.call(rbind, lapply(seq_along(r2g), function(g) {
      rr <- r2g[[g]]
      vals <- vapply(dv, function(v) { a <- inv[[v]]; x <- if (is.list(rr)) rr[[a]] else if (a %in% names(rr)) rr[[a]] else NULL
                                       if (is.null(x)) NA_real_ else x }, 1)
      data.frame(group = if (G > 1) est$groups[g] else "", var = dv, r2 = vals, stringsAsFactors = FALSE)
    }))
    if (length(dv) && any(!is.na(tab$r2))) {
      out <- c(out, list(result_table(tab, c(gcol, list(res_col("var", T("Variable", "Variable"), "text"), res_col("r2", "*R*\u00b2", "number_nolead"))),
                                      title = T("Varianza explicada", "Explained variance"))))
    }
  }
  # Efectos condicionados, indirectos y totales (por grupo si hay varios).
  gname <- function(d) if (G > 1) est$groups[d$group %||% 1] else NULL
  lev_txt <- function(lv) switch(lv, lo = T("\u22121 *DT*", "\u22121 *SD*"), mid = T("media", "mean"), hi = T("+1 *DT*", "+1 *SD*"))
  def_rows <- function(kinds) {
    rows <- list()
    for (d in Filter(function(d) d$kind %in% kinds, sx$defined)) {
      r <- which(pe$op == ":=" & pe$lhs == d$name)
      if (!length(r)) next
      lab <- switch(d$kind,
        simple = paste0(d$path[1], " \u2192 ", d$path[2], " (", d$mod, ": ", lev_txt(d$level), ")"),
        cat_simple = paste0(d$path[1], " \u2192 ", d$path[2], " (", d$mod, " = ", d$level, ")"),
        cat_cond_indirect = paste0(paste(d$path, collapse = " \u2192 "), " (", d$mod, " = ", d$level, ")"),
        cat_index_mm = paste0(T("Diferencia del efecto indirecto (", "Difference in the indirect effect ("), d$mod, " = ", d$level,
                              T(" frente a ", " vs. "), d$ref, "): ", paste(d$path, collapse = " \u2192 ")),
        indirect = paste(d$path, collapse = " \u2192 "),
        cond_indirect = paste0(paste(d$path, collapse = " \u2192 "), " (", d$mod, ": ", lev_txt(d$level), ")"),
        index_mm = paste0(T("\u00cdndice de mediaci\u00f3n moderada por ", "Index of moderated mediation by "), d$mod, ": ",
                          paste(d$path, collapse = " \u2192 ")),
        user = d$name,
        diff_indirect = paste0(T("Diferencia con ", "Difference from "), est$groups[1], ": ", paste(d$path, collapse = " \u2192 ")),
        total_indirect = paste0(T("Indirecto total: ", "Total indirect: "), d$path[1], " \u2192 ", d$path[2]),
        total = paste0(T("Total: ", "Total: "), d$path[1], " \u2192 ", d$path[2]))
      rows[[length(rows) + 1]] <- est_row(r, lab, gname(d))
    }
    rows
  }
  def_cols <- est_cols
  srows <- def_rows(c("simple", "cat_simple"))
  has_cat_simple <- any(vapply(sx$defined, function(d) d$kind == "cat_simple", TRUE))
  has_simple <- any(vapply(sx$defined, function(d) d$kind == "simple", TRUE))
  if (isTRUE(options$direct) && length(srows)) {
    out <- c(out, list(result_table(as_df(srows), def_cols(T("Efecto", "Effect")),
                                    title = T("Efectos condicionados (pendientes simples)", "Conditional effects (simple slopes)"),
                                    notes = c(if (has_simple) T(paste("Efecto de la primera variable de cada interacci\u00f3n en tres valores de la moderadora (\u22121 *DT*, media y +1 *DT*;",
                                                      "las observadas, centradas en la media si se pide)."),
                                                paste("Effect of the first variable of each interaction at three values of the moderator (\u22121 *SD*, mean and +1 *SD*;",
                                                      "observed variables mean-centered if requested).")),
                                              if (has_cat_simple) T("Con una moderadora categ\u00f3rica, el efecto en cada una de sus categor\u00edas.",
                                                                    "With a categorical moderator, the effect in each of its categories."), mc_note))))
  }
  if (isTRUE(options$indirect) && length(sx$defined)) {
    rows <- def_rows(c("indirect", "cond_indirect", "index_mm", "cat_cond_indirect", "cat_index_mm", "total_indirect", "total", "diff_indirect", "user"))
    if (length(rows)) {
      mm <- any(vapply(sx$defined, function(d) d$kind %in% c("cond_indirect", "index_mm"), TRUE))
      cmm <- any(vapply(sx$defined, function(d) d$kind %in% c("cat_cond_indirect", "cat_index_mm"), TRUE))
      cind <- length(spec$cat) && any(vapply(sx$defined, function(d) d$kind == "indirect" && any(d$path %in% names(spec$dummy_of)), TRUE))
      out <- c(out, list(result_table(as_df(rows), def_cols(T("Efecto", "Effect")), title = T("Efectos indirectos y totales", "Indirect and total effects"),
                                      notes = c(T("Indirecto: producto de los efectos directos del camino. Total: directo m\u00e1s indirectos.",
                                                  "Indirect: product of the direct effects of the path. Total: direct plus indirect effects."),
                                                if (mm) T(paste("Con un tramo moderado, el efecto indirecto depende de la moderadora: se da en \u22121 *DT*, la media y +1 *DT*,",
                                                                "y el \u00edndice de mediaci\u00f3n moderada (Hayes, 2015) es el cambio del efecto indirecto por unidad de la moderadora."),
                                                          paste("With a moderated link, the indirect effect depends on the moderator: it is given at \u22121 *SD*, the mean and +1 *SD*,",
                                                                "and the index of moderated mediation (Hayes, 2015) is the change of the indirect effect per unit of the moderator.")),
                                                if (cmm) T(paste("Con una moderadora categ\u00f3rica, el efecto indirecto en cada categor\u00eda y su diferencia con la de referencia",
                                                                 "(el \u00edndice de mediaci\u00f3n moderada de cada categor\u00eda)."),
                                                           paste("With a categorical moderator, the indirect effect in each category and its difference from the reference one",
                                                                 "(the index of moderated mediation of each category).")),
                                                if (cind) T("Con una predictora categ\u00f3rica, efectos indirectos relativos: de cada categor\u00eda frente a la de referencia (Hayes y Preacher, 2014).",
                                                            "With a categorical predictor, relative indirect effects: of each category against the reference one (Hayes & Preacher, 2014)."),
                                                if (is.null(mc_note)) T("*ET* e IC por el m\u00e9todo delta.", "*SE* and CI by the delta method.") else mc_note))))
      for (d in Filter(function(d) d$kind %in% c("indirect", "index_mm", "cat_index_mm"), sx$defined)) {
        r <- which(pe$op == ":=" & pe$lhs == d$name)
        what <- if (d$kind == "indirect") T("Efecto indirecto ", "Indirect effect ")
                else if (d$kind == "cat_index_mm") paste0(T("Diferencia del efecto indirecto (", "Difference in the indirect effect ("), d$mod, " = ", d$level,
                                                          T(" frente a ", " vs. "), d$ref, "), ")
                else paste0(T("\u00cdndice de mediaci\u00f3n moderada por ", "Index of moderated mediation by "), d$mod, ", ")
        report <- c(report, paste0(what, paste(d$path, collapse = " \u2192 "), if (G > 1) paste0(" (", gname(d), ")"), ": *B* = ", fnum(pe$est[r]),
                                   ", ", ci_col, " ", format_ci(pe$ci.lower[r], pe$ci.upper[r], s$decimals, lang), "."))
      }
    }
  }
  if (isTRUE(options$plot_slopes) && !isTRUE(spec$user_syntax)) out <- c(out, sem_slopes_plots(est, spec, al, T), sem_cat_slopes_plots(est, spec, al, T))
  # Multigrupo: comparaci\u00f3n de los efectos y la invarianza de medida.
  if (G > 1 && isTRUE(options$struct_compare) && !is.null(est$compare)) {
    cmp <- est$compare
    tab <- cmp$each
    out <- c(out, list(result_table(tab, list(res_col("label", T("Efecto", "Effect"), "text"), res_col("stat", "Wald \u03c7\u00b2", "number"),
                                              res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p"), res_col("p_holm", "*p*~Holm~", "p")),
                                    title = T("Comparaci\u00f3n de los efectos entre grupos", "Comparison of the effects across groups"),
                                    notes = c(T("Prueba de Wald de la igualdad de cada efecto (sin estandarizar) en todos los grupos; *p* corregida por Holm.",
                                                "Wald test of the equality of each effect (unstandardized) in all groups; Holm-corrected *p*."),
                                              if (!is.null(cmp$joint)) T(sprintf("Prueba conjunta (todos los efectos iguales en los grupos frente a libres): \u0394\u03c7\u00b2(%s) = %s, *p* %s.",
                                                                                 format_number(cmp$joint$df, 0, lang), fnum(cmp$joint$chisq), p_text(cmp$joint$p, s)),
                                                                         sprintf("Joint test (all effects equal across groups vs. free): \u0394\u03c7\u00b2(%s) = %s, *p* %s.",
                                                                                 format_number(cmp$joint$df, 0, lang), fnum(cmp$joint$chisq), p_text(cmp$joint$p, s)))))))
    if (!is.null(cmp$joint)) report <- c(report, T(sprintf("Los efectos estructurales %sdifieren entre los grupos, \u0394\u03c7\u00b2(%s) = %s, *p* %s.",
                                                          if (cmp$joint$p < .05) "" else "no ", format_number(cmp$joint$df, 0, lang), fnum(cmp$joint$chisq), p_text(cmp$joint$p, s)),
                                                  sprintf("The structural effects %sdiffer across groups, \u0394\u03c7\u00b2(%s) = %s, *p* %s.",
                                                          if (cmp$joint$p < .05) "" else "do not ", format_number(cmp$joint$df, 0, lang), fnum(cmp$joint$chisq), p_text(cmp$joint$p, s))))
  }
  if (G > 1 && !is.null(est$inv)) {
    out <- c(out, list(heading(T("Invarianza de medida", "Measurement invariance"))), est$inv$items)
    report <- c(report, est$inv$report)
  }
  # Correlaciones entre errores: siempre que las haya (Pablo, 26-12), como en el
  # Análisis factorial, sin marcar «Covarianzas y varianzas residuales».
  it_al <- al$ov[intersect(unique(unlist(spec$latents)), names(al$ov))]
  err_rows <- which(pe$op == "~~" & pe$lhs != pe$rhs & pe$lhs %in% it_al & pe$rhs %in% it_al)
  if (length(err_rows)) {
    cols <- est_cols(T("Errores", "Errors")); cols[[length(cols)]]$title <- "*r*"; cols[[length(cols)]]$format <- "number_nolead"
    out <- c(out, list(result_table(as_df(lapply(err_rows, function(r) est_row(r, paste(nm(pe$lhs[r]), nm(pe$rhs[r]), sep = " \u2013 ")))), cols,
                                    title = T("Correlaciones entre errores", "Error correlations"),
                                    notes = c(T("*B*: covarianza entre los errores; *r*: su correlaci\u00f3n.",
                                                "*B*: covariance between the errors; *r*: their correlation."), ci_note))))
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
                                      notes = T("Varianzas residuales en las variables end\u00f3genas.", "Residual variances in the endogenous variables."))))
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
  if (is.null(est$lambda)) {
    covlv <- lavaan::lavInspect(fit, "cov.lv"); imp <- lavaan::lavInspect(fit, "implied")
    return(lapply(seq_along(est), function(g) sem_omega_one(est[[g]], covlv[[g]], imp[[g]])))
  }
  sem_omega_one(est, lavaan::lavInspect(fit, "cov.lv"), lavaan::lavInspect(fit, "implied"))
}
sem_omega_one <- function(est, covlv, imp) {
  lam <- unclass(est$lambda)
  covlv <- unclass(covlv)
  imp <- unclass(imp$cov)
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

# Del alias al nombre (variables, latentes y productos «X \u00d7 W»).
# Con `dummy_of`, cada ficticia se nombra con su variable categórica (para el
# diagrama, que dibuja la categórica como una sola variable).
sem_back <- function(al, dummy_of = NULL) {
  inv <- c(al$ov, al$lv)
  nm <- function(x) if (length(dummy_of)) unname(ifelse(x %in% names(dummy_of), dummy_of[x], x)) else x
  b <- stats::setNames(nm(names(inv)), inv)
  for (pr in al$prod) b[[pr$alias]] <- paste(nm(pr$vars), collapse = " \u00d7 ")
  b
}

# \u00bfHay alguna interacci\u00f3n entre los efectos?
sem_has_int <- function(v) any(vapply(normalize_paths(v$paths), function(p) length(p$from) == 2, TRUE))

# Gráficos de pendientes simples: valor predicho de Y (centrado) según X en
# -1 DT, la media y +1 DT de la moderadora W (con las estimaciones sin
# estandarizar; en el primer grupo si hay varios).
sem_slopes_plots <- function(est, spec, al, T) {
  pe <- est$pe
  if (!is.null(pe$group)) pe <- pe[pe$group %in% c(0, 1), , drop = FALSE]
  covlv <- tryCatch({ x <- lavaan::lavInspect(est$fit, "cov.lv"); if (is.list(x)) x[[1]] else x }, error = function(e) NULL)
  sdv <- function(v) {
    if (v %in% names(al$lv) && !is.null(covlv)) return(sqrt(unclass(covlv)[al$lv[[v]], al$lv[[v]]]))
    est$mod_sd[[v]] %||% NA_real_
  }
  coef_of <- function(lab) { r <- which(pe$label == lab & pe$op == "~"); if (length(r)) pe$est[r[1]] else 0 }
  main_lab <- function(x, y) {
    k <- which(vapply(spec$paths, function(q) q$type == "reg" && length(q$from) == 1 && q$from == x && q$to == y, TRUE))
    if (length(k)) sem_label(spec, k[1], 1, est$G %||% 1) else ""
  }
  out <- list()
  for (k in which(vapply(spec$paths, function(p) p$type == "reg" && length(p$from) == 2, TRUE))) {
    p <- spec$paths[[k]]; x <- p$from[1]; w <- p$from[2]; y <- p$to
    sx <- sdv(x); sw <- sdv(w)
    if (is.na(sx) || is.na(sw)) next
    b1 <- coef_of(main_lab(x, y)); b2 <- coef_of(main_lab(w, y)); b3 <- coef_of(sem_label(spec, k, 1, est$G %||% 1))
    xs <- seq(-2 * sx, 2 * sx, length.out = 50)
    lev <- c(T("\u22121 DT", "\u22121 SD"), T("Media", "Mean"), T("+1 DT", "+1 SD"))
    df <- do.call(rbind, lapply(1:3, function(i) {
      wv <- c(-sw, 0, sw)[i]
      data.frame(x = xs, y = b1 * xs + b2 * wv + b3 * xs * wv, w = factor(lev[i], levels = lev))
    }))
    g <- ggplot2::ggplot(df, ggplot2::aes(.data$x, .data$y, colour = .data$w, linetype = .data$w)) +
      ggplot2::geom_line(linewidth = .8) +
      ggplot2::labs(x = paste0(x, T(" (centrada)", " (centered)")), y = paste0(y, T(" (predicha)", " (predicted)")), colour = w, linetype = w) +
      theme_apa()
    out[[length(out) + 1]] <- result_plot(g, title = paste0(T("Pendientes simples: ", "Simple slopes: "), x, " \u00d7 ", w, " \u2192 ", y),
                                          note = T(paste("Valor predicho de", y, "seg\u00fan", x, "(de \u22122 a +2 *DT*), en tres valores de", w,
                                                         "(estimaciones sin estandarizar; variables centradas)."),
                                                   paste("Predicted value of", y, "by", x, "(from \u22122 to +2 *SD*), at three values of", w,
                                                         "(unstandardized estimates; centered variables).")),
                                          width = 6, height = 4.2)
  }
  out
}

# Pendientes simples con una moderadora categórica: una recta por categoría
# (valor predicho de Y según X, con las estimaciones sin estandarizar; en el
# primer grupo si hay varios).
sem_cat_slopes_plots <- function(est, spec, al, T) {
  if (!length(spec$cat)) return(list())
  pe <- est$pe
  if (!is.null(pe$group)) pe <- pe[pe$group %in% c(0, 1), , drop = FALSE]
  G <- est$G %||% 1
  covlv <- tryCatch({ x <- lavaan::lavInspect(est$fit, "cov.lv"); if (is.list(x)) x[[1]] else x }, error = function(e) NULL)
  sdv <- function(v) {
    if (v %in% names(al$lv) && !is.null(covlv)) return(sqrt(unclass(covlv)[al$lv[[v]], al$lv[[v]]]))
    est$mod_sd[[v]] %||% NA_real_
  }
  coef_of <- function(lab) { r <- which(pe$label == lab & pe$op == "~"); if (length(r)) pe$est[r[1]] else 0 }
  main_k <- function(x, y) which(vapply(spec$paths, function(q) q$type == "reg" && length(q$from) == 1 && q$from == x && q$to == y, TRUE))[1]
  lab_k <- function(k) if (is.na(k)) "" else sem_label(spec, k, 1, G)
  sets <- list()
  for (k in which(vapply(spec$paths, function(p) p$type == "reg" && !is.null(p$cat_var), TRUE))) {
    p <- spec$paths[[k]]
    id <- paste(p$from[1], p$cat_var, p$to, sep = "\r")
    sets[[id]] <- c(sets[[id]] %||% list(x = p$from[1], v = p$cat_var, y = p$to, ks = integer(0)), list())
    sets[[id]]$ks <- c(sets[[id]]$ks, k)
  }
  out <- list()
  for (st in sets) {
    x <- st$x; v <- st$v; y <- st$y
    if (x %in% names(spec$dummy_of)) next
    sx <- sdv(x)
    if (is.na(sx)) next
    cv <- spec$cat[[v]]
    b1 <- coef_of(lab_k(main_k(x, y)))
    b2 <- vapply(cv$dummies, function(dm) coef_of(lab_k(main_k(dm, y))), 1)
    b3 <- vapply(st$ks, function(k) coef_of(sem_label(spec, k, 1, G)), 1)
    cen <- vapply(st$ks, function(k) { pr <- sem_product_of(al, spec$paths[[k]]$from); if (isTRUE(pr$latent)) est$cat_mean[[spec$paths[[k]]$from[2]]] %||% 0 else 0 }, 1)
    xs <- seq(-2 * sx, 2 * sx, length.out = 50)
    df <- do.call(rbind, lapply(seq_along(cv$levels), function(j) {
      d <- as.numeric(seq_along(cv$others) + 1 == j)
      data.frame(x = xs, y = (b1 + sum(b3 * (d - cen))) * xs + sum(b2 * d), w = factor(cv$levels[j], levels = cv$levels))
    }))
    g <- ggplot2::ggplot(df, ggplot2::aes(.data$x, .data$y, colour = .data$w, linetype = .data$w)) +
      ggplot2::geom_line(linewidth = .8) +
      ggplot2::labs(x = x, y = paste0(y, T(" (predicha)", " (predicted)")), colour = v, linetype = v) +
      theme_apa()
    out[[length(out) + 1]] <- result_plot(g, title = paste0(T("Pendientes simples: ", "Simple slopes: "), x, " \u00d7 ", v, " \u2192 ", y),
                                          note = T(paste("Valor predicho de", y, "seg\u00fan", x, "(de \u22122 a +2 *DT*), en cada categor\u00eda de", v,
                                                         "(estimaciones sin estandarizar)."),
                                                   paste("Predicted value of", y, "by", x, "(from \u22122 to +2 *SD*), in each category of", v,
                                                         "(unstandardized estimates).")),
                                          width = 6, height = 4.2)
  }
  out
}

# Latentes cuyas cargas se igualan entre los grupos en el modelo final (al menos
# una sin liberar): con la escala en la varianza, solo se fija en el primer grupo.
sem_lv_free <- function(spec, options, G) {
  if (G < 2 || identical(options$inv_level %||% "scalar", "configural")) return(character(0))
  Filter(function(f) !all(paste0(inv_prefixes()[["load"]], spec$latents[[f]]) %in% options$inv_free), names(spec$latents))
}

# Comparación de los efectos estructurales entre grupos: prueba conjunta
# (todos los efectos iguales en los grupos frente a libres; diferencia de χ²,
# escalada con estimadores robustos) y prueba de Wald de cada efecto (con la
# corrección de Holm).
sem_group_compare <- function(fit, args, spec, al, options, mod_sd, G, cat_mean = list()) {
  reg_k <- which(vapply(spec$paths, function(p) p$type == "reg" && !isTRUE(p$geq), TRUE))
  if (!length(reg_k)) return(NULL)
  spec_c <- spec
  for (k in reg_k) spec_c$paths[[k]]$geq <- TRUE
  sx_c <- sem_syntax(spec_c, al, options$latent_scale, isTRUE(options$exo_cov), mod_sd = mod_sd, G = G, cat_mean = cat_mean,
                     lv_free = sem_lv_free(spec, options, G))
  a2 <- args; a2$model <- sx_c$syntax; a2$se <- NULL; a2$bootstrap <- NULL; a2$iseed <- NULL
  a1 <- args; a1$se <- NULL; a1$bootstrap <- NULL; a1$iseed <- NULL
  joint <- tryCatch({
    f0 <- cached("sem_fit_free", list(a1[setdiff(names(a1), "data")], a1$data), suppressWarnings(lav_call("sem", a1)))
    f1 <- cached("sem_fit_eq", list(a2[setdiff(names(a2), "data")], a2$data), suppressWarnings(lav_call("sem", a2)))
    lr <- suppressWarnings(lavaan::lavTestLRT(f0, f1))
    list(chisq = lr[2, "Chisq diff"], df = lr[2, "Df diff"], p = lr[2, "Pr(>Chisq)"])
  }, error = function(e) NULL)
  each <- lapply(reg_k, function(k) {
    cons <- paste(vapply(2:G, function(g) paste0(sem_label(spec, k, 1, G), " == ", sem_label(spec, k, g, G)), ""), collapse = "\n")
    w <- tryCatch(suppressWarnings(lavaan::lavTestWald(fit, cons)), error = function(e) NULL)
    p <- spec$paths[[k]]
    data.frame(label = paste0(paste(p$from, collapse = " \u00d7 "), " \u2192 ", p$to),
               stat = if (is.null(w)) NA_real_ else w$stat, df = if (is.null(w)) NA_real_ else w$df,
               p = if (is.null(w)) NA_real_ else w$p.value, stringsAsFactors = FALSE)
  })
  each <- do.call(rbind, each)
  each$p_holm <- stats::p.adjust(each$p, "holm")
  list(joint = joint, each = each)
}

# Pruebas conjuntas de las variables categóricas: cada efecto de una
# categórica con más de dos categorías (o su interacción) tiene un coeficiente
# por ficticia; la prueba de Wald contrasta que todos valen 0 (en cada grupo).
sem_cat_tests <- function(fit, spec, G = 1, groups = NULL) {
  rows <- list()
  orig <- vapply(spec$paths, function(p) p$orig %||% NA_integer_, 1L)
  for (k0 in unique(stats::na.omit(orig))) {
    ks <- which(orig == k0 & vapply(spec$paths, function(p) p$type == "reg", TRUE))
    if (length(ks) < 2) next
    p0 <- spec$orig_paths[[k0]]
    for (g in seq_len(G)) {
      labs <- unique(vapply(ks, function(k) sem_label(spec, k, g, G), ""))
      w <- tryCatch(suppressWarnings(lavaan::lavTestWald(fit, paste(paste0(labs, " == 0"), collapse = "\n"))), error = function(e) NULL)
      rows[[length(rows) + 1]] <- data.frame(group = if (G > 1) groups[g] else "",
                                             label = paste0(paste(p0$from, collapse = " \u00d7 "), " \u2192 ", p0$to),
                                             stat = if (is.null(w)) NA_real_ else w$stat, df = if (is.null(w)) NA_real_ else w$df,
                                             p = if (is.null(w)) NA_real_ else w$p.value, stringsAsFactors = FALSE)
      # Un efecto igual en todos los grupos: una sola prueba.
      if (all(vapply(ks, function(k) isTRUE(spec$paths[[k]]$geq), TRUE))) break
    }
  }
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

# Modelo de medida de un Análisis factorial (sus opciones y, para el AFE, sus
# últimos resultados): factores con sus ítems, correlaciones entre errores y
# estimador. NULL si no hay nada que copiar.
sem_import_measurement <- function(o, res = NULL, data_names = NULL) {
  factors <- list()
  if (o$model %in% c("cfa", "ecfa") && length(o$factors)) {
    factors <- lapply(Filter(function(f) nzchar(f$name) && length(f$items), o$factors), function(f) list(name = f$name, items = as.character(f$items)))
  } else if (!is.null(res)) {
    tab <- NULL
    for (it in res$items) if (it$type == "table" && !is.null(attr(it$data, "values")) && any(grepl("^f[0-9]+$", names(it$data)))) { tab <- it; break }
    if (!is.null(tab)) {
      v <- attr(tab$data, "values")
      fc <- grep("^f[0-9]+$", names(v), value = TRUE)
      titles <- vapply(tab$columns, function(cl) if (cl$name %in% fc) plain_text(localize(cl$title)) else "", "")
      titles <- titles[nzchar(titles)]
      L <- as.matrix(v[, fc, drop = FALSE])
      best <- apply(abs(L), 1, function(r) if (all(is.na(r)) || max(r, na.rm = TRUE) < .3) NA_integer_ else which.max(r))
      for (j in seq_along(fc)) {
        it <- as.character(v$item[!is.na(best) & best == j])
        if (length(it)) factors[[length(factors) + 1]] <- list(name = if (length(titles) >= j) titles[j] else paste0("F", j), items = it)
      }
    }
  }
  if (!length(factors)) return(NULL)
  if (!is.null(data_names)) factors <- Filter(function(f) length(f$items), lapply(factors, function(f) { f$items <- intersect(f$items, data_names); f }))
  if (!length(factors)) return(NULL)
  est <- if (o$estimator %in% c("ML", "MLR", "ULSMV", "WLSMV")) o$estimator else "auto"
  list(items = unique(unlist(lapply(factors, `[[`, "items"))), factors = factors, error_cors = as.character(o$error_cors %||% character(0)),
       estimator = est)
}

# Une los modelos de medida importados de varios análisis factoriales: los
# factores con el mismo nombre se renombran («apo (2)»), las correlaciones entre
# errores se juntan y, si los estimadores no coinciden, queda el automático.
# Devuelve además los ítems que quedan en más de un factor.
sem_import_merge <- function(imps) {
  imps <- Filter(Negate(is.null), imps)
  if (!length(imps)) return(NULL)
  factors <- do.call(c, lapply(imps, `[[`, "factors"))
  nms <- vapply(factors, `[[`, "", "name")
  for (i in seq_along(nms)) if (i > 1 && nms[i] %in% nms[seq_len(i - 1)]) {
    k <- 2
    while (sprintf("%s (%d)", nms[i], k) %in% nms) k <- k + 1
    nms[i] <- sprintf("%s (%d)", nms[i], k)
  }
  for (i in seq_along(factors)) factors[[i]]$name <- nms[i]
  all_items <- unlist(lapply(factors, `[[`, "items"))
  est <- unique(vapply(imps, `[[`, "", "estimator"))
  list(items = unique(all_items), factors = factors, error_cors = unique(unlist(lapply(imps, `[[`, "error_cors"))) %||% character(0),
       estimator = if (length(est) == 1) est else "auto", shared = unique(all_items[duplicated(all_items)]))
}

# ¿Se especifica el modelo con sintaxis de lavaan?
sem_uses_syntax <- function(v) nzchar(trimws(paste(v$syntax %||% "", collapse = "")))

# Especificación a partir de una sintaxis de lavaan: latentes (=~), efectos
# (~; x:w es una interacción), covarianzas (~~ entre variables distintas; entre
# indicadores, correlaciones de errores) y papeles deducidos de los efectos.
# Devuelve spec, al (alias = los propios nombres) y sx, o un error.
sem_from_syntax <- function(syntax, data_names) {
  pt <- tryCatch(safe_lavaanify(syntax, auto = FALSE), error = function(e) e)
  if (inherits(pt, "error")) return(list(error = conditionMessage(pt)))
  pt <- pt[pt$user == 1, , drop = FALSE]
  lat <- unique(pt$lhs[pt$op == "=~"])
  latents <- stats::setNames(lapply(lat, function(f) unique(pt$rhs[pt$op == "=~" & pt$lhs == f])), lat)
  items <- unique(unlist(latents))
  reg <- pt[pt$op == "~" & pt$rhs != "", , drop = FALSE]
  paths <- lapply(seq_len(nrow(reg)), function(i) list(from = strsplit(reg$rhs[i], ":", fixed = TRUE)[[1]], to = reg$lhs[i], type = "reg", eq = "",
                                                       geq = FALSE))
  cv <- pt[pt$op == "~~" & pt$lhs != pt$rhs, , drop = FALSE]
  errors <- character(0)
  for (i in seq_len(nrow(cv))) {
    if (cv$lhs[i] %in% items && cv$rhs[i] %in% items) errors <- c(errors, paste(cv$lhs[i], cv$rhs[i], sep = " \u2013 "))
    else paths[[length(paths) + 1]] <- list(from = cv$lhs[i], to = cv$rhs[i], type = "cov", eq = "", geq = FALSE)
  }
  preds <- unique(unlist(lapply(Filter(function(p) p$type == "reg", paths), `[[`, "from")))
  deps <- unique(vapply(Filter(function(p) p$type == "reg", paths), `[[`, "", "to"))
  struct <- unique(c(preds, deps, unlist(lapply(Filter(function(p) p$type == "cov", paths), function(p) c(p$from, p$to))), lat))
  roles <- list(exo = setdiff(struct, deps), med = intersect(deps, preds), endo = setdiff(deps, preds))
  observed <- setdiff(struct, lat)
  ov <- unique(c(items, setdiff(observed, items)))
  unknown <- setdiff(ov, data_names)
  if (length(unknown)) return(list(error = paste0("\u00ab", unknown[1], "\u00bb")))
  spec <- list(latents = latents, observed = observed, roles = roles, vars = c(roles$exo, roles$med, roles$endo), paths = paths,
               errors = errors, user_syntax = TRUE)
  prods <- list()
  for (p in Filter(function(p) length(p$from) == 2, paths))
    prods[[length(prods) + 1]] <- list(key = paste(sort(p$from), collapse = "\r"), vars = p$from, latent = FALSE,
                                       alias = paste(p$from, collapse = ":"), ind = character(0))
  al <- list(ov = stats::setNames(ov, ov), lv = stats::setNames(lat, lat), prod = prods)
  defs <- pt[pt$op == ":=", , drop = FALSE]
  defined <- lapply(seq_len(nrow(defs)), function(i) list(name = defs$lhs[i], kind = "user", path = defs$lhs[i], group = 1))
  list(spec = spec, al = al, sx = list(syntax = syntax, defined = defined, labels = character(0)))
}

# Sintaxis de lavaan del modelo del constructor, con los nombres de las
# variables (las latentes, con los espacios y signos cambiados por _). NULL si
# algún nombre de variable no vale en lavaan.
sem_builder_syntax <- function(options) {
  spec <- sem_spec(options)
  if (!length(spec$vars)) return("")
  al <- sem_aliases(spec)
  ok <- function(x) grepl("^[A-Za-z.][A-Za-z0-9._]*$", x)
  if (!all(ok(names(al$ov)))) return(NULL)
  lat <- names(al$lv)
  ln <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1", "aeiouunAEIOUUN", lat)
  ln <- gsub("[^A-Za-z0-9_]", "_", gsub("[^ -~]", "", ln))
  ln <- make.unique(ifelse(grepl("^[A-Za-z]", ln), ln, paste0("F_", ln)), sep = "_")
  al2 <- list(ov = stats::setNames(names(al$ov), names(al$ov)), lv = stats::setNames(ln, lat), prod = list())
  # Interacciones: con sintaxis, solo entre observadas (x:w); con latentes, el
  # servidor no deja pasar a sintaxis.
  for (pr in al$prod) if (!pr$latent) { pr$alias <- paste(pr$vars, collapse = ":"); al2$prod[[length(al2$prod) + 1]] <- pr }
  spec$paths <- Filter(function(p) length(p$from) == 1 || !any(p$from %in% lat), spec$paths)
  sx <- sem_syntax(spec, al2, options$latent_scale, isTRUE(options$exo_cov))
  lines <- strsplit(sx$syntax, "\n", fixed = TRUE)[[1]]
  paste(lines[!grepl("^cs[0-9]", lines)], collapse = "\n")
}

# IC de Monte Carlo de los parámetros definidos (:=) de un modelo de lavaan
# (Preacher y Selig, 2012): se simulan los parámetros libres de una normal con
# las estimaciones y su matriz de covarianzas, y en cada simulación se calculan
# los parámetros definidos con la misma función que usa lavaan. Como
# semTools::monteCarloCI(). El estado aleatorio de R se restaura.
sem_mc_ci <- function(fit, level, R, seed) {
  tryCatch({
    def <- fit@Model@def.function
    x <- lavaan::coef(fit); V <- lavaan::vcov(fit)
    sims <- with_seed(seed, MASS::mvrnorm(R, x, V))
    vals <- t(apply(sims, 1, function(p) def(.x. = unname(p))))
    if (nrow(vals) == 1 && R > 1) vals <- t(vals)
    a <- (1 - level) / 2
    ci <- t(apply(vals, 2, stats::quantile, probs = c(a, 1 - a), na.rm = TRUE, names = FALSE))
    rownames(ci) <- names(def(.x. = unname(x)))
    ci
  }, error = function(e) NULL)
}
