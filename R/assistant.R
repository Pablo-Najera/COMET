# Asistentes «¿Qué análisis hago?» y «¿Qué gráfico uso?» ------------------------------
#
# El usuario elige variables y un objetivo (en cualquier orden) y asigna los
# papeles que hagan falta; el asistente cruza esa descripción con la «firma»
# de cada análisis o gráfico y muestra los compatibles (con por qué encajan y
# el botón «Abrir con estas variables») y, atenuados, los que no encajan con
# la razón.
#
# Firma de un análisis (assistant_signatures()):
# - goals: objetivos para los que sirve.
# - desc: qué pregunta responde (una frase).
# - check(ctx): list(ok, why o reason, options), con las opciones con las que
#   se abre (variables ya colocadas en sus cajas).
#
# ctx: objetivo, variables elegidas con su nivel de medida y número de
# categorías, y papeles (resultado, grupos, medidas repetidas, predictores,
# control). Una prueba comprueba que todo análisis disponible tiene firma.

A2 <- function(es, en) list(es = es, en = en)

# Objetivos de cada área.
assistant_goals <- function(area) {
  if (area == "visual") list(
    distribution = A2("Ver c\u00f3mo se distribuye una variable", "See how a variable is distributed"),
    comparison = A2("Comparar grupos o variables", "Compare groups or variables"),
    relation = A2("Ver la relaci\u00f3n entre variables", "See the relationship between variables"),
    composition = A2("Ver la composici\u00f3n de variables categ\u00f3ricas", "See the make-up of categorical variables"),
    evolution = A2("Ver la evoluci\u00f3n en varios momentos", "See change across several time points"))
  else list(
    describe = A2("Describir mis datos", "Describe my data"),
    compare = A2("Comparar grupos o momentos", "Compare groups or time points"),
    relate = A2("Relacionar variables", "Relate variables"),
    predict = A2("Predecir o explicar una variable", "Predict or explain a variable"),
    scale = A2("Analizar una escala o test", "Analyze a scale or test"),
    agreement = A2("Comprobar el acuerdo entre jueces", "Check agreement between raters"))
}

# Papeles que se piden en cada objetivo (los que no se piden no se usan).
assistant_roles <- function(area, goal) {
  if (area == "visual") return(switch(goal %||% "",
    distribution = c("outcome", "group"), comparison = c("outcome", "group", "group2"),
    relation = c("vars", "group"), composition = c("cat", "group"),
    evolution = c("measures", "group"), c("vars")))
  switch(goal %||% "",
    describe = c("vars"), compare = c("outcome", "repeated", "group"), relate = c("vars", "control"),
    predict = c("outcome1", "predictors"), scale = c("items"), agreement = c("raters"), c("vars"))
}

assistant_role_label <- function(role) switch(role,
  vars = A2("Variables", "Variables"), outcome = A2("Variables de resultado", "Outcome variables"),
  outcome1 = A2("Variable que quieres explicar", "Variable to explain"),
  repeated = A2("Son medidas repetidas de los mismos casos", "They are repeated measures of the same cases"),
  group = A2("Variable de grupos", "Grouping variable"), group2 = A2("Segunda variable de grupos", "Second grouping variable"),
  predictors = A2("Predictores", "Predictors"), control = A2("Controlar por (opcional)", "Control for (optional)"),
  items = A2("\u00cdtems de la escala", "Scale items"), raters = A2("Jueces u ocasiones", "Raters or occasions"),
  measures = A2("Medidas repetidas (en orden)", "Repeated measures (in order)"),
  cat = A2("Variable categ\u00f3rica", "Categorical variable"))

# Papeles propuestos a partir de las variables elegidas y su nivel de medida.
assistant_default_roles <- function(area, goal, vars, measures) {
  cont <- vars[measures[vars] %in% c("continuous", "ordinal") & measures[vars] != "nominal"]
  num <- vars[measures[vars] == "continuous"]
  cat <- vars[measures[vars] %in% c("nominal", "ordinal")]
  first <- function(x) if (length(x)) x[1] else character(0)
  r <- list(vars = vars, control = character(0), repeated = FALSE)
  if (area == "visual") {
    r$outcome <- if (length(num)) num else setdiff(cont, cat)
    r$group <- first(cat); r$group2 <- first(setdiff(cat, r$group))
    r$cat <- first(cat); r$measures <- num
    return(r)
  }
  if (identical(goal, "compare")) {
    r$outcome <- if (length(num)) num else setdiff(vars, first(cat))
    r$group <- first(setdiff(cat, r$outcome))
    r$repeated <- length(num) >= 2 && !length(r$group)
  }
  if (identical(goal, "predict")) { r$outcome1 <- first(vars); r$predictors <- setdiff(vars, r$outcome1) }
  r$items <- vars; r$raters <- vars
  r
}

# Contexto que reciben las firmas.
assistant_context <- function(ds, goal, roles) {
  vars <- unique(c(roles$vars, roles$outcome, roles$outcome1, roles$group, roles$group2, roles$predictors,
                   roles$control, roles$items, roles$raters, roles$measures, roles$cat))
  vars <- vars[nzchar(vars) & vars %in% names(ds$vars)]
  measures <- vapply(names(ds$vars), function(v) ds$vars[[v]]$measure %||% "continuous", "")
  d <- if (length(vars)) analysis_data(ds)[vars] else data.frame()
  nlev <- vapply(vars, function(v) length(unique(stats::na.omit(d[[v]]))), 0)
  list(goal = goal, roles = roles, measure = measures, nlevels = nlev,
       is_num = function(v) length(v) && all(measures[v] == "continuous"),
       is_ord_or_num = function(v) length(v) && all(measures[v] %in% c("continuous", "ordinal")),
       is_cat = function(v) length(v) && all(measures[v] %in% c("nominal", "ordinal")))
}

ok_sig <- function(options, why) list(ok = TRUE, options = options, why = why)
no_sig <- function(reason) list(ok = FALSE, reason = reason)

# Firmas de los análisis ------------------------------------------------------------
assistant_signatures <- function() {
  R <- function(ctx) ctx$roles
  list(
    descriptives = list(goals = "describe",
      desc = A2("Medias, medianas, dispersi\u00f3n, forma y frecuencias de cada variable.", "Means, medians, spread, shape and frequencies of each variable."),
      check = function(ctx) if (length(R(ctx)$vars)) ok_sig(list(vars = R(ctx)$vars),
        A2("Sirve para cualquier tipo de variable.", "Works with any type of variable.")) else no_sig(A2("Elige al menos una variable.", "Choose at least one variable."))),
    ttest_one = list(goals = "compare",
      desc = A2("\u00bfDifiere la media de un valor de referencia?", "Does the mean differ from a reference value?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_num(r$outcome)) return(no_sig(A2("Necesita variables de resultado cuantitativas.", "Needs quantitative outcome variables.")))
        if (length(r$group) || isTRUE(r$repeated)) return(no_sig(A2("Es para una sola muestra, sin grupos ni medidas repetidas.", "It is for a single sample, without groups or repeated measures.")))
        ok_sig(list(vars = r$outcome), A2("Una muestra y resultados cuantitativos; incluye Wilcoxon como alternativa.", "One sample and quantitative outcomes; includes Wilcoxon as an alternative.")) }),
    ttest_ind = list(goals = "compare",
      desc = A2("\u00bfDifieren las medias de dos grupos independientes?", "Do the means of two independent groups differ?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_num(r$outcome)) return(no_sig(A2("Necesita variables de resultado cuantitativas.", "Needs quantitative outcome variables.")))
        if (!length(r$group) || isTRUE(r$repeated)) return(no_sig(A2("Necesita una variable de grupos (casos distintos en cada grupo).", "Needs a grouping variable (different cases in each group).")))
        if (ctx$nlevels[[r$group]] != 2) return(no_sig(A2(sprintf("La variable de grupos tiene %d grupos; con m\u00e1s de dos, usa el ANOVA.", ctx$nlevels[[r$group]]),
                                                          sprintf("The grouping variable has %d groups; with more than two, use ANOVA.", ctx$nlevels[[r$group]]))))
        ok_sig(list(vars = r$outcome, group = r$group), A2("Dos grupos independientes y resultados cuantitativos; incluye Welch, Student y Mann-Whitney.",
                                                          "Two independent groups and quantitative outcomes; includes Welch, Student and Mann-Whitney.")) }),
    ttest_paired = list(goals = "compare",
      desc = A2("\u00bfCambia la media entre dos medidas de los mismos casos?", "Does the mean change between two measures of the same cases?"),
      check = function(ctx) { r <- R(ctx)
        if (!isTRUE(r$repeated) || length(r$outcome) != 2 || !ctx$is_num(r$outcome))
          return(no_sig(A2("Necesita exactamente dos medidas repetidas cuantitativas.", "Needs exactly two quantitative repeated measures.")))
        if (length(r$group)) return(no_sig(A2("Con grupos, usa el ANOVA mixto.", "With groups, use the mixed ANOVA.")))
        ok_sig(list(vars1 = r$outcome[1], vars2 = r$outcome[2]), A2("Dos medidas de los mismos casos; incluye Wilcoxon y la prueba de los signos.",
                                                                    "Two measures of the same cases; includes Wilcoxon and the sign test.")) }),
    anova = list(goals = "compare",
      desc = A2("\u00bfDifieren las medias entre grupos o momentos (con uno o varios factores)?", "Do means differ across groups or time points (one or more factors)?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_num(r$outcome)) return(no_sig(A2("Necesita variables de resultado cuantitativas.", "Needs quantitative outcome variables.")))
        if (isTRUE(r$repeated)) {
          if (length(r$outcome) < 2) return(no_sig(A2("Con medidas repetidas, elige al menos dos medidas.", "With repeated measures, choose at least two measures.")))
          return(ok_sig(list(dv = r$outcome, between = r$group), if (length(r$group))
            A2("Medidas repetidas con grupos: ANOVA mixto.", "Repeated measures with groups: mixed ANOVA.") else
            A2("Medidas repetidas de los mismos casos; incluye Friedman.", "Repeated measures of the same cases; includes Friedman.")))
        }
        if (!length(r$group)) return(no_sig(A2("Necesita una variable de grupos o medidas repetidas.", "Needs a grouping variable or repeated measures.")))
        if (length(r$outcome) > 1) return(no_sig(A2("Con varias variables de resultado independientes, usa el MANOVA (o un ANOVA para cada una).",
                                                    "With several independent outcomes, use MANOVA (or one ANOVA for each).")))
        ok_sig(list(dv = r$outcome, between = r$group), A2("Grupos independientes y un resultado cuantitativo; incluye Welch y Kruskal-Wallis.",
                                                          "Independent groups and a quantitative outcome; includes Welch and Kruskal-Wallis.")) }),
    manova = list(goals = "compare",
      desc = A2("\u00bfDifieren los grupos en el conjunto de varias variables de resultado?", "Do groups differ on a set of several outcomes?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_num(r$outcome) || length(r$outcome) < 2) return(no_sig(A2("Necesita al menos dos variables de resultado cuantitativas.", "Needs at least two quantitative outcomes.")))
        if (!length(r$group)) return(no_sig(A2("Necesita una variable de grupos.", "Needs a grouping variable.")))
        if (isTRUE(r$repeated)) return(no_sig(A2("Para medidas repetidas de una sola variable, usa el ANOVA.", "For repeated measures of a single variable, use ANOVA.")))
        ok_sig(list(dv = r$outcome, between = r$group), A2("Varias variables de resultado y grupos independientes.", "Several outcomes and independent groups.")) }),
    binomial = list(goals = "compare",
      desc = A2("\u00bfDifiere la proporci\u00f3n de una categor\u00eda de un valor de referencia?", "Does the proportion of a category differ from a reference value?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_cat(r$outcome) || length(r$group) || isTRUE(r$repeated)) return(no_sig(A2("Necesita variables categ\u00f3ricas, sin grupos.", "Needs categorical variables, without groups.")))
        ok_sig(list(vars = r$outcome), A2("Resultados categ\u00f3ricos en una muestra.", "Categorical outcomes in one sample.")) }),
    chisq_gof = list(goals = "compare",
      desc = A2("\u00bfSe reparten los casos entre las categor\u00edas como se esperaba?", "Are cases spread across categories as expected?"),
      check = function(ctx) { r <- R(ctx)
        if (length(r$outcome) != 1 || !ctx$is_cat(r$outcome) || length(r$group)) return(no_sig(A2("Necesita una sola variable categ\u00f3rica, sin grupos.", "Needs a single categorical variable, without groups.")))
        ok_sig(list(var = r$outcome), A2("Una variable categ\u00f3rica.", "One categorical variable.")) }),
    chisq_ind = list(goals = c("compare", "relate"),
      desc = A2("\u00bfEst\u00e1n relacionadas dos variables categ\u00f3ricas (tabla de contingencia)?", "Are two categorical variables related (contingency table)?"),
      check = function(ctx) { r <- R(ctx)
        pair <- if (identical(ctx$goal, "relate")) r$vars else c(r$group, r$outcome)
        pair <- pair[nzchar(pair)]
        if (length(pair) != 2 || !ctx$is_cat(pair)) return(no_sig(A2("Necesita dos variables categ\u00f3ricas.", "Needs two categorical variables.")))
        ok_sig(list(rows = pair[1], cols = pair[2]), A2("Dos variables categ\u00f3ricas; incluye Fisher y las medidas de asociaci\u00f3n.",
                                                       "Two categorical variables; includes Fisher and association measures.")) }),
    mcnemar = list(goals = "compare",
      desc = A2("\u00bfCambian las proporciones entre medidas repetidas categ\u00f3ricas?", "Do proportions change across categorical repeated measures?"),
      check = function(ctx) { r <- R(ctx)
        if (!isTRUE(r$repeated) || length(r$outcome) < 2 || !ctx$is_cat(r$outcome)) return(no_sig(A2("Necesita dos o m\u00e1s medidas repetidas categ\u00f3ricas.", "Needs two or more categorical repeated measures.")))
        ok_sig(list(vars = r$outcome), A2("Medidas repetidas categ\u00f3ricas (McNemar, Bowker o Q de Cochran).", "Categorical repeated measures (McNemar, Bowker or Cochran's Q).")) }),
    correlation = list(goals = "relate",
      desc = A2("\u00bfC\u00f3mo de relacionadas est\u00e1n varias variables (correlaciones)?", "How strongly are several variables related (correlations)?"),
      check = function(ctx) { r <- R(ctx)
        v <- r$vars
        if (length(v) < 2) return(no_sig(A2("Elige al menos dos variables.", "Choose at least two variables.")))
        if (!all(ctx$measure[v] %in% c("continuous", "ordinal") | ctx$nlevels[v] == 2))
          return(no_sig(A2("Las variables nominales con m\u00e1s de dos categor\u00edas no se correlacionan: usa la tabla de contingencia.",
                           "Nominal variables with more than two categories are not correlated: use the contingency table.")))
        ok_sig(list(vars = v, partial = r$control), A2("Variables cuantitativas u ordinales; Pearson, Spearman, Kendall y polic\u00f3ricas.",
                                                       "Quantitative or ordinal variables; Pearson, Spearman, Kendall and polychoric.")) }),
    linreg = list(goals = "predict",
      desc = A2("\u00bfC\u00f3mo predicen varias variables un resultado cuantitativo?", "How do several variables predict a quantitative outcome?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_num(r$outcome1)) return(no_sig(A2("La variable que quieres explicar debe ser cuantitativa.", "The variable to explain must be quantitative.")))
        if (!length(r$predictors)) return(no_sig(A2("Elige al menos un predictor.", "Choose at least one predictor.")))
        ok_sig(list(dv = r$outcome1, block1 = r$predictors), A2("Resultado cuantitativo con uno o varios predictores.", "Quantitative outcome with one or more predictors.")) }),
    sem = list(goals = "predict",
      desc = A2("Modelo de rutas o de ecuaciones estructurales: efectos directos e indirectos (mediaci\u00f3n) entre variables observadas o latentes.",
                "Path or structural equation model: direct and indirect effects (mediation) among observed or latent variables."),
      check = function(ctx) { r <- R(ctx)
        vars <- c(r$predictors, r$outcome1)
        if (!length(r$outcome1) || !length(r$predictors)) return(no_sig(A2("Elige la variable que quieres explicar y al menos un predictor.",
                                                                           "Choose the variable to explain and at least one predictor.")))
        if (!ctx$is_ord_or_num(vars)) return(no_sig(A2("Necesita variables cuantitativas u ordinales.", "Needs quantitative or ordinal variables.")))
        ok_sig(list(observed = vars, exogenous = r$predictors, endogenous = r$outcome1,
                    paths = lapply(r$predictors, function(x) list(from = x, to = r$outcome1, type = "reg", eq = ""))),
               A2("Empieza como una regresi\u00f3n; despu\u00e9s se a\u00f1aden mediadoras, variables latentes y efectos indirectos.",
                  "It starts as a regression; mediators, latent variables and indirect effects are added afterwards.")) }),
    mixed = list(goals = "predict",
      desc = A2("\u00bfC\u00f3mo se explica un resultado cuando los casos est\u00e1n agrupados (pacientes en centros, medidas en sujetos)?",
                "How is an outcome explained when cases are grouped (patients in centers, measures in subjects)?"),
      check = function(ctx) { r <- R(ctx); p <- r$predictors
        if (!length(r$outcome1)) return(no_sig(A2("Elige la variable que quieres explicar.", "Choose the variable to explain.")))
        # Agrupación: la variable categórica con más grupos (al menos 5), si se repiten.
        cl <- Filter(function(v) ctx$is_cat(v) && ctx$nlevels[[v]] >= 5, p)
        if (!length(cl)) return(no_sig(A2("Necesita una variable que identifique los grupos (centros, aulas, sujetos\u2026), con cinco o m\u00e1s grupos y varias filas en cada uno.",
                                          "Needs a variable that identifies the groups (centers, classrooms, subjects\u2026), with five or more groups and several rows in each.")))
        cl <- cl[which.max(ctx$nlevels[cl])]; p <- setdiff(p, cl)
        ok_sig(list(dv = r$outcome1, dv_type = if (ctx$nlevels[[r$outcome1]] == 2) "binary" else "continuous", cluster = cl,
                    factors = Filter(ctx$is_cat, p), covariates = Filter(ctx$is_num, p)),
               A2("Datos agrupados: separa lo que var\u00eda entre los grupos y dentro de ellos.", "Grouped data: separates what varies between groups and within them.")) }),
    logreg = list(goals = "predict",
      desc = A2("\u00bfC\u00f3mo predicen varias variables un resultado categ\u00f3rico?", "How do several variables predict a categorical outcome?"),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_cat(r$outcome1)) return(no_sig(A2("La variable que quieres explicar debe ser categ\u00f3rica.", "The variable to explain must be categorical.")))
        if (!length(r$predictors)) return(no_sig(A2("Elige al menos un predictor.", "Choose at least one predictor.")))
        ok_sig(list(dv = r$outcome1, block1 = r$predictors), A2("Resultado categ\u00f3rico (binario, ordinal o nominal).", "Categorical outcome (binary, ordinal or nominal).")) }),
    items = list(goals = "scale",
      desc = A2("Calidad de los \u00edtems y fiabilidad de la escala.", "Item quality and scale reliability."),
      check = function(ctx) { v <- R(ctx)$items
        if (length(v) < 2 || !ctx$is_ord_or_num(v)) return(no_sig(A2("Necesita al menos dos \u00edtems cuantitativos u ordinales.", "Needs at least two quantitative or ordinal items.")))
        ok_sig(list(items = v), A2("Dificultad o media, discriminaci\u00f3n, \u03b1 y \u03c9.", "Difficulty or mean, discrimination, \u03b1 and \u03c9.")) }),
    dimensionality = list(goals = "scale",
      desc = A2("\u00bfCu\u00e1ntas dimensiones mide la escala?", "How many dimensions does the scale measure?"),
      check = function(ctx) { v <- R(ctx)$items
        if (length(v) < 3 || !ctx$is_ord_or_num(v)) return(no_sig(A2("Necesita al menos tres \u00edtems cuantitativos u ordinales.", "Needs at least three quantitative or ordinal items.")))
        ok_sig(list(items = v), A2("An\u00e1lisis paralelo, MAP, Hull, EGA y otros criterios.", "Parallel analysis, MAP, Hull, EGA and other criteria.")) }),
    factor = list(goals = "scale",
      desc = A2("Estructura factorial de la escala (exploratoria o confirmatoria).", "Factor structure of the scale (exploratory or confirmatory)."),
      check = function(ctx) { v <- R(ctx)$items
        if (length(v) < 3 || !ctx$is_ord_or_num(v)) return(no_sig(A2("Necesita al menos tres \u00edtems cuantitativos u ordinales.", "Needs at least three quantitative or ordinal items.")))
        ok_sig(list(items = v), A2("AFE, AFC, regularizado y AFEC, con fiabilidad.", "EFA, CFA, regularised and ECFA, with reliability.")) }),
    norms = list(goals = "scale",
      desc = A2("Baremos: percentiles y puntuaciones t\u00edpicas.", "Norms: percentiles and standard scores."),
      check = function(ctx) { v <- R(ctx)$items
        if (!length(v) || !ctx$is_ord_or_num(v)) return(no_sig(A2("Necesita \u00edtems o puntuaciones cuantitativas.", "Needs items or quantitative scores.")))
        ok_sig(list(items = v), A2("Baremos de la puntuaci\u00f3n de la escala.", "Norms of the scale score.")) }),
    agreement = list(goals = "agreement",
      desc = A2("\u00bfCoinciden los jueces (o las ocasiones de medida)?", "Do raters (or measurement occasions) agree?"),
      check = function(ctx) { v <- R(ctx)$raters
        if (length(v) < 2) return(no_sig(A2("Elige al menos dos jueces u ocasiones.", "Choose at least two raters or occasions.")))
        ok_sig(list(raters = v), A2("Kappa, CCI, alfa de Krippendorff y W de Kendall.", "Kappa, ICC, Krippendorff's alpha and Kendall's W.")) })
  )
}

# Firmas de los gráficos ------------------------------------------------------------
assistant_signatures_visual <- function() {
  R <- function(ctx) ctx$roles
  one_num <- function(id, desc, groups = "optional", goals = c("distribution", "comparison"), multi = TRUE) list(goals = goals, desc = desc,
    check = function(ctx) { r <- R(ctx)
      v <- r$outcome
      if (!ctx$is_ord_or_num(v)) return(no_sig(A2("Necesita una variable cuantitativa.", "Needs a quantitative variable.")))
      if (groups == "required" && !length(r$group)) return(no_sig(A2("Necesita una variable de grupos.", "Needs a grouping variable.")))
      opts <- switch(id,
        viz_ridge = list(var = v[1], group = r$group),
        viz_box = , viz_violin = , viz_dots = list(vars = v, group = r$group, fill_by = r$group2),
        list(vars = if (multi) v else v[1], group = r$group))
      ok_sig(opts, if (length(r$group)) A2("Una variable cuantitativa por grupos.", "A quantitative variable by groups.") else
        A2("Una o varias variables cuantitativas.", "One or more quantitative variables.")) })
  list(
    viz_hist = one_num("viz_hist", A2("Forma de la distribuci\u00f3n por intervalos.", "Shape of the distribution by bins."), goals = "distribution"),
    viz_density = one_num("viz_density", A2("Forma suavizada de la distribuci\u00f3n.", "Smoothed shape of the distribution."), goals = "distribution"),
    viz_qq = one_num("viz_qq", A2("\u00bfSe ajusta la variable a la normal?", "Does the variable follow a normal distribution?"), goals = "distribution"),
    viz_box = one_num("viz_box", A2("Mediana, cuartiles y at\u00edpicos.", "Median, quartiles and outliers.")),
    viz_violin = one_num("viz_violin", A2("Forma de la distribuci\u00f3n en cada grupo.", "Shape of the distribution in each group.")),
    viz_dots = one_num("viz_dots", A2("Todos los casos, con su distribuci\u00f3n (nube de lluvia).", "All cases with their distribution (raincloud).")),
    viz_ridge = one_num("viz_ridge", A2("Distribuciones de muchos grupos, apiladas.", "Distributions of many groups, stacked."), groups = "required"),
    viz_means = list(goals = "comparison", desc = A2("Medias con barras de error.", "Means with error bars."),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_ord_or_num(r$outcome)) return(no_sig(A2("Necesita variables cuantitativas.", "Needs quantitative variables.")))
        ok_sig(list(vars = r$outcome, x = r$group, group = r$group2), A2("Medias de variables cuantitativas, por grupos si los hay.", "Means of quantitative variables, by groups if any.")) }),
    viz_interaction = list(goals = "comparison", desc = A2("Medias seg\u00fan dos factores (interacci\u00f3n).", "Means by two factors (interaction)."),
      check = function(ctx) { r <- R(ctx)
        if (!ctx$is_ord_or_num(r$outcome) || !length(r$group)) return(no_sig(A2("Necesita una variable cuantitativa y al menos un factor.", "Needs a quantitative variable and at least one factor.")))
        ok_sig(list(vars = r$outcome[1], x = r$group, group = r$group2), A2("Una variable cuantitativa seg\u00fan uno o dos factores.", "A quantitative variable by one or two factors.")) }),
    viz_profile = list(goals = "comparison", desc = A2("Perfil de medias de varias variables.", "Means profile across several variables."),
      check = function(ctx) { r <- R(ctx)
        if (length(r$outcome) < 3 || !ctx$is_ord_or_num(r$outcome)) return(no_sig(A2("Necesita al menos tres variables cuantitativas.", "Needs at least three quantitative variables.")))
        ok_sig(list(vars = r$outcome, group = r$group), A2("Tres o m\u00e1s variables en la misma escala.", "Three or more variables on the same scale.")) }),
    viz_lollipop = list(goals = c("comparison", "composition"), desc = A2("Valor o frecuencia de cada categor\u00eda, ordenados.", "Value or frequency of each category, sorted."),
      check = function(ctx) { r <- R(ctx)
        cat <- if (length(r$cat)) r$cat else r$group
        if (!length(cat)) return(no_sig(A2("Necesita una variable categ\u00f3rica.", "Needs a categorical variable.")))
        ok_sig(list(category = cat, value = if (length(r$outcome)) r$outcome[1] else character(0)), A2("Una variable categ\u00f3rica (y, si quieres, un valor).", "A categorical variable (and, optionally, a value).")) }),
    viz_scatter = list(goals = "relation", desc = A2("Relaci\u00f3n entre dos variables cuantitativas.", "Relationship between two quantitative variables."),
      check = function(ctx) { v <- R(ctx)$vars[ctx$measure[R(ctx)$vars] %in% c("continuous", "ordinal")]
        if (length(v) != 2) return(no_sig(A2("Necesita exactamente dos variables cuantitativas.", "Needs exactly two quantitative variables.")))
        ok_sig(list(x = v[1], y = v[2], group = R(ctx)$group), A2("Dos variables cuantitativas.", "Two quantitative variables.")) }),
    viz_density2d = list(goals = "relation", desc = A2("D\u00f3nde se concentran los casos de dos variables (muchos casos).", "Where cases of two variables concentrate (many cases)."),
      check = function(ctx) { v <- R(ctx)$vars[ctx$measure[R(ctx)$vars] %in% c("continuous", "ordinal")]
        if (length(v) != 2) return(no_sig(A2("Necesita exactamente dos variables cuantitativas.", "Needs exactly two quantitative variables.")))
        ok_sig(list(x = v[1], y = v[2]), A2("Dos variables cuantitativas con muchos casos.", "Two quantitative variables with many cases.")) }),
    viz_pairs = list(goals = "relation", desc = A2("Todas las parejas de varias variables.", "All pairs of several variables."),
      check = function(ctx) { v <- R(ctx)$vars[ctx$measure[R(ctx)$vars] %in% c("continuous", "ordinal")]
        if (length(v) < 2) return(no_sig(A2("Necesita al menos dos variables cuantitativas.", "Needs at least two quantitative variables.")))
        ok_sig(list(vars = v, group = R(ctx)$group), A2("Varias variables cuantitativas.", "Several quantitative variables.")) }),
    viz_corrheat = list(goals = "relation", desc = A2("Mapa de calor de las correlaciones.", "Heatmap of the correlations."),
      check = function(ctx) { v <- R(ctx)$vars[ctx$measure[R(ctx)$vars] %in% c("continuous", "ordinal")]
        if (length(v) < 3) return(no_sig(A2("Necesita al menos tres variables cuantitativas.", "Needs at least three quantitative variables.")))
        ok_sig(list(vars = v), A2("Muchas variables cuantitativas u ordinales.", "Many quantitative or ordinal variables.")) }),
    viz_mosaic = list(goals = c("relation", "composition"), desc = A2("Relaci\u00f3n entre dos variables categ\u00f3ricas.", "Relationship between two categorical variables."),
      check = function(ctx) { r <- R(ctx); v <- unique(c(r$cat, r$group, r$vars[ctx$measure[r$vars] %in% c("nominal", "ordinal")]))
        v <- v[nzchar(v)]
        if (length(v) < 2) return(no_sig(A2("Necesita dos variables categ\u00f3ricas.", "Needs two categorical variables.")))
        ok_sig(list(x = v[1], y = v[2]), A2("Dos variables categ\u00f3ricas.", "Two categorical variables.")) }),
    viz_bars = list(goals = "composition", desc = A2("Frecuencias de cada categor\u00eda.", "Frequencies of each category."),
      check = function(ctx) { r <- R(ctx)
        if (!length(r$cat)) return(no_sig(A2("Necesita una variable categ\u00f3rica.", "Needs a categorical variable.")))
        ok_sig(list(var = r$cat, group = setdiff(r$group, r$cat)), A2("Una variable categ\u00f3rica (y, si quieres, otra para los colores).",
                                                                     "A categorical variable (and, optionally, another for colors).")) }),
    viz_pie = list(goals = "composition", desc = A2("Partes de un todo (pocas categor\u00edas).", "Parts of a whole (few categories)."),
      check = function(ctx) { r <- R(ctx)
        if (!length(r$cat)) return(no_sig(A2("Necesita una variable categ\u00f3rica.", "Needs a categorical variable.")))
        if (ctx$nlevels[[r$cat]] > 6) return(no_sig(A2("Con m\u00e1s de seis categor\u00edas, las barras se leen mejor.", "With more than six categories, bars are easier to read.")))
        ok_sig(list(var = r$cat), A2("Una variable categ\u00f3rica con pocas categor\u00edas.", "A categorical variable with few categories.")) }),
    viz_lines = list(goals = "evolution", desc = A2("Medias en cada momento.", "Means at each time point."),
      check = function(ctx) { r <- R(ctx)
        if (length(r$measures) < 2) return(no_sig(A2("Necesita al menos dos medidas repetidas cuantitativas.", "Needs at least two quantitative repeated measures.")))
        ok_sig(list(measures = r$measures, group = r$group), A2("Varias medidas de los mismos casos.", "Several measures of the same cases.")) }),
    viz_spaghetti = list(goals = "evolution", desc = A2("Trayectoria de cada caso.", "Trajectory of each case."),
      check = function(ctx) { r <- R(ctx)
        if (length(r$measures) < 2) return(no_sig(A2("Necesita al menos dos medidas repetidas cuantitativas.", "Needs at least two quantitative repeated measures.")))
        ok_sig(list(measures = r$measures, group = r$group), A2("Varias medidas de los mismos casos.", "Several measures of the same cases.")) })
  )
}

# Candidatos ordenados: primero los compatibles (en el orden del catálogo) y
# después los incompatibles del mismo objetivo, con la razón.
assistant_candidates <- function(area, ds, goal, roles) {
  sigs <- if (area == "visual") assistant_signatures_visual() else assistant_signatures()
  ctx <- assistant_context(ds, goal, roles)
  out <- list()
  for (id in names(sigs)) {
    s <- sigs[[id]]
    a <- get_analysis(id)
    if (is.null(a) || a$status != "available") next
    if (!is.null(goal) && nzchar(goal) && !goal %in% s$goals) next
    res <- tryCatch(s$check(ctx), error = function(e) no_sig(A2("No se puede comprobar con estas variables.", "Cannot be checked with these variables.")))
    out[[length(out) + 1]] <- c(list(id = id, desc = s$desc, order = a$order %||% 100), res)
  }
  ok <- vapply(out, `[[`, TRUE, "ok")
  c(out[ok], out[!ok])
}

# Opciones completas con las que se abre un análisis desde el asistente.
assistant_options <- function(id, opts, ds) {
  a <- get_analysis(id)
  opts <- Filter(function(x) length(x) > 0, opts)
  resolve_options(a, utils::modifyList(default_options(a), opts), ds)
}
