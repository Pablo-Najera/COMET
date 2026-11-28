# Catálogo de análisis y gráficos previstos -----------------------------------
#
# Define la estructura completa de los menús. Los elementos con planned()
# aparecen como "Próximamente" hasta que se programen; al programar uno, se
# sustituye aquí por su función analysis_<id>() (que debe conservar el mismo
# id, menú y palabras clave).
#
# Las palabras clave alimentan el buscador de la pestaña Análisis. Se escriben
# sin preocuparse por las tildes: la búsqueda las ignora.

kw <- function(es, en) list(es = es, en = en)
ttl <- function(es, en) list(es = es, en = en)

catalog <- function() {
  list(
    analysis_descriptives(),

    # Pruebas t
    planned("ttest_one", ttl("Prueba t para una muestra", "One-sample t-test"), "ttests", order = 1,
            kw(c("comparar media con un valor", "valor de referencia", "wilcoxon una muestra", "d de cohen", "t de student"),
               c("compare mean to a value", "test value", "one-sample wilcoxon", "cohen's d", "student's t"))),
    planned("ttest_ind", ttl("Prueba t para muestras independientes", "Independent samples t-test"), "ttests", order = 2,
            kw(c("dos grupos", "comparar grupos", "welch", "levene", "mann-whitney", "u de mann-whitney", "d de cohen", "g de hedges", "t de student"),
               c("two groups", "compare groups", "welch", "levene", "mann-whitney", "mann-whitney u", "cohen's d", "hedges' g", "student's t"))),
    planned("ttest_paired", ttl("Prueba t para muestras relacionadas", "Paired samples t-test"), "ttests", order = 3,
            kw(c("medidas repetidas", "pre-post", "antes y despues", "dos momentos", "wilcoxon", "muestras dependientes", "pareadas"),
               c("repeated measures", "pre-post", "before and after", "two time points", "wilcoxon", "dependent samples", "matched pairs"))),

    # ANOVA (un único análisis para diseños entre grupos, de medidas repetidas,
    # mixtos y con covariables)
    planned("anova", ttl("ANOVA", "ANOVA"), "anova", order = 1,
            kw(c("analisis de varianza", "un factor", "factorial", "varios grupos", "medidas repetidas", "intrasujeto",
                 "intersujeto", "mixto", "ancova", "covariable", "medias ajustadas", "esfericidad", "mauchly",
                 "greenhouse-geisser", "huynh-feldt", "post hoc", "tukey", "bonferroni", "holm", "games-howell",
                 "eta cuadrado", "omega cuadrado", "kruskal-wallis", "friedman", "welch", "interaccion", "efectos simples",
                 "contrastes", "comparaciones multiples", "medias marginales"),
               c("analysis of variance", "one-way", "factorial", "several groups", "repeated measures", "within-subjects",
                 "between-subjects", "mixed", "ancova", "covariate", "adjusted means", "sphericity", "mauchly",
                 "greenhouse-geisser", "huynh-feldt", "post hoc", "tukey", "bonferroni", "holm", "games-howell",
                 "eta squared", "omega squared", "kruskal-wallis", "friedman", "welch", "interaction", "simple effects",
                 "contrasts", "multiple comparisons", "estimated marginal means"))),
    planned("manova", ttl("MANOVA", "MANOVA"), "anova", order = 2,
            kw(c("multivariado", "varias variables dependientes", "pillai", "lambda de wilks", "hotelling", "roy", "m de box"),
               c("multivariate", "several dependent variables", "pillai", "wilks' lambda", "hotelling", "roy", "box's m"))),

    # Regresión
    planned("correlation", ttl("Correlaci\u00f3n", "Correlation"), "regression", order = 1,
            kw(c("pearson", "spearman", "rho", "tau de kendall", "matriz de correlaciones", "correlacion parcial",
                 "policorica", "tetracorica", "asociacion entre variables", "relacion lineal"),
               c("pearson", "spearman", "rho", "kendall's tau", "correlation matrix", "partial correlation",
                 "polychoric", "tetrachoric", "association between variables", "linear relationship"))),
    planned("linreg", ttl("Regresi\u00f3n lineal", "Linear regression"), "regression", order = 2,
            kw(c("regresion multiple", "prediccion", "coeficientes", "r cuadrado", "beta estandarizado", "multicolinealidad", "vif",
                 "residuos", "jerarquica", "bloques", "interaccion", "errores robustos", "hc3"),
               c("multiple regression", "prediction", "coefficients", "r squared", "standardized beta", "multicollinearity", "vif",
                 "residuals", "hierarchical", "blocks", "interaction", "robust standard errors", "hc3"))),
    planned("logreg", ttl("Regresi\u00f3n log\u00edstica", "Logistic regression"), "regression", order = 3,
            kw(c("binaria", "dicotomica", "ordinal", "multinomial", "odds ratio", "razon de ventajas", "pseudo r cuadrado",
                 "nagelkerke", "clasificacion", "curva roc", "odds proporcionales", "brant"),
               c("binary", "dichotomous", "ordinal", "multinomial", "odds ratio", "pseudo r squared",
                 "nagelkerke", "classification", "roc curve", "proportional odds", "brant"))),
    planned("path", ttl("Path analysis", "Path analysis"), "regression", order = 4,
            kw(c("mediacion", "moderacion", "mediacion moderada", "efecto indirecto", "efectos condicionales", "johnson-neyman",
                 "process", "hayes", "lavaan", "analisis de rutas", "analisis de senderos", "bootstrap"),
               c("mediation", "moderation", "moderated mediation", "indirect effect", "conditional effects", "johnson-neyman",
                 "process", "hayes", "lavaan", "path model", "bootstrap"))),

    # Frecuencias
    planned("binomial", ttl("Prueba binomial", "Binomial test"), "frequencies", order = 1,
            kw(c("proporcion", "comparar proporcion con un valor", "dicotomica", "clopper-pearson"),
               c("proportion", "compare proportion to a value", "dichotomous", "clopper-pearson"))),
    planned("chisq_gof", ttl("Prueba \u03c7\u00b2 de bondad de ajuste", "\u03c7\u00b2 goodness-of-fit test"), "frequencies", order = 2,
            kw(c("chi cuadrado", "ji cuadrado", "una variable categorica", "proporciones esperadas", "equiprobable", "multinomial", "w de cohen"),
               c("chi-square", "chi squared", "one categorical variable", "expected proportions", "equiprobable", "multinomial", "cohen's w"))),
    planned("chisq_ind", ttl("Prueba \u03c7\u00b2 de independencia", "\u03c7\u00b2 test of independence"), "frequencies", order = 3,
            kw(c("chi cuadrado", "ji cuadrado", "tabla de contingencia", "tabla cruzada", "riesgo relativo", "odds ratio",
                 "razon de ventajas", "v de cramer", "phi", "fisher", "prueba exacta", "mantel-haenszel", "asociacion entre categoricas"),
               c("chi-square", "chi squared", "contingency table", "crosstab", "relative risk", "odds ratio",
                 "cramer's v", "phi", "fisher", "exact test", "mantel-haenszel", "association between categorical"))),
    planned("mcnemar", ttl("Prueba de McNemar", "McNemar test"), "frequencies", order = 4,
            kw(c("proporciones relacionadas", "dicotomica antes y despues", "pre-post categorica", "muestras relacionadas",
                 "bowker", "q de cochran"),
               c("paired proportions", "dichotomous before and after", "categorical pre-post", "paired samples",
                 "bowker", "cochran's q"))),

    # Psicometría
    planned("items", ttl("An\u00e1lisis de \u00edtems", "Item analysis"), "psychometrics", order = 1,
            kw(c("dificultad", "discriminacion", "correlacion item-total", "item-resto", "distractores", "clave de respuestas",
                 "opcion multiple", "examen", "indice d"),
               c("difficulty", "discrimination", "item-total correlation", "item-rest", "distractors", "answer key",
                 "multiple choice", "exam", "d index"))),
    planned("dimensionality", ttl("An\u00e1lisis de la dimensionalidad", "Dimensionality analysis"), "psychometrics", order = 2,
            kw(c("numero de factores", "analisis paralelo", "empirical kaiser criterion", "map de velicer", "exploratory graph analysis",
                 "ega", "bootega", "hull", "comparison data", "nest", "unidimensionalidad", "unico", "ecv", "mireal"),
               c("number of factors", "parallel analysis", "empirical kaiser criterion", "velicer's map", "exploratory graph analysis",
                 "ega", "bootega", "hull", "comparison data", "nest", "unidimensionality", "unico", "ecv", "mireal"))),
    planned("factor", ttl("An\u00e1lisis factorial", "Factor analysis"), "psychometrics", order = 3,
            kw(c("exploratorio", "confirmatorio", "afe", "afc", "esem", "bifactor", "segundo orden", "cargas factoriales", "kmo",
                 "bartlett", "rotacion", "oblimin", "geomin", "promin", "varimax", "procrustes", "invarianza", "multigrupo",
                 "indices de modificacion", "fdi", "determinacion", "omega", "ecfa", "bootfa", "haberman", "estructura interna", "validez"),
               c("exploratory", "confirmatory", "efa", "cfa", "esem", "bifactor", "second order", "factor loadings", "kmo",
                 "bartlett", "rotation", "oblimin", "geomin", "promin", "varimax", "procrustes", "invariance", "multigroup",
                 "modification indices", "fdi", "determinacy", "omega", "ecfa", "bootfa", "haberman", "internal structure", "validity"))),
    planned("reliability", ttl("An\u00e1lisis de fiabilidad", "Reliability analysis"), "psychometrics", order = 4,
            kw(c("alfa de cronbach", "omega de mcdonald", "consistencia interna", "kr-20", "dos mitades", "spearman-brown",
                 "guttman", "correlacion item-total", "si se elimina el item"),
               c("cronbach's alpha", "mcdonald's omega", "internal consistency", "kr-20", "split-half", "spearman-brown",
                 "guttman", "item-total correlation", "if item dropped"))),
    planned("norms", ttl("Baremos", "Norms"), "psychometrics", order = 5,
            kw(c("baremacion", "percentiles", "puntuaciones tipicas", "puntuaciones t", "eneatipos", "decatipos", "estaninos",
                 "normalizacion", "grupo normativo"),
               c("norming", "percentiles", "standard scores", "t scores", "stanines", "stens", "normalization", "normative group"))),
    planned("agreement", ttl("Acuerdo entre jueces", "Inter-rater agreement"), "psychometrics", order = 6,
            kw(c("kappa de cohen", "kappa de fleiss", "alfa de krippendorff", "correlacion intraclase", "cci", "icc",
                 "concordancia", "test-retest", "w de kendall"),
               c("cohen's kappa", "fleiss' kappa", "krippendorff's alpha", "intraclass correlation", "icc",
                 "concordance", "test-retest", "kendall's w"))),

    # Visualización: distribución
    planned("viz_hist", ttl("Histograma", "Histogram"), "distribution", area = "visual", order = 1,
            kw(c("distribucion", "frecuencias"), c("distribution", "frequencies"))),
    planned("viz_density", ttl("Densidad", "Density"), "distribution", area = "visual", order = 2,
            kw(c("curva de densidad", "kernel"), c("density curve", "kernel"))),
    planned("viz_box", ttl("Diagrama de caja", "Box plot"), "distribution", area = "visual", order = 3,
            kw(c("caja y bigotes", "boxplot", "atipicos", "cuartiles"), c("box and whiskers", "boxplot", "outliers", "quartiles"))),
    planned("viz_violin", ttl("Viol\u00edn", "Violin plot"), "distribution", area = "visual", order = 4,
            kw(c("violin"), c("violin"))),
    planned("viz_dots", ttl("Puntos y nube de lluvia", "Dot and raincloud plot"), "distribution", area = "visual", order = 5,
            kw(c("enjambre", "beeswarm", "raincloud", "jitter"), c("swarm", "beeswarm", "raincloud", "jitter"))),
    planned("viz_ridge", ttl("Crestas (ridgeline)", "Ridgeline"), "distribution", area = "visual", order = 6,
            kw(c("ridgeline", "joyplot", "varios grupos"), c("ridgeline", "joyplot", "several groups"))),
    planned("viz_qq", ttl("Gr\u00e1fico Q-Q", "Q-Q plot"), "distribution", area = "visual", order = 7,
            kw(c("normalidad", "cuantiles"), c("normality", "quantiles"))),

    # Visualización: relación
    planned("viz_scatter", ttl("Dispersi\u00f3n", "Scatter plot"), "relation", area = "visual", order = 1,
            kw(c("nube de puntos", "recta de regresion", "loess"), c("scatterplot", "regression line", "loess"))),
    planned("viz_pairs", ttl("Matriz de dispersi\u00f3n", "Scatter plot matrix"), "relation", area = "visual", order = 2,
            kw(c("pares de variables"), c("pairs plot"))),
    planned("viz_corrheat", ttl("Mapa de calor de correlaciones", "Correlation heatmap"), "relation", area = "visual", order = 3,
            kw(c("correlograma", "matriz de correlaciones"), c("correlogram", "correlation matrix"))),
    planned("viz_density2d", ttl("Densidad 2D", "2D density"), "relation", area = "visual", order = 4,
            kw(c("hexbin", "muchos puntos"), c("hexbin", "many points"))),

    # Visualización: comparación
    planned("viz_means", ttl("Barras de medias con IC", "Mean bar chart with CI"), "comparison", area = "visual", order = 1,
            kw(c("intervalo de confianza", "error tipico", "barras de error"), c("confidence interval", "standard error", "error bars"))),
    planned("viz_interaction", ttl("Gr\u00e1fico de medias e interacci\u00f3n", "Means and interaction plot"), "comparison", area = "visual", order = 2,
            kw(c("interaccion", "perfil de medias", "anova factorial"), c("interaction", "means profile", "factorial anova"))),
    planned("viz_lollipop", ttl("Piruleta (lollipop)", "Lollipop chart"), "comparison", area = "visual", order = 3,
            kw(c("ranking", "ordenar"), c("ranking", "sorted"))),
    planned("viz_profile", ttl("Perfiles (radar y coordenadas paralelas)", "Profiles (radar and parallel coordinates)"), "comparison",
            area = "visual", order = 4,
            kw(c("radar", "perfil psicometrico", "coordenadas paralelas", "ara\u00f1a"), c("radar", "spider", "psychometric profile", "parallel coordinates"))),

    # Visualización: composición
    planned("viz_bars", ttl("Barras de frecuencias", "Frequency bar chart"), "composition", area = "visual", order = 1,
            kw(c("barras apiladas", "porcentajes", "100%"), c("stacked bars", "percentages", "100%"))),
    planned("viz_mosaic", ttl("Mosaico", "Mosaic plot"), "composition", area = "visual", order = 2,
            kw(c("tabla de contingencia"), c("contingency table"))),
    planned("viz_pie", ttl("Sectores", "Pie chart"), "composition", area = "visual", order = 3,
            kw(c("tarta", "quesitos", "donut"), c("pie", "donut"))),

    # Visualización: evolución
    planned("viz_lines", ttl("L\u00edneas de medidas repetidas", "Repeated measures line chart"), "evolution", area = "visual", order = 1,
            kw(c("medidas repetidas", "longitudinal", "momentos"), c("repeated measures", "longitudinal", "time points"))),
    planned("viz_spaghetti", ttl("Trayectorias individuales", "Individual trajectories"), "evolution", area = "visual", order = 2,
            kw(c("spaghetti", "cambio individual"), c("spaghetti", "individual change")))
  )
}

# Índice para el buscador: una fila por análisis con su ruta en el menú y
# el texto en el que se busca.
search_index <- function(lang = "es", area = "analysis") {
  unname(lapply(list_analyses(area), function(a) {
    group <- if (a$menu %in% names(menu_groups())) tr(paste0("menu.", a$menu), lang)
      else localize(a$menu_title %||% a$menu, lang)
    words <- unlist(c(a$keywords[[lang]], if (lang != "es") a$keywords$es))
    list(id = a$id, title = localize(a$title, lang), group = group,
         available = a$status == "available",
         single = sum(vapply(list_analyses(area), function(b) b$menu == a$menu, logical(1))) == 1,
         terms = paste(c(localize(a$title, lang), words), collapse = " | "))
  }))
}

# Asistente "¿Qué gráfico uso?": situaciones y gráficos recomendados, según
# la clasificación por tipo de datos de data-to-viz.com.
assistant_map <- function() {
  list(
    one_num = c("viz_hist", "viz_density", "viz_box", "viz_dots", "viz_qq"),
    num_by_cat = c("viz_box", "viz_violin", "viz_dots", "viz_ridge", "viz_means"),
    two_num = c("viz_scatter", "viz_density2d"),
    many_num = c("viz_pairs", "viz_corrheat", "viz_profile"),
    one_cat = c("viz_bars", "viz_lollipop", "viz_pie"),
    two_cat = c("viz_bars", "viz_mosaic"),
    repeated = c("viz_lines", "viz_spaghetti", "viz_interaction")
  )
}
