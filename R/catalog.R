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

    # ANOVA
    planned("anova", ttl("ANOVA", "ANOVA"), "anova", order = 1,
            kw(c("analisis de varianza", "un factor", "factorial", "varios grupos", "post hoc", "tukey", "bonferroni", "games-howell",
                 "eta cuadrado", "omega cuadrado", "kruskal-wallis", "welch", "interaccion", "comparaciones multiples"),
               c("analysis of variance", "one-way", "factorial", "several groups", "post hoc", "tukey", "bonferroni", "games-howell",
                 "eta squared", "omega squared", "kruskal-wallis", "welch", "interaction", "multiple comparisons"))),
    planned("ancova", ttl("ANCOVA", "ANCOVA"), "anova", order = 2,
            kw(c("analisis de covarianza", "covariable", "medias ajustadas", "homogeneidad de pendientes"),
               c("analysis of covariance", "covariate", "adjusted means", "homogeneity of slopes"))),
    planned("manova", ttl("MANOVA", "MANOVA"), "anova", order = 3,
            kw(c("multivariado", "varias variables dependientes", "pillai", "lambda de wilks", "hotelling", "roy"),
               c("multivariate", "several dependent variables", "pillai", "wilks' lambda", "hotelling", "roy"))),

    # Regresión
    planned("correlation", ttl("Correlaci\u00f3n", "Correlation"), "regression", order = 1,
            kw(c("pearson", "spearman", "rho", "tau de kendall", "matriz de correlaciones", "asociacion entre variables", "relacion lineal"),
               c("pearson", "spearman", "rho", "kendall's tau", "correlation matrix", "association between variables", "linear relationship"))),
    planned("linreg", ttl("Regresi\u00f3n lineal", "Linear regression"), "regression", order = 2,
            kw(c("regresion multiple", "prediccion", "coeficientes", "r cuadrado", "beta estandarizado", "multicolinealidad", "vif",
                 "residuos", "jerarquica", "por pasos"),
               c("multiple regression", "prediction", "coefficients", "r squared", "standardized beta", "multicollinearity", "vif",
                 "residuals", "hierarchical", "stepwise"))),
    planned("logreg", ttl("Regresi\u00f3n log\u00edstica", "Logistic regression"), "regression", order = 3,
            kw(c("variable dicotomica", "binaria", "odds ratio", "razon de ventajas", "pseudo r cuadrado", "clasificacion", "curva roc"),
               c("dichotomous outcome", "binary", "odds ratio", "pseudo r squared", "classification", "roc curve"))),

    # Frecuencias
    planned("binomial", ttl("Prueba binomial", "Binomial test"), "frequencies", order = 1,
            kw(c("proporcion", "comparar proporcion con un valor", "dicotomica"),
               c("proportion", "compare proportion to a value", "dichotomous"))),
    planned("chisq_ind", ttl("Prueba \u03c7\u00b2 de independencia", "\u03c7\u00b2 test of independence"), "frequencies", order = 2,
            kw(c("chi cuadrado", "ji cuadrado", "tabla de contingencia", "tabla cruzada", "riesgo relativo", "odds ratio",
                 "razon de ventajas", "v de cramer", "phi", "fisher", "prueba exacta", "asociacion entre categoricas"),
               c("chi-square", "chi squared", "contingency table", "crosstab", "relative risk", "odds ratio",
                 "cramer's v", "phi", "fisher", "exact test", "association between categorical"))),
    planned("mcnemar", ttl("Prueba de McNemar", "McNemar test"), "frequencies", order = 3,
            kw(c("proporciones relacionadas", "dicotomica antes y despues", "pre-post categorica", "muestras relacionadas"),
               c("paired proportions", "dichotomous before and after", "categorical pre-post", "paired samples"))),

    # Psicometría
    planned("factor", ttl("An\u00e1lisis factorial", "Factor analysis"), "psychometrics", order = 1,
            kw(c("exploratorio", "confirmatorio", "afe", "afc", "cargas factoriales", "kmo", "bartlett", "analisis paralelo",
                 "rotacion", "oblimin", "varimax", "componentes principales", "estructura interna", "validez", "dimensionalidad"),
               c("exploratory", "confirmatory", "efa", "cfa", "factor loadings", "kmo", "bartlett", "parallel analysis",
                 "rotation", "oblimin", "varimax", "principal components", "internal structure", "validity", "dimensionality"))),
    planned("reliability", ttl("An\u00e1lisis de fiabilidad", "Reliability analysis"), "psychometrics", order = 2,
            kw(c("alfa de cronbach", "omega de mcdonald", "consistencia interna", "correlacion item-total", "si se elimina el item"),
               c("cronbach's alpha", "mcdonald's omega", "internal consistency", "item-total correlation", "if item dropped"))),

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
