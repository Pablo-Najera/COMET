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
    analysis_ttest_one(),
    analysis_ttest_ind(),
    analysis_ttest_paired(),

    # ANOVA (un único análisis para diseños entre grupos, de medidas repetidas,
    # mixtos y con covariables)
    analysis_anova(),
    analysis_manova(),

    # Regresión
    analysis_correlation(),
    analysis_linreg(),
    analysis_logreg(),
    # Frecuencias
    analysis_binomial(),
    analysis_chisq_gof(),
    analysis_chisq_ind(),
    analysis_mcnemar(),

    # Psicometría
    analysis_items(),
    analysis_dimensionality(),
    analysis_factor(),
    analysis_norms(),
    analysis_agreement(),

    # Modelos de ecuaciones estructurales (sustituye a Path analysis)
    analysis_sem(),

    # Teoría de respuesta al ítem (módulo previsto)
    planned("irt_models", ttl("Modelos de TRI", "IRT models"), "irt", order = 1,
            kw(c("teoria de respuesta al item", "tri", "rasch", "1pl", "2pl", "3pl", "4pl", "respuesta graduada", "samejima",
                 "credito parcial", "escalas de calificacion", "modelo nominal", "multidimensional", "curva caracteristica",
                 "funcion de informacion", "theta", "ajuste de items", "mirt"),
               c("item response theory", "irt", "rasch", "1pl", "2pl", "3pl", "4pl", "graded response", "samejima",
                 "partial credit", "rating scale", "nominal model", "multidimensional", "item characteristic curve",
                 "information function", "theta", "item fit", "mirt"))),
    planned("irt_dif", ttl("Funcionamiento diferencial de los \u00edtems (DIF)", "Differential item functioning (DIF)"), "irt",
            order = 2, kw(c("dif", "sesgo", "invarianza", "mantel-haenszel", "lord", "raju"),
                          c("dif", "bias", "invariance", "mantel-haenszel", "lord", "raju"))),
    planned("irt_linking", ttl("Equiparaci\u00f3n", "Linking and equating"), "irt", order = 3,
            kw(c("equiparacion", "anclaje", "formas paralelas"), c("equating", "linking", "anchor items", "parallel forms"))),
    planned("irt_cat", ttl("Tests adaptativos (simulaci\u00f3n)", "Computerized adaptive testing (simulation)"), "irt", order = 4,
            kw(c("tai", "cat", "test adaptativo informatizado", "banco de items"), c("cat", "adaptive testing", "item bank"))),

    # Modelos de diagnóstico cognitivo (módulo previsto)
    planned("cdm_models", ttl("Modelos de diagn\u00f3stico cognitivo", "Cognitive diagnosis models"), "cdm", order = 1,
            kw(c("cdm", "diagnostico cognitivo", "dina", "dino", "g-dina", "lcdm", "matriz q", "atributos", "perfiles",
                 "clases latentes"),
               c("cdm", "cognitive diagnosis", "dina", "dino", "g-dina", "lcdm", "q-matrix", "attributes", "profiles",
                 "latent classes"))),
    planned("cdm_q", ttl("Validaci\u00f3n de la matriz Q", "Q-matrix validation"), "cdm", order = 2,
            kw(c("matriz q", "validacion empirica", "especificacion"), c("q-matrix", "empirical validation", "specification"))),
    planned("cdm_dif", ttl("DIF en modelos de diagn\u00f3stico cognitivo", "DIF in cognitive diagnosis models"), "cdm", order = 3,
            kw(c("dif", "sesgo", "invarianza"), c("dif", "bias", "invariance"))),

    # Agrupación y clasificación (módulos previstos)
    planned("clustering", ttl("Agrupaci\u00f3n", "Clustering"), "clustering", order = 1,
            kw(c("agrupacion", "conglomerados", "cluster", "perfiles latentes", "lpa", "clases latentes", "lca", "k-medias",
                 "k-means", "dbscan", "jerarquico", "mezclas"),
               c("clustering", "cluster analysis", "latent profile", "lpa", "latent class", "lca", "k-means", "dbscan",
                 "hierarchical", "mixture"))),
    planned("classification", ttl("Clasificaci\u00f3n", "Classification"), "classification", order = 1,
            kw(c("clasificacion", "discriminante", "arboles de decision", "prediccion de grupos"),
               c("classification", "discriminant", "decision trees", "group prediction"))),

    # Diseños de caso único (módulo previsto)
    planned("single_case", ttl("Dise\u00f1os de caso \u00fanico (N = 1)", "Single-case designs (N = 1)"), "single_case", order = 1,
            kw(c("caso unico", "n = 1", "n=1", "n de 1", "ab", "abab", "linea base multiple", "tau-u", "nap", "pnd", "analisis visual", "series temporales"),
               c("single case", "single-case", "n-of-1", "n = 1", "ab", "abab", "multiple baseline", "tau-u", "nap", "pnd", "visual analysis"))),

    # Otros módulos previstos
    planned("mixed", ttl("Modelos mixtos", "Mixed models"), "mixed", order = 1,
            kw(c("modelos mixtos", "multinivel", "jerarquicos", "hlm", "efectos aleatorios", "lme4"),
               c("mixed models", "multilevel", "hierarchical linear", "hlm", "random effects", "lme4"))),
    planned("state_space", ttl("Modelos de estado-espacio", "State-space models"), "state_space", order = 1,
            kw(c("estado-espacio", "espacio de estados", "kalman", "series temporales", "datos intensivos"),
               c("state space", "kalman", "time series", "intensive longitudinal"))),
    planned("meta", ttl("Meta-an\u00e1lisis", "Meta-analysis"), "meta", order = 1,
            kw(c("metaanalisis", "meta-analisis", "forest plot", "tama\u00f1o del efecto", "heterogeneidad", "sesgo de publicacion"),
               c("meta-analysis", "forest plot", "effect size", "heterogeneity", "publication bias"))),

    # QUALI, análisis cualitativo: se abre en su propia ventana (R/app_quali.R)
    comet_analysis("qualitative", ttl("QUALI: an\u00e1lisis cualitativo", "QUALI: qualitative analysis"), "qualitative", order = 1, status = "window",
                   keywords = kw(c("quali", "cualitativo", "entrevistas", "codificar", "codigos", "categorias", "libro de codigos", "analisis tematico",
                                   "analisis de contenido", "teoria fundamentada", "grupos focales", "transcripciones", "memos", "nube de palabras",
                                   "coocurrencias", "atlas.ti", "nvivo", "maxqda"),
                                 c("quali", "qualitative", "interviews", "coding", "codes", "categories", "codebook", "thematic analysis", "content analysis",
                                   "grounded theory", "focus groups", "transcripts", "memos", "word cloud", "co-occurrence", "atlas.ti", "nvivo",
                                   "maxqda"))),

    # Visualización: distribución
    viz_entry("viz_hist", ttl("Histograma", "Histogram"), "distribution", area = "visual", order = 1,
            kw(c("distribucion", "frecuencias"), c("distribution", "frequencies"))),
    viz_entry("viz_density", ttl("Densidad", "Density"), "distribution", area = "visual", order = 2,
            kw(c("curva de densidad", "kernel"), c("density curve", "kernel"))),
    viz_entry("viz_box", ttl("Diagrama de caja", "Box plot"), "distribution", area = "visual", order = 3,
            kw(c("caja y bigotes", "boxplot", "atipicos", "cuartiles"), c("box and whiskers", "boxplot", "outliers", "quartiles"))),
    viz_entry("viz_violin", ttl("Viol\u00edn", "Violin plot"), "distribution", area = "visual", order = 4,
            kw(c("violin"), c("violin"))),
    viz_entry("viz_dots", ttl("Puntos y nube de lluvia", "Dot and raincloud plot"), "distribution", area = "visual", order = 5,
            kw(c("enjambre", "beeswarm", "raincloud", "jitter"), c("swarm", "beeswarm", "raincloud", "jitter"))),
    viz_entry("viz_ridge", ttl("Crestas (ridgeline)", "Ridgeline"), "distribution", area = "visual", order = 6,
            kw(c("ridgeline", "joyplot", "varios grupos"), c("ridgeline", "joyplot", "several groups"))),
    viz_entry("viz_qq", ttl("Gr\u00e1fico Q-Q", "Q-Q plot"), "distribution", area = "visual", order = 7,
            kw(c("normalidad", "cuantiles"), c("normality", "quantiles"))),

    # Visualización: relación
    viz_entry("viz_scatter", ttl("Dispersi\u00f3n", "Scatter plot"), "relation", area = "visual", order = 1,
            kw(c("nube de puntos", "recta de regresion", "loess"), c("scatterplot", "regression line", "loess"))),
    viz_entry("viz_pairs", ttl("Matriz de dispersi\u00f3n", "Scatter plot matrix"), "relation", area = "visual", order = 2,
            kw(c("pares de variables"), c("pairs plot"))),
    viz_entry("viz_corrheat", ttl("Mapa de calor de correlaciones", "Correlation heatmap"), "relation", area = "visual", order = 3,
            kw(c("correlograma", "matriz de correlaciones"), c("correlogram", "correlation matrix"))),
    viz_entry("viz_density2d", ttl("Densidad 2D", "2D density"), "relation", area = "visual", order = 4,
            kw(c("hexbin", "muchos puntos"), c("hexbin", "many points"))),

    # Visualización: comparación
    viz_entry("viz_means", ttl("Barras de medias con IC", "Mean bar chart with CI"), "comparison", area = "visual", order = 1,
            kw(c("intervalo de confianza", "error tipico", "barras de error"), c("confidence interval", "standard error", "error bars"))),
    viz_entry("viz_interaction", ttl("Gr\u00e1fico de medias e interacci\u00f3n", "Means and interaction plot"), "comparison", area = "visual", order = 2,
            kw(c("interaccion", "perfil de medias", "anova factorial"), c("interaction", "means profile", "factorial anova"))),
    viz_entry("viz_lollipop", ttl("Piruleta (lollipop)", "Lollipop chart"), "comparison", area = "visual", order = 3,
            kw(c("ranking", "ordenar"), c("ranking", "sorted"))),
    viz_entry("viz_profile", ttl("Perfiles (radar y coordenadas paralelas)", "Profiles (radar and parallel coordinates)"), "comparison",
            area = "visual", order = 4,
            kw(c("radar", "perfil psicometrico", "coordenadas paralelas", "ara\u00f1a"), c("radar", "spider", "psychometric profile", "parallel coordinates"))),

    # Visualización: composición
    viz_entry("viz_bars", ttl("Barras de frecuencias", "Frequency bar chart"), "composition", area = "visual", order = 1,
            kw(c("barras apiladas", "porcentajes", "100%"), c("stacked bars", "percentages", "100%"))),
    viz_entry("viz_mosaic", ttl("Mosaico", "Mosaic plot"), "composition", area = "visual", order = 2,
            kw(c("tabla de contingencia"), c("contingency table"))),
    viz_entry("viz_pie", ttl("Sectores", "Pie chart"), "composition", area = "visual", order = 3,
            kw(c("tarta", "quesitos", "donut"), c("pie", "donut"))),

    # Visualización: evolución
    viz_entry("viz_lines", ttl("L\u00edneas de medidas repetidas", "Repeated measures line chart"), "evolution", area = "visual", order = 1,
            kw(c("medidas repetidas", "longitudinal", "momentos"), c("repeated measures", "longitudinal", "time points"))),
    viz_entry("viz_spaghetti", ttl("Trayectorias individuales", "Individual trajectories"), "evolution", area = "visual", order = 2,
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
         available = a$status %in% c("available", "window"),
         single = sum(vapply(list_analyses(area), function(b) b$menu == a$menu, logical(1))) == 1,
         terms = paste(c(localize(a$title, lang), words), collapse = " | "))
  }))
}

