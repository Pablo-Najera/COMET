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
    planned("manova", ttl("MANOVA", "MANOVA"), "anova", order = 2,
            kw(c("multivariado", "varias variables dependientes", "pillai", "lambda de wilks", "hotelling", "roy", "m de box"),
               c("multivariate", "several dependent variables", "pillai", "wilks' lambda", "hotelling", "roy", "box's m"))),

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
    planned("sem", ttl("Modelos de ecuaciones estructurales (SEM)", "Structural equation modeling (SEM)"), "sem", order = 1,
            kw(c("sem", "ecuaciones estructurales", "path analysis", "analisis de rutas", "mediacion", "moderacion",
                 "efecto indirecto", "variables latentes", "modelo de medida", "modelo estructural", "lavaan", "bootstrap"),
               c("sem", "structural equation", "path analysis", "mediation", "moderation", "indirect effect",
                 "latent variables", "measurement model", "structural model", "lavaan", "bootstrap"))),

    # Teoría de respuesta al ítem (módulo previsto)
    planned("irt_models", ttl("Modelos de TRI", "IRT models"), "irt", order = 1,
            kw(c("teoria de respuesta al item", "tri", "rasch", "1pl", "2pl", "3pl", "4pl", "respuesta graduada", "samejima",
                 "credito parcial", "escalas de calificacion", "modelo nominal", "multidimensional", "curva caracteristica",
                 "funcion de informacion", "theta", "ajuste de items", "mirt"),
               c("item response theory", "irt", "rasch", "1pl", "2pl", "3pl", "4pl", "graded response", "samejima",
                 "partial credit", "rating scale", "nominal model", "multidimensional", "item characteristic curve",
                 "information function", "theta", "item fit", "mirt"))),
    planned("irt_dif", ttl("Funcionamiento diferencial de los ítems (DIF)", "Differential item functioning (DIF)"), "irt",
            order = 2, kw(c("dif", "sesgo", "invarianza", "mantel-haenszel", "lord", "raju"),
                          c("dif", "bias", "invariance", "mantel-haenszel", "lord", "raju"))),
    planned("irt_linking", ttl("Equiparación", "Linking and equating"), "irt", order = 3,
            kw(c("equiparacion", "anclaje", "formas paralelas"), c("equating", "linking", "anchor items", "parallel forms"))),
    planned("irt_cat", ttl("Tests adaptativos (simulación)", "Computerized adaptive testing (simulation)"), "irt", order = 4,
            kw(c("tai", "cat", "test adaptativo informatizado", "banco de items"), c("cat", "adaptive testing", "item bank"))),

    # Modelos de diagnóstico cognitivo (módulo previsto)
    planned("cdm_models", ttl("Modelos de diagnóstico cognitivo", "Cognitive diagnosis models"), "cdm", order = 1,
            kw(c("cdm", "diagnostico cognitivo", "dina", "dino", "g-dina", "lcdm", "matriz q", "atributos", "perfiles",
                 "clases latentes"),
               c("cdm", "cognitive diagnosis", "dina", "dino", "g-dina", "lcdm", "q-matrix", "attributes", "profiles",
                 "latent classes"))),
    planned("cdm_q", ttl("Validación de la matriz Q", "Q-matrix validation"), "cdm", order = 2,
            kw(c("matriz q", "validacion empirica", "especificacion"), c("q-matrix", "empirical validation", "specification"))),
    planned("cdm_dif", ttl("DIF en modelos de diagnóstico cognitivo", "DIF in cognitive diagnosis models"), "cdm", order = 3,
            kw(c("dif", "sesgo", "invarianza"), c("dif", "bias", "invariance"))),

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
