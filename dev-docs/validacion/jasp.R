# Validación con JASP: ejecuta sus módulos (jasp-stats, versión 0.96.0) con los
# datos comunes y guarda todas las tablas, con todos sus decimales, en un JSON.
# Necesita los módulos instalados y sus fuentes en `src` (cómo, en README.md).
# Uso: Rscript dev-docs/validacion/jasp.R salida.json [carpeta de las fuentes]
suppressMessages(library(jaspTools))
arg <- commandArgs(TRUE); src <- if (length(arg) > 1) arg[2] else "/tmp/src"
mods <- c("jaspTTests", "jaspAnova", "jaspRegression", "jaspFrequencies", "jaspFactor", "jaspReliability", "jaspDescriptives")
setPkgOption("module.dirs", file.path(src, mods)); setPkgOption("reinstall.modules", FALSE)
d <- utils::read.csv(Sys.getenv("DATOS", "dev-docs/validacion/datos/validacion.csv"))
for (v in c("g2", "g3", "bin", "nom", "dic1", "dic2", "dic3")) d[[v]] <- factor(d[[v]])
d$ord <- factor(d$ord, ordered = TRUE)
for (j in 1:9) d[[paste0("o", j)]] <- factor(d[[paste0("i", j)]], ordered = TRUE)  # los ítems, como ordinales
# Opciones por defecto: las del formulario y las que comparten varios análisis.
comunes <- function(mod) {
  f <- list.files(file.path(src, mod, "inst/qml/common"), "qml$", full.names = TRUE, recursive = TRUE)
  f <- f[!grepl("ayesian|Time|Flex", f)]
  o <- unlist(lapply(f, function(x) tryCatch(jaspTools:::readQML(x), error = function(e) list())), recursive = FALSE)
  o[!duplicated(names(o))]
}
opciones <- function(a, mod, set) {
  o <- c(analysisOptions(a), comunes(mod)); o <- o[!duplicated(names(o))]
  # Textos con la ayuda pegada (fallo del lector de opciones): solo el valor.
  o <- lapply(o, function(x) if (is.character(x) && length(x) == 1) sub(",(info|label):.*$", "", x) else x)
  for (n in names(set)) o[[n]] <- set[[n]]
  o
}
mt <- function(...) lapply(list(...), function(x) list(components = x))
bloques <- function(...) { b <- list(...); lapply(seq_along(b), function(k) list(components = b[[k]], name = paste0("model", k - 1), title = paste("Model", k - 1))) }
it <- paste0("i", 1:9)
F3 <- lapply(1:3, function(k) list(indicators = as.list(it[3 * k - 2:0]), name = paste0("Factor", k), title = paste("Factor", k), types = rep("scale", 3)))
RM6 <- c("t1k1", "t1k2", "t1k3", "t2k1", "t2k2", "t2k3")
RMF <- list(list(name = "tiempo", levels = c("t1", "t2")), list(name = "tarea", levels = c("k1", "k2", "k3")))
es <- list(effectSizeEstimates = TRUE, effectSizeEtaSquared = TRUE, effectSizePartialEtaSquared = TRUE, effectSizeOmegaSquared = TRUE, effectSizePartialOmegaSquared = TRUE, effectSizeGeneralEtaSquared = TRUE, effectSizeCi = TRUE)
ph <- list(postHocCorrectionTukey = TRUE, postHocCorrectionScheffe = TRUE, postHocCorrectionBonferroni = TRUE, postHocCorrectionHolm = TRUE, postHocCi = TRUE, postHocTypeStandardEffectSize = TRUE, postHocEffectSize = TRUE)
des <- list(valid = TRUE, missing = TRUE, quartiles = TRUE, percentiles = TRUE, percentileValues = c(10, 90), mode = TRUE, median = TRUE, meanArithmetic = TRUE, skewness = TRUE, kurtosis = TRUE, shapiroWilkTest = TRUE,
  sum = TRUE, sd = TRUE, coefficientOfVariation = TRUE, iqr = TRUE, variance = TRUE, range = TRUE, minimum = TRUE, maximum = TRUE, seMean = TRUE, meanCi = TRUE)
A <- function(a, mod, ...) list(a = a, mod = mod, o = list(...))
casos <- list(
  descriptivos = A("Descriptives", "jaspDescriptives", variables = c("y1", "y3", "edad"), variables.types = rep("scale", 3), paretoAddCountVariable = "", des),
  descriptivos_tipo6 = A("Descriptives", "jaspDescriptives", variables = c("y1", "y3", "edad"), variables.types = rep("scale", 3), paretoAddCountVariable = "", des, quantilesType = 6),
  descriptivos_grupo = A("Descriptives", "jaspDescriptives", variables = c("y1", "y3"), variables.types = rep("scale", 2), paretoAddCountVariable = "", splitBy = "g3", des),
  frecuencias = A("Descriptives", "jaspDescriptives", variables = c("g3", "ord"), variables.types = c("nominal", "ordinal"), paretoAddCountVariable = "", frequencyTables = TRUE, frequencyTablesMaximumDistinctValues = 10),
  t_una = A("TTestOneSample", "jaspTTests", dependent = c("y1"), testValue = 50, wilcoxon = TRUE, meanDifference = TRUE, meanDifferenceCi = TRUE, effectSize = TRUE, effectSizeCi = TRUE, normalityTest = TRUE, descriptives = TRUE),
  t_una_y3 = A("TTestOneSample", "jaspTTests", dependent = c("y3"), testValue = 3, wilcoxon = TRUE, meanDifference = TRUE, meanDifferenceCi = TRUE, effectSize = TRUE, effectSizeCi = TRUE),
  t_ind = A("TTestIndependentSamples", "jaspTTests", dependent = c("y1", "y3"), group = "g2", welch = TRUE, mannWhitneyU = TRUE, meanDifference = TRUE, meanDifferenceCi = TRUE, effectSize = TRUE, effectSizeCi = TRUE, normalityTest = TRUE, equalityOfVariancesTest = TRUE, descriptives = TRUE),
  t_ind_g = A("TTestIndependentSamples", "jaspTTests", dependent = c("y1", "y3"), group = "g2", effectSize = TRUE, effectSizeCi = TRUE, effectSizeType = "hedges", equalityOfVariancesTest = TRUE, equalityOfVariancesTestType = "levene"),
  t_ind_mediana = A("TTestIndependentSamples", "jaspTTests", dependent = c("y1", "y3"), group = "g2", equalityOfVariancesTest = TRUE, equalityOfVariancesTestType = "brownForsythe"),
  t_ind_mayor = A("TTestIndependentSamples", "jaspTTests", dependent = c("y1"), group = "g2", welch = TRUE, mannWhitneyU = TRUE, meanDifference = TRUE, meanDifferenceCi = TRUE, alternative = "less"),
  t_rel = A("TTestPairedSamples", "jaspTTests", pairs = list(c("t1k1", "t2k1"), c("likert1", "likert2")), wilcoxon = TRUE, meanDifference = TRUE, meanDifferenceCi = TRUE, effectSize = TRUE, effectSizeCi = TRUE, normalityTest = TRUE, descriptives = TRUE),
  anova_uno = A("Anova", "jaspAnova", dependent = "y1", fixedFactors = "g3", modelTerms = mt("g3"), es, ph, homogeneityTests = TRUE, homogeneityCorrectionBrown = TRUE, homogeneityCorrectionWelch = TRUE, postHocTerms = list("g3"), postHocTypeGames = TRUE, kruskalWallisFactors = "g3", kruskalEffectSizeEstimates = TRUE, kruskalEpsilon = TRUE, kruskalEta = TRUE, postHocTypeDunn = TRUE),
  kruskal_y3 = A("Anova", "jaspAnova", dependent = "y3", fixedFactors = "g3", modelTerms = mt("g3"), kruskalWallisFactors = "g3", postHocTerms = list("g3"), postHocTypeDunn = TRUE, postHocCorrectionTukey = FALSE),
  anova_dos = A("Anova", "jaspAnova", dependent = "y1", fixedFactors = c("g2", "g3"), modelTerms = mt("g2", "g3", c("g2", "g3")), es, ph, homogeneityTests = TRUE, postHocTerms = list("g3"), simpleMainEffectFactor = "g2", simpleMainEffectModeratorFactorOne = "g3", marginalMeanTerms = list("g3"), descriptives = TRUE),
  anova_dos_ss2 = A("Anova", "jaspAnova", dependent = "y1", fixedFactors = c("g2", "g3"), modelTerms = mt("g2", "g3", c("g2", "g3")), es, sumOfSquares = "type2"),
  anova_dos_ss1 = A("Anova", "jaspAnova", dependent = "y1", fixedFactors = c("g2", "g3"), modelTerms = mt("g2", "g3", c("g2", "g3")), es, sumOfSquares = "type1"),
  ancova = A("Ancova", "jaspAnova", dependent = "y1", fixedFactors = c("g2", "g3"), covariates = "edad", modelTerms = mt("g2", "g3", "edad", c("g2", "g3")), es, ph, homogeneityTests = TRUE, postHocTerms = list("g3"), marginalMeanTerms = list("g3")),
  anova_rm = A("AnovaRepeatedMeasures", "jaspAnova", repeatedMeasuresFactors = RMF, repeatedMeasuresCells = RM6, withinModelTerms = mt("tiempo", "tarea", c("tiempo", "tarea")), es, ph, sphericityTests = TRUE, sphericityCorrectionNone = TRUE, sphericityCorrectionGreenhouseGeisser = TRUE, sphericityCorrectionHuynhFeldt = TRUE, postHocTerms = list("tarea")),
  anova_mixto = A("AnovaRepeatedMeasures", "jaspAnova", repeatedMeasuresFactors = RMF, repeatedMeasuresCells = RM6, betweenSubjectFactors = "g3", withinModelTerms = mt("tiempo", "tarea", c("tiempo", "tarea")), betweenModelTerms = mt("g3"), es, sphericityTests = TRUE, sphericityCorrectionNone = TRUE, sphericityCorrectionGreenhouseGeisser = TRUE, sphericityCorrectionHuynhFeldt = TRUE, homogeneityTests = TRUE),
  friedman = A("AnovaRepeatedMeasures", "jaspAnova", repeatedMeasuresFactors = RMF[2], repeatedMeasuresCells = RM6[1:3], withinModelTerms = mt("tarea"), friedmanWithinFactor = "tarea", conoverTest = TRUE),
  manova = A("Manova", "jaspAnova", dependent = c("y1", "y2", "y3"), fixedFactors = "g3", modelTerms = mt("g3"), testPillai = TRUE, testWilks = TRUE, testHotellingLawley = TRUE, testRoy = TRUE, boxMTest = TRUE, shapiroTest = TRUE, anovaTables = TRUE),
  correlacion = A("Correlation", "jaspRegression", variables = c("y1", "y2", "y3", "likert1"), spearman = TRUE, kendallsTauB = TRUE, ci = TRUE, sampleSize = TRUE, covariance = TRUE, assumptionCheckMultivariateMardia = TRUE),
  correlacion_mayor = A("Correlation", "jaspRegression", variables = c("y1", "y2", "y3"), spearman = TRUE, kendallsTauB = TRUE, ci = TRUE, alternative = "greater"),
  parcial = A("Correlation", "jaspRegression", variables = c("y1", "y2", "y3"), partialOutVariables = c("edad", "x1"), spearman = TRUE, kendallsTauB = TRUE, ci = TRUE, sampleSize = TRUE),
  lineal = A("RegressionLinear", "jaspRegression", dependent = "dv", covariates = c("x1", "x2", "edad"), factors = "g2", modelTerms = bloques(c("x1", "x2"), c("x1", "x2", "edad", "g2")), rSquaredChange = TRUE, fChange = TRUE, modelAICBIC = TRUE, residualDurbinWatson = TRUE, coefficientCi = TRUE, collinearityStatistic = TRUE, partAndPartialCorrelation = TRUE, residualCasewiseDiagnostic = FALSE),
  lineal_cook = A("RegressionLinear", "jaspRegression", dependent = "dv", covariates = c("x1", "x2", "edad"), factors = "g2", modelTerms = bloques(c("x1", "x2"), c("x1", "x2", "edad", "g2")), residualCasewiseDiagnostic = TRUE, residualCasewiseDiagnosticType = "allCases", residualStatistic = TRUE),
  log_bin = A("RegressionLogistic", "jaspRegression", dependent = "bin", covariates = c("x1", "edad"), factors = "g2", modelTerms = bloques(c("x1"), c("x1", "edad", "g2")), oddsRatio = TRUE, coefficientCi = TRUE, coefficientCiAsOddsRatio = FALSE, multicollinearity = TRUE, confusionMatrix = TRUE, accuracy = TRUE, auc = TRUE, sensitivity = TRUE, specificity = TRUE, residualCasewiseDiagnostic = FALSE),
  log_ord = A("GeneralizedLinearModel", "jaspRegression", dependent = "ord", covariates = "x1", factors = "g2", modelTerms = list(list(components = "x1", isNuisance = FALSE), list(components = "g2", isNuisance = FALSE)), family = "other", otherGlmModel = "ordinalLogistic", link = "logit", coefficientCi = TRUE),
  log_bin_perfil = A("GeneralizedLinearModel", "jaspRegression", dependent = "bin", covariates = "x1", factors = "g2", modelTerms = list(list(components = "x1", isNuisance = FALSE), list(components = "g2", isNuisance = FALSE)), family = "bernoulli", link = "logit", coefficientCi = TRUE),
  log_multi = A("GeneralizedLinearModel", "jaspRegression", dependent = "nom", covariates = "x1", factors = "g2", modelTerms = list(list(components = "x1", isNuisance = FALSE), list(components = "g2", isNuisance = FALSE)), family = "other", otherGlmModel = "multinomialLogistic", link = "logit", coefficientCi = TRUE),
  log_firth = A("GeneralizedLinearModel", "jaspRegression", dependent = "bin", covariates = "x1", factors = "g2", modelTerms = list(list(components = "x1", isNuisance = FALSE), list(components = "g2", isNuisance = FALSE)), family = "other", otherGlmModel = "firthLogistic", link = "logit", coefficientCi = TRUE),
  binomial = A("BinomialTest", "jaspFrequencies", variables = c("g3", "bin"), testValue = "0.4", ci = TRUE),
  bondad = A("MultinomialTest", "jaspFrequencies", factor = "g3", testValues = "equal", descriptivesTable = TRUE, descriptivesTableCi = TRUE),
  independencia = A("ContingencyTables", "jaspFrequencies", rows = "g3", columns = "ord", likelihoodRatio = TRUE, contingencyCoefficient = TRUE, phiAndCramersV = TRUE, gamma = TRUE, somersD = TRUE, kendallsTauB = TRUE, kendallsTauC = TRUE, countsExpected = TRUE, residualsPearson = TRUE, residualsStandardized = TRUE, percentagesRow = TRUE, percentagesColumn = TRUE, percentagesTotal = TRUE),
  independencia2x2 = A("ContingencyTables", "jaspFrequencies", rows = "g2", columns = "bin", chiSquaredContinuityCorrection = TRUE, likelihoodRatio = TRUE, oddsRatio = TRUE, oddsRatioAsLogOdds = FALSE, contingencyCoefficient = TRUE, phiAndCramersV = TRUE),
  mantel = A("ContingencyTables", "jaspFrequencies", rows = "g2", columns = "bin", layers = list(list(name = "Layer 1", variables = "g3")), cochranAndMantel = TRUE),
  fiabilidad = A("unidimensionalReliabilityFrequentist", "jaspReliability", variables = it, scaleOmega = TRUE, scaleAlpha = TRUE, scaleLambda2 = TRUE, scaleSplithalf = TRUE, averageInterItemCorrelation = TRUE, scaleMean = TRUE, scaleVar = TRUE, scaleSd = TRUE, itemDeletedOmega = TRUE, itemDeletedAlpha = TRUE, itemRestCorrelation = TRUE, itemMean = TRUE, itemSd = TRUE, omegaEstimationMethod = "cfa", naAction = "listwise"),
  fiabilidad_pfa = A("unidimensionalReliabilityFrequentist", "jaspReliability", variables = it, scaleOmega = TRUE, scaleAlpha = TRUE, itemDeletedOmega = TRUE, omegaEstimationMethod = "pfa", naAction = "listwise"),
  acuerdo = A("raterAgreement", "jaspReliability", variables = c("j1", "j2", "j3"), dataStructure = "ratersInColumns", krippendorffsAlphaMethod = "nominal", setSeed = TRUE),
  acuerdo_pond = A("raterAgreement", "jaspReliability", variables = c("j1", "j2", "j3"), dataStructure = "ratersInColumns", cohensKappaType = "weighted", weightType = "quadratic", krippendorffsAlphaMethod = "ordinal", setSeed = TRUE),
  acuerdo_lineal = A("raterAgreement", "jaspReliability", variables = c("j1", "j2", "j3"), dataStructure = "ratersInColumns", cohensKappaType = "weighted", weightType = "linear", krippendorffsAlphaMethod = "interval", setSeed = TRUE),
  afe_ml = A("exploratoryFactorAnalysis", "jaspFactor", variables = it, factorCountMethod = "manual", manualNumberOfFactors = 3, factoringMethod = "maximumLikelihood", rotationMethod = "oblique", obliqueSelector = "oblimin", orthogonalSelector = "none", factorCorrelations = TRUE, fitIndices = TRUE, kaiserMeyerOlkinTest = TRUE, bartlettTest = TRUE, mardiaTest = TRUE, naAction = "listwise", baseDecompositionOn = "correlationMatrix", orderLoadingsBy = "variables"),
  afe_varimax = A("exploratoryFactorAnalysis", "jaspFactor", variables = it, factorCountMethod = "manual", manualNumberOfFactors = 3, factoringMethod = "maximumLikelihood", rotationMethod = "orthogonal", orthogonalSelector = "varimax", factorCorrelations = FALSE, fitIndices = TRUE, naAction = "listwise", baseDecompositionOn = "correlationMatrix", orderLoadingsBy = "variables"),
  afe_promax = A("exploratoryFactorAnalysis", "jaspFactor", variables = it, factorCountMethod = "manual", manualNumberOfFactors = 3, factoringMethod = "maximumLikelihood", rotationMethod = "oblique", obliqueSelector = "promax", factorCorrelations = TRUE, naAction = "listwise", baseDecompositionOn = "correlationMatrix", orderLoadingsBy = "variables"),
  afc = A("confirmatoryFactorAnalysis", "jaspFactor", factors = F3, group = "", estimator = "ml", naAction = "listwise", modelIdentification = "factorVariance", standardized = "all", fitMeasures = TRUE, reliability = TRUE, ave = TRUE, rSquared = TRUE, modificationIndices = TRUE),
  afc_fiml = A("confirmatoryFactorAnalysis", "jaspFactor", factors = F3, group = "", estimator = "ml", naAction = "fiml", modelIdentification = "factorVariance", standardized = "all", fitMeasures = TRUE),
  afc_wlsmv = A("confirmatoryFactorAnalysis", "jaspFactor", factors = lapply(F3, function(f) { f$types <- rep("ordinal", 3); f$indicators <- as.list(sub("i", "o", unlist(f$indicators))); f }), group = "", estimator = "wlsmv", naAction = "listwise", modelIdentification = "factorVariance", standardized = "all", fitMeasures = TRUE),
  afc_orden2 = A("confirmatoryFactorAnalysis", "jaspFactor", factors = F3, secondOrder = as.list(paste("Factor", 1:3)), group = "", estimator = "ml", naAction = "listwise", modelIdentification = "factorVariance", standardized = "all", fitMeasures = TRUE, reliability = TRUE),
  afc_mlr = A("confirmatoryFactorAnalysis", "jaspFactor", factors = F3, group = "", estimator = "mlr", naAction = "listwise", modelIdentification = "factorVariance", standardized = "all", fitMeasures = TRUE),
  afc_invarianza = A("confirmatoryFactorAnalysis", "jaspFactor", factors = F3, group = "g2", invarianceTesting = "scalar", estimator = "ml", naAction = "listwise", modelIdentification = "factorVariance", standardized = "all", fitMeasures = TRUE, meanStructure = TRUE))
for (k in c("icc1", "icc2", "icc3")) for (m in c(FALSE, TRUE))
  casos[[paste0("cci_", k, if (m) "k")]] <- A("intraclassCorrelation", "jaspReliability", variables = c("j1", "j2", "j3"), iccType = k, averagedRating = m)
# Contrastes planificados: uno por tipo.
for (k in c("deviation", "simple", "difference", "Helmert", "repeated", "polynomial"))
  casos[[paste0("contraste_", k)]] <- A("Anova", "jaspAnova", dependent = "y1", fixedFactors = "g3", modelTerms = mt("g3"), contrasts = list(list(contrast = k, variable = "g3")), contrastCi = TRUE)
# Las listas de opciones sin nombre (es, ph, des) se unen a las demás.
plana <- function(o) { r <- list(); for (k in seq_along(o)) if (is.null(names(o)) || !nzchar(names(o)[k])) r <- c(r, o[[k]]) else r[names(o)[k]] <- o[k]; r }
tablas <- function(x, ruta = character(0)) {
  if (!is.list(x)) return(list())
  if (!is.null(x$schema) && !is.null(x$data)) return(stats::setNames(list(list(titulo = x$title, columnas = lapply(x$schema$fields, function(f) f[c("name", "title", "overTitle")]), datos = x$data, notas = lapply(x$footnotes, `[[`, "text"))), paste(ruta, collapse = "/")))
  r <- list(); for (n in names(x)) if (n != ".meta") r <- c(r, tablas(x[[n]], c(ruta, n))); r
}
errores <- function(x) { if (!is.list(x)) return(NULL); c(if (is.character(x$errorMessage)) x$errorMessage, if (is.list(x$error)) x$error$errorMessage, unlist(lapply(x[setdiff(names(x), c("error", ".meta", "data", "schema"))], errores))) }
`%||%` <- function(a, b) if (is.null(a)) b else a
sel <- if (length(arg) > 2) arg[3:length(arg)] else names(casos)
res <- list()
for (n in sel) {
  k <- casos[[n]]
  r <- tryCatch({ o <- opciones(k$a, k$mod, plana(k$o)); suppressWarnings(suppressMessages({ utils::capture.output(z <- runAnalysis(k$a, d, o, view = FALSE, quiet = TRUE)); z })) }, error = function(e) e)
  if (inherits(r, "error")) { cat(n, ": ERROR", conditionMessage(r), "\n"); res[[n]] <- list(analisis = k$a, error = conditionMessage(r)); next }
  t <- tablas(r$results); e <- unique(gsub("<br>|<[^>]+>", " ", errores(r$results)))
  cat(n, ":", length(t), "tablas", if (length(e)) paste("| AVISO:", paste(substr(e, 1, 230), collapse = " // ")), "\n")
  res[[n]] <- list(analisis = k$a, opciones = plana(k$o), tablas = t, errores = e)
}
jsonlite::write_json(list(programa = "JASP", version = "0.96.0", R = R.version.string, casos = res), arg[1], auto_unbox = TRUE, digits = 15, na = "null", null = "null")
