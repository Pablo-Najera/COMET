# Validación con jamovi: ejecuta su motor (paquete jmv) con los datos comunes y
# guarda todas las tablas, con todos sus decimales, en un JSON.
# Uso: Rscript dev-docs/validacion/jamovi.R salida.json
library(jmv)
out <- commandArgs(TRUE)[1]
d <- utils::read.csv(Sys.getenv("DATOS", "dev-docs/validacion/datos/validacion.csv"))
nom <- function(x) factor(x); ord <- function(x) factor(x, ordered = TRUE)
for (v in c("g2", "g3", "bin", "nom", "dic1", "dic2", "dic3")) d[[v]] <- nom(d[[v]])
for (v in c("ord")) d[[v]] <- ord(d[[v]])
it <- paste0("i", 1:9)
rmc <- function(...) list(...)
RM6 <- c("t1k1", "t1k2", "t1k3", "t2k1", "t2k2", "t2k3")
CELLS <- lapply(RM6, function(m) list(measure = m, cell = c(paste0("t", substr(m, 2, 2)), paste0("k", substr(m, 4, 4)))))
RMF <- list(list(label = "tiempo", levels = c("t1", "t2")), list(label = "tarea", levels = c("k1", "k2", "k3")))
casos <- list(
  descriptivos = quote(descriptives(d, vars = vars(y1, y3, edad), n = TRUE, missing = TRUE, mean = TRUE, median = TRUE, mode = TRUE, sum = TRUE, sd = TRUE,
    variance = TRUE, range = TRUE, min = TRUE, max = TRUE, se = TRUE, ci = TRUE, iqr = TRUE, skew = TRUE, kurt = TRUE, sw = TRUE, pc = TRUE, pcValues = "10,25,50,75,90")),
  descriptivos_grupo = quote(descriptives(d, vars = vars(y1, y3), splitBy = vars(g3), se = TRUE, skew = TRUE, kurt = TRUE, sw = TRUE, pc = TRUE)),
  t_una = quote(ttestOneS(d, vars = vars(y1, y3), testValue = 50, wilcoxon = TRUE, norm = TRUE, meanDiff = TRUE, ci = TRUE, effectSize = TRUE, ciES = TRUE, desc = TRUE)),
  t_una_y3 = quote(ttestOneS(d, vars = vars(y3), testValue = 3, wilcoxon = TRUE, meanDiff = TRUE, ci = TRUE, effectSize = TRUE, ciES = TRUE)),
  t_ind = quote(ttestIS(d, vars = vars(y1, y3), group = g2, students = TRUE, welchs = TRUE, mann = TRUE, norm = TRUE, eqv = TRUE, meanDiff = TRUE, ci = TRUE, effectSize = TRUE, ciES = TRUE, desc = TRUE)),
  t_ind_mayor = quote(ttestIS(d, vars = vars(y1), group = g2, students = TRUE, welchs = TRUE, mann = TRUE, hypothesis = "twoGreater", meanDiff = TRUE, ci = TRUE)),
  t_rel = quote(ttestPS(d, pairs = list(list(i1 = "t1k1", i2 = "t2k1"), list(i1 = "likert1", i2 = "likert2")), students = TRUE, wilcoxon = TRUE, norm = TRUE, meanDiff = TRUE, ci = TRUE, effectSize = TRUE, ciES = TRUE, desc = TRUE)),
  anova_uno = quote(anovaOneW(d, deps = vars(y1, y3), group = g3, welchs = TRUE, fishers = TRUE, desc = TRUE, norm = TRUE, eqv = TRUE, phMethod = "gamesHowell", phTest = TRUE)),
  anova_uno_tukey = quote(anovaOneW(d, deps = vars(y1), group = g3, fishers = TRUE, phMethod = "tukey", phTest = TRUE)),
  anova_dos = quote(ANOVA(d, dep = y1, factors = vars(g2, g3), effectSize = c("eta", "partEta", "omega"), ss = "3", homo = TRUE, norm = TRUE, postHoc = list("g3", c("g2", "g3")),
    postHocCorr = c("none", "tukey", "scheffe", "bonf", "holm"), postHocES = "d", postHocEsCi = TRUE, emMeans = list("g2", "g3", c("g2", "g3")), emmTables = TRUE, emmPlots = FALSE)),
  anova_dos_ss2 = quote(ANOVA(d, dep = y1, factors = vars(g2, g3), effectSize = c("eta", "partEta", "omega"), ss = "2")),
  anova_dos_ss1 = quote(ANOVA(d, dep = y1, factors = vars(g2, g3), effectSize = c("eta", "partEta", "omega"), ss = "1")),
  contraste_simple = quote(ANOVA(d, dep = y1, factors = vars(g3), contrasts = list(list(var = "g3", type = "simple")))),
  contraste_desviacion = quote(ANOVA(d, dep = y1, factors = vars(g3), contrasts = list(list(var = "g3", type = "deviation")))),
  contraste_repetido = quote(ANOVA(d, dep = y1, factors = vars(g3), contrasts = list(list(var = "g3", type = "repeated")))),
  contraste_helmert = quote(ANOVA(d, dep = y1, factors = vars(g3), contrasts = list(list(var = "g3", type = "helmert")))),
  contraste_diferencia = quote(ANOVA(d, dep = y1, factors = vars(g3), contrasts = list(list(var = "g3", type = "difference")))),
  contraste_polinomico = quote(ANOVA(d, dep = y1, factors = vars(g3), contrasts = list(list(var = "g3", type = "polynomial")))),
  ancova = quote(ancova(d, dep = y1, factors = vars(g2, g3), covs = vars(edad), effectSize = c("eta", "partEta", "omega"), homo = TRUE, norm = TRUE, postHoc = list("g3"), postHocCorr = c("tukey", "bonf"), emMeans = list("g3"), emmTables = TRUE, emmPlots = FALSE)),
  anova_rm = quote(anovaRM(d, rm = RMF, rmCells = CELLS, effectSize = c("ges", "eta", "partEta"), rmTerms = list("tiempo", "tarea", c("tiempo", "tarea")), spherTests = TRUE, spherCorr = c("none", "GG", "HF"), postHoc = list("tarea"), postHocCorr = c("none", "tukey", "scheffe", "bonf", "holm"), emMeans = list("tarea"), emmTables = TRUE, emmPlots = FALSE)),
  anova_mixto = quote(anovaRM(d, rm = RMF, rmCells = CELLS, bs = vars(g3), effectSize = c("ges", "eta", "partEta"), rmTerms = list("tiempo", "tarea", c("tiempo", "tarea")), bsTerms = list("g3"), spherTests = TRUE, spherCorr = c("none", "GG", "HF"), leveneTest = TRUE)),
  kruskal = quote(anovaNP(d, deps = vars(y1, y3), group = g3, es = TRUE, pairs = TRUE, pairsDunn = TRUE)),
  friedman = quote(anovaRMNP(d, measures = vars(t1k1, t1k2, t1k3), pairs = TRUE, desc = TRUE)),
  mancova = quote(mancova(d, deps = vars(y1, y2, y3), factors = vars(g2, g3), covs = vars(edad), boxM = TRUE, shapiro = TRUE)),
  manova = quote(mancova(d, deps = vars(y1, y2, y3), factors = vars(g3), boxM = TRUE)),
  correlacion = quote(corrMatrix(d, vars = vars(y1, y2, y3, likert1), pearson = TRUE, spearman = TRUE, kendall = TRUE, n = TRUE, ci = TRUE)),
  correlacion_mayor = quote(corrMatrix(d, vars = vars(y1, y2, y3), pearson = TRUE, spearman = TRUE, kendall = TRUE, hypothesis = "pos")),
  parcial = quote(corrPart(d, vars = vars(y1, y2, y3), controls = vars(edad, x1), pearson = TRUE, spearman = TRUE, kendall = TRUE, n = TRUE)),
  lineal = quote(linReg(d, dep = dv, covs = vars(x1, x2, edad), factors = vars(g2), blocks = list(list("x1", "x2"), list("edad", "g2")), refLevels = list(list(var = "g2", ref = "1")),
    r = TRUE, r2 = TRUE, r2Adj = TRUE, aic = TRUE, bic = TRUE, rmse = TRUE, modelTest = TRUE, anova = TRUE, ci = TRUE, stdEst = TRUE, ciStdEst = TRUE, norm = TRUE, durbin = TRUE, collin = TRUE, cooks = TRUE)),
  log_bin = quote(logRegBin(d, dep = bin, covs = vars(x1, edad), factors = vars(g2), blocks = list(list("x1"), list("edad", "g2")), refLevels = list(list(var = "bin", ref = "0"), list(var = "g2", ref = "1")),
    modelTest = TRUE, dev = TRUE, aic = TRUE, bic = TRUE, pseudoR2 = c("r2mf", "r2cs", "r2n", "r2t"), omni = TRUE, ci = TRUE, OR = TRUE, ciOR = TRUE, class = TRUE, acc = TRUE, spec = TRUE, sens = TRUE, auc = TRUE, collin = TRUE)),
  log_ord = quote(logRegOrd(d, dep = ord, covs = vars(x1), factors = vars(g2), blocks = list(list("x1", "g2")), refLevels = list(list(var = "g2", ref = "1")), modelTest = TRUE, bic = TRUE, pseudoR2 = c("r2mf", "r2cs", "r2n"), omni = TRUE, thres = TRUE, ci = TRUE, OR = TRUE, ciOR = TRUE)),
  log_multi = quote(logRegMulti(d, dep = nom, covs = vars(x1), factors = vars(g2), blocks = list(list("x1", "g2")), refLevels = list(list(var = "nom", ref = "1"), list(var = "g2", ref = "1")), modelTest = TRUE, bic = TRUE, pseudoR2 = c("r2mf", "r2cs", "r2n"), omni = TRUE, ci = TRUE, OR = TRUE, ciOR = TRUE)),
  frecuencias = quote(descriptives(d, vars = vars(g3, ord), freq = TRUE, n = FALSE, missing = FALSE, mean = FALSE, median = FALSE, sd = FALSE, min = FALSE, max = FALSE)),
  extremos = quote(descriptives(d, vars = vars(y1, y3), extreme = TRUE, extremeN = 5)),
  bowker = quote(contTablesPaired(d, rows = j1, cols = j2, chiSq = TRUE)),
  binomial = quote(propTest2(d, vars = vars(g3, bin), testValue = .4, ci = TRUE)),
  bondad = quote(propTestN(d, var = g3, expected = TRUE, ratio = c(1, 2, 2))),
  independencia = quote(contTables(d, rows = g3, cols = ord, chiSq = TRUE, likeRat = TRUE, fisher = TRUE, contCoef = TRUE, phiCra = TRUE, gamma = TRUE, taub = TRUE, mh = TRUE, exp = TRUE, pcRow = TRUE, pcCol = TRUE, pcTot = TRUE, resP = TRUE, resS = TRUE, resA = TRUE)),
  independencia2x2 = quote(contTables(d, rows = g2, cols = bin, chiSq = TRUE, chiSqCorr = TRUE, zProp = TRUE, likeRat = TRUE, fisher = TRUE, contCoef = TRUE, phiCra = TRUE, diffProp = TRUE, logOdds = TRUE, odds = TRUE, relRisk = TRUE, ci = TRUE)),
  mcnemar = quote(contTablesPaired(d, rows = dic1, cols = dic2, chiSq = TRUE, chiSqCorr = TRUE, exact = TRUE)),
  fiabilidad = quote(reliability(d, vars = vars(i1, i2, i3, i4, i5, i6, i7, i8, i9), alphaScale = TRUE, omegaScale = TRUE, meanScale = TRUE, sdScale = TRUE, alphaItems = TRUE, omegaItems = TRUE, meanItems = TRUE, sdItems = TRUE, itemRestCor = TRUE)),
  afe_ml = quote(efa(d, vars = vars(i1, i2, i3, i4, i5, i6, i7, i8, i9), nFactorMethod = "fixed", nFactors = 3, extraction = "ml", rotation = "oblimin", hideLoadings = 0, factorCor = TRUE, factorSummary = TRUE, modelFit = TRUE, kmo = TRUE, bartlett = TRUE, eigen = TRUE)),
  afe_varimax = quote(efa(d, vars = vars(i1, i2, i3, i4, i5, i6, i7, i8, i9), nFactorMethod = "fixed", nFactors = 3, extraction = "ml", rotation = "varimax", hideLoadings = 0, factorSummary = TRUE, modelFit = TRUE)),
  afe_promax = quote(efa(d, vars = vars(i1, i2, i3, i4, i5, i6, i7, i8, i9), nFactorMethod = "fixed", nFactors = 3, extraction = "ml", rotation = "promax", hideLoadings = 0, factorCor = TRUE, factorSummary = TRUE)),
  afe_minres = quote(efa(d, vars = vars(i1, i2, i3, i4, i5, i6, i7, i8, i9), nFactorMethod = "fixed", nFactors = 3, extraction = "minres", rotation = "oblimin", hideLoadings = 0, factorCor = TRUE, factorSummary = TRUE, modelFit = TRUE)),
  afc = quote(cfa(stats::na.omit(d[it]), factors = list(list(label = "F1", vars = c("i1", "i2", "i3")), list(label = "F2", vars = c("i4", "i5", "i6")), list(label = "F3", vars = c("i7", "i8", "i9"))), resCov = NULL, ci = TRUE, stdEst = TRUE, fitMeasures = c("cfi", "tli", "rmsea", "srmr", "aic", "bic"), mi = TRUE, corRes = TRUE, resCovEst = TRUE)),
  afc_fiml = quote(cfa(d, factors = list(list(label = "F1", vars = c("i1", "i2", "i3")), list(label = "F2", vars = c("i4", "i5", "i6")), list(label = "F3", vars = c("i7", "i8", "i9"))), resCov = NULL, ci = TRUE, stdEst = TRUE, miss = "fiml", fitMeasures = c("cfi", "tli", "rmsea", "srmr", "aic", "bic"))))
# Todas las tablas de un resultado, a cualquier profundidad.
tablas <- function(x, ruta = character(0)) {
  if (inherits(x, "Table")) {
    df <- tryCatch(x$asDF, error = function(e) NULL)
    if (is.null(df) || !nrow(df)) return(list())
    notas <- tryCatch(vapply(x$notes, function(n) as.character(n$note), ""), error = function(e) character(0))
    return(stats::setNames(list(list(titulo = x$title, visible = isTRUE(x$visible), datos = df, notas = as.list(unname(notas)))), paste(ruta, collapse = "/")))
  }
  if (inherits(x, "Array")) { r <- list(); for (k in seq_along(x$itemKeys)) r <- c(r, tablas(x$get(index = k), c(ruta, k))); return(r) }
  if (inherits(x, "Group")) { r <- list(); for (n in x$itemNames) r <- c(r, tryCatch(tablas(x$get(n), c(ruta, n)), error = function(e) list())); return(r) }
  list()
}
res <- lapply(names(casos), function(n) {
  r <- tryCatch(eval(casos[[n]]), error = function(e) e)
  t <- if (inherits(r, "error")) list(error = conditionMessage(r)) else tryCatch(tablas(r), error = function(e) list(error = conditionMessage(e)))
  cat(n, ":", if (!is.null(t$error)) paste("ERROR", t$error) else paste(length(t), "tablas"), "\n")
  list(orden = paste(deparse(casos[[n]]), collapse = " "), tablas = t)
})
names(res) <- names(casos)
jsonlite::write_json(list(programa = "jmv", version = as.character(utils::packageVersion("jmv")), R = R.version.string, casos = res), out, auto_unbox = TRUE, digits = 15, na = "null", null = "null", dataframe = "rows")
