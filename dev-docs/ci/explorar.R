# Exploración de lavaan en la integración continua (Claude no tiene lavaan).
suppressPackageStartupMessages({ library(lavaan) })
cat("lavaan", as.character(packageVersion("lavaan")), " GPArotation", as.character(packageVersion("GPArotation")), "\n")
data(HolzingerSwineford1939)
d <- HolzingerSwineford1939[paste0("x", 1:9)]
m <- 'visual =~ x1 + x2 + x3
      textual =~ x4 + x5 + x6
      speed =~ x7 + x8 + x9'
f <- cfa(m, d)
fm <- fitMeasures(f)
cat("\n== fitMeasures ML\n"); print(names(fm))
print(round(fm[c("chisq","df","pvalue","cfi","tli","rmsea","srmr","gfi","agfi","nfi","ifi","rfi","pnfi","pgfi","aic","bic")], 4))
fa <- tryCatch(fitMeasures(f, "all"), error = function(e) conditionMessage(e)); print(setdiff(names(fa), names(fm)))
u <- grep("srmr|crmr", names(fa), value = TRUE); print(fa[u])
cat("\n== lavResiduals summary\n"); r <- lavResiduals(f); print(names(r)); print(r$summary)
f2 <- cfa(m, d, estimator = "MLR"); cat("\n== MLR\n"); print(grep("robust|scaled", names(fitMeasures(f2)), value = TRUE))
dd <- as.data.frame(lapply(d, function(x) cut(x, quantile(x, c(0, .25, .5, .75, 1)), include.lowest = TRUE, labels = FALSE)))
f3 <- cfa(m, dd, ordered = names(dd), estimator = "WLSMV"); cat("\n== WLSMV\n"); print(names(fitMeasures(f3)))
print(tryCatch(lavResiduals(f3)$summary, error = function(e) conditionMessage(e)))
f3u <- cfa(m, dd, ordered = names(dd), estimator = "ULSMV"); print(round(fitMeasures(f3u, c("cfi.scaled","rmsea.scaled","srmr")), 4))
cat("\n== lavInspect std\n"); s <- lavInspect(f, "std"); print(names(s)); print(s$lambda); print(s$psi)
print(names(lavInspect(f, "est"))); print(lavInspect(f, "implied")$cov[1:3, 1:3])
cat("\n== parameterEstimates\n"); print(head(parameterEstimates(f, standardized = TRUE), 4))
cat("\n== modindices\n"); mi <- modindices(f, sort. = TRUE); print(head(mi, 5))
cat("\n== EFA con bloques\n")
me <- 'efa("e")*f1 + efa("e")*f2 + efa("e")*f3 =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9'
for (rot in c("geomin", "oblimin", "quartimin", "promax", "varimax", "target", "pst")) {
  args <- list(orthogonal = rot == "varimax")
  if (rot %in% c("target", "pst")) {
    tg <- matrix(0, 9, 3); tg[1:3, 1] <- 1; tg[4:6, 2] <- 1; tg[7:9, 3] <- 1
    if (rot == "pst") tg[tg == 1] <- NA
    args$target <- tg
  }
  fe <- tryCatch(cfa(me, d, rotation = rot, rotation.args = args), error = function(e) conditionMessage(e))
  if (is.character(fe)) { cat(rot, "ERROR", fe, "\n"); next }
  cat(rot, "\n"); print(round(lavInspect(fe, "std")$lambda, 3)); print(round(lavInspect(fe, "std")$psi, 3))
}
fe <- cfa(paste(me, "\n x1 ~~ x2"), d, rotation = "geomin")
cat("con correlación de errores:", round(fitMeasures(fe, "cfi"), 4), "\n")
fe1 <- cfa('efa("e")*f1 =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9', d); print(round(lavInspect(fe1, "std")$lambda, 3))
cat("\n== efa()\n"); ef <- efa(d, nfactors = 3, rotation = "geomin"); print(class(ef))
cat("\n== lavPredict\n"); print(head(lavPredict(f), 2)); print(head(lavPredict(f, method = "Bartlett"), 2))
print(head(tryCatch(lavPredict(f3), error = function(e) conditionMessage(e)), 2))
cat("\n== missing fiml\n"); d2 <- d; d2$x1[1:20] <- NA; ff <- cfa(m, d2, missing = "ml"); print(lavInspect(ff, "nobs"))
cat("\n== ordered + efa geomin WLSMV\n"); fo <- tryCatch(cfa(me, dd, ordered = names(dd), estimator = "WLSMV", rotation = "geomin"), error = function(e) conditionMessage(e)); print(if (is.character(fo)) fo else round(lavInspect(fo, "std")$lambda, 3))
cat("\n== thresholds/ R policórica\n"); print(round(lavInspect(f3, "sampstat")$cov[1:3,1:3], 3))
