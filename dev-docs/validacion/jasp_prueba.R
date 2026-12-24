library(jaspTools)
cat("jaspTools", as.character(packageVersion("jaspTools")), "\n")
print(tryCatch(setupJaspTools(jaspVersion = "release"), error = function(e) e))
for (a in c("TTestIndependentSamples")) {
  o <- analysisOptions(a); str(o, max.level = 1)
  d <- utils::read.csv("dev-docs/validacion/datos/validacion.csv")
  o$dependent <- "y1"; o$group <- "g2"; o$welch <- TRUE; o$effectSize <- TRUE
  r <- runAnalysis(a, d, o, view = FALSE); str(r$results$ttest, max.level = 3)
}
