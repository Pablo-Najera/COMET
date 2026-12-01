# Salida del Análisis factorial en la integración continua (Claude no tiene lavaan).
suppressPackageStartupMessages(library(comet))
d <- lavaan::HolzingerSwineford1939[paste0("x", 1:9)]
ds <- comet::comet_dataset(d, "hs")
f <- list(list(name = "Visual", items = c("x1", "x2", "x3")), list(name = "Textual", items = c("x4", "x5", "x6")),
          list(name = "Speed", items = c("x7", "x8", "x9")))
all_on <- list(kmo_items = TRUE, usrmr = TRUE, fit_trad = TRUE, fit_info = TRUE, residuals = TRUE, mod_indices = TRUE,
               simplicity = TRUE, rel_sr = TRUE, rel_eptd = TRUE, haberman = TRUE, apa_report = TRUE)
cat("\n===== AFE 3 factores (oblimin)\n")
print(comet::run_analysis("factor", ds, c(list(items = paste0("x", 1:9), n_factors = 3), all_on)))
cat("\n===== AFC 3 factores\n")
print(comet::run_analysis("factor", ds, c(list(items = paste0("x", 1:9), model = "cfa", factors = f, error_cors = "x7 – x8"), all_on)))
cat("\n===== AFE 1 factor con los ítems ordinales del ejemplo (ULSMV)\n")
ex <- comet::example_dataset()
for (v in paste0("ans", 1:6)) ex <- comet::set_measure(ex, v, "ordinal")
print(comet::run_analysis("factor", ex, list(items = paste0("ans", 1:6), n_factors = 1, rel_sr = TRUE, rel_eptd = TRUE)))
cat("\n===== AFC con MLR y FIML\n")
d2 <- d; d2$x1[1:30] <- NA
print(comet::run_analysis("factor", comet::comet_dataset(d2, "hs2"), list(items = paste0("x", 1:9), model = "cfa", factors = f,
                                                                       estimator = "MLR", missing = "fiml")))

cat("\n===== ECFA (R², φ por BIC; y significación)\n")
print(comet::run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "ecfa", n_factors = 3, rotation = "geomin", fit_info = TRUE)))
print(comet::run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "ecfa", n_factors = 3, rotation = "geomin", ecfa_rule = "bonf")))
cat("\n===== Regularizado (lazo, BIC)\n")
print(comet::run_analysis("factor", ds, list(items = paste0("x", 1:9), model = "reg", factors = f, fit_info = TRUE, residuals = TRUE)))

# Comparación con regsem: misma penalización (lazo) sobre las cargas cruzadas.
if (requireNamespace("regsem", quietly = TRUE)) {
  cat("\n===== regsem frente a COMET\n")
  R <- cor(d); n <- nrow(d)
  items <- paste0("x", 1:9); grp <- list(1:3, 4:6, 7:9)
  lab <- 0
  syn <- vapply(1:3, function(f) {
    terms <- vapply(1:9, function(j) if (j %in% grp[[f]]) items[j] else { lab <<- lab + 1; paste0("c", lab, "*", items[j]) }, "")
    paste0("f", f, " =~ ", paste(terms, collapse = " + "))
  }, "")
  base <- lavaan::cfa(paste(syn, collapse = "\n"), sample.cov = R, sample.nobs = n, sample.cov.rescale = FALSE, std.lv = TRUE,
                      do.fit = FALSE)
  pa <- comet:::reg_path(R, n, grp, n_lambda = 30)
  print(data.frame(lambda = pa$lambda, cross = sapply(pa$solutions, `[[`, "n_cross")))
  pen_idx <- which(!pa$layout$main)
  for (l in c(.1, .2, .3)) {
    rs <- tryCatch(regsem::regsem(base, lambda = l, type = "lasso", pars_pen = paste0("c", 1:18), gradFun = "ram",
                                  optMethod = "rsolnp"), error = function(e) e)
    if (inherits(rs, "error")) { cat("regsem error:", conditionMessage(rs), "\n"); next }
    cat("\n-- lambda regsem =", l, " fit:", rs$fit, " value:", unlist(rs$out$value)[length(unlist(rs$out$value))], "\n")
    pr <- unlist(rs$out$pars)
    cat("regsem cruzadas:", round(pr[grepl("->", names(pr))][!as.vector(pa$layout$main)], 4), "\n")
    for (mult in c(1, 2)) {
      lay <- pa$layout
      x <- comet:::reg_fit_one(pa$solutions[[1]]$x, R, lay, l * mult)$x
      m <- comet:::reg_unpack(x, lay)
      cat("COMET lambda =", l * mult, " cruzadas:", round(m$L[!lay$main], 4), "\n")
    }
  }
}

cat("\n===== Cuestionario de afrontamiento (12 ítems, 3 dimensiones): AFE, AFC, regularizado y ECFA\n")
ej <- comet::example_dataset()
af <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
fa3 <- list(list(name = "Apoyo social", items = paste0("apo", 1:4)), list(name = "Resolución", items = paste0("pro", 1:4)),
            list(name = "Evitación", items = paste0("evi", 1:4)))
print(comet::run_analysis("factor", ej, list(items = af, n_factors = 3, rotation = "geomin")))
print(comet::run_analysis("factor", ej, list(items = af, model = "cfa", factors = fa3, usrmr = TRUE, mod_indices = TRUE)))
print(comet::run_analysis("factor", ej, list(items = af, model = "reg", factors = fa3, show_refs = TRUE)))
print(comet::run_analysis("factor", ej, list(items = af, model = "ecfa", n_factors = 3, rotation = "geomin")))

cat("\n===== Regularizado: extremos (posiciones 100 y 0) y estimadores\n")
for (est in c("ML", "ULS", "MLR", "ULSMV")) for (pos in c(100, 0)) {
  r <- comet::run_analysis("factor", ej, list(items = af, model = "reg", factors = fa3, estimator = est, reg_bic = FALSE, reg_position = pos))
  cat("--", est, pos, ":", paste(vapply(r$items, function(it) paste(it$type, if (it$type %in% c("error", "note")) paste(unlist(it$text), collapse = " ") else ""), ""), collapse = " | "), "\n")
}

cat("\n===== Estadísticos de ULS frente a lavaan\n")
dz <- na.omit(comet:::analysis_data(ej)[af])
z <- as.data.frame(lapply(dz, function(x) (x - mean(x)) / sqrt(mean((x - mean(x))^2))))
syn3 <- "A =~ apo1 + apo2 + apo3 + apo4\nP =~ pro1 + pro2 + pro3 + pro4\nE =~ evi1 + evi2 + evi3 + evi4"
for (est in c("ULS", "ULSMV", "DWLS")) {
  fu <- if (est == "DWLS") lavaan::cfa(syn3, z, estimator = "WLSMV", ordered = FALSE, std.lv = TRUE) else lavaan::cfa(syn3, z, estimator = est, std.lv = TRUE)
  fm <- lavaan::fitMeasures(fu)
  cat(est, ": chisq", fm["chisq"], " scaled", fm["chisq.scaled"], " fmin", fm["fmin"], " N", lavaan::lavInspect(fu, "nobs"), "\n")
  for (tt in c("standard", "browne.residual.nt", "browne.residual.nt.model", "browne.residual.adf"))
    print(tryCatch(unlist(lavaan::lavTest(fu, test = tt)[c("test", "stat", "df")]), error = function(e) conditionMessage(e)))
  print(fu@test[[1]][c("test", "stat")])
  if (length(fu@test) > 1) print(lapply(fu@test[-1], function(t) unlist(t[c("test", "stat", "scaling.factor", "shift.parameter", "trace.UGamma", "trace.UGamma2")])))
  print(fm[c("rmsea", "rmsea.scaled", "cfi.scaled", "baseline.chisq", "baseline.chisq.scaled")])
}
X <- as.matrix(dz); R <- cor(X); n <- nrow(X)
lu <- comet:::reg_make_loss(R, "LS")
pa <- comet:::reg_path(R, n, list(1:4, 5:8, 9:12), loss = lu, n_lambda = 5, min_target = FALSE)
s1 <- pa$solutions[[1]]
cat("COMET N*sum e^2:", s1$chisq, "\n")
lay <- pa$layout; ml <- comet:::reg_make_loss(R)
m <- comet:::reg_unpack(s1$x, lay)
D <- comet:::reg_dsigma(m, lay)[ml$idx, , drop = FALSE]
act <- (!lay$pen | s1$x != 0); D <- D[, act, drop = FALSE]
W <- comet:::reg_weight(ml, s1$Sigma)
U <- W - W %*% D %*% MASS::ginv(crossprod(D, W %*% D)) %*% t(D) %*% W
e <- (R - s1$Sigma)[ml$idx]
cat("Browne NT (COMET):", n * sum(e * (U %*% e)), "\n")
# Ordinales: ULSMV
do <- as.data.frame(lapply(dz, ordered))
fo <- lavaan::cfa(syn3, do, estimator = "ULSMV", ordered = af, std.lv = TRUE)
fmo <- lavaan::fitMeasures(fo)
cat("Ordinal ULSMV: chisq", fmo["chisq"], " scaled", fmo["chisq.scaled"], " rmsea.scaled", fmo["rmsea.scaled"], " cfi.scaled", fmo["cfi.scaled"], "\n")
print(lapply(fo@test, function(t) unlist(t[c("test", "stat", "scaling.factor", "shift.parameter", "trace.UGamma", "trace.UGamma2")])))
os <- comet:::reg_ordinal_stats(dz)
lo <- comet:::reg_make_loss(os$R, "LS", diag = FALSE)
po <- comet:::reg_path(os$R, n, list(1:4, 5:8, 9:12), loss = lo, n_lambda = 5, min_target = FALSE)
fio <- comet:::reg_fit_indices(po$solutions[[1]], os$R, n, lo, robust = list(Gamma = os$Gamma, type = "ss"), lay = po$layout)
print(unlist(fio[c("chisq", "chisq.scaled", "rmsea.scaled", "cfi.scaled", "chisq0", "scaling")]))
