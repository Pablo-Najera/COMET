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
for (v in paste0("item", 1:6)) ex <- comet::set_measure(ex, v, "ordinal")
print(comet::run_analysis("factor", ex, list(items = paste0("item", 1:6), n_factors = 1, rel_sr = TRUE, rel_eptd = TRUE)))
cat("\n===== AFC con MLR y FIML\n")
d2 <- d; d2$x1[1:30] <- NA
print(comet::run_analysis("factor", comet::comet_dataset(d2, "hs2"), list(items = paste0("x", 1:9), model = "cfa", factors = f,
                                                                       estimator = "MLR", missing = "fiml")))
