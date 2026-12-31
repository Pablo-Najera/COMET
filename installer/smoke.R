# Comprobación del R del instalador: COMET carga, calcula y arranca el
# proceso de segundo plano con los paquetes incluidos.
.libPaths(.Library)
library(comet)
a <- comet:::get_analysis("descriptives")
o <- comet:::default_options(a)
o$vars <- c("ans1", "ans2")
r <- run_analysis("descriptives", example_dataset(), o)
stopifnot(inherits(r, "comet_results"), !"error" %in% vapply(r$items, `[[`, "", "type"))
# Modelos mixtos: lme4, lmerTest, pbkrtest y glmmTMB.
set.seed(1); g <- rep(1:20, each = 6); u <- rnorm(20, 0, .6)[g]
dm <- data.frame(g = paste0("g", g), x = rnorm(120)); dm$y <- dm$x + u + rnorm(120); dm$n <- rnbinom(120, mu = exp(1 + u), size = 3)
for (om in list(list(dv = "y", ddf = "kr"), list(dv = "n", dv_type = "count", count_dist = "nbinom"))) {
  rm <- run_analysis("mixed", dm, c(om, list(cluster = "g", covariates = "x")))
  stopifnot(!"error" %in% vapply(rm$items, `[[`, "", "type"))
}
# SEM (lavaan): latentes, una interacción con indicadores producto y multigrupo.
a <- comet:::get_analysis("sem"); d <- example_dataset()
o <- list(items = c(paste0("apo", 1:4), paste0("pro", 1:4)), observed = "edad",
          factors = list(list(name = "Apoyo", items = paste0("apo", 1:4)), list(name = "Resolucion", items = paste0("pro", 1:4))),
          exogenous = c("Apoyo", "edad"), endogenous = "Resolucion",
          paths = list(list(from = "Apoyo", to = "Resolucion"), list(from = "edad", to = "Resolucion"),
                       list(from = c("Apoyo", "edad"), to = "Resolucion")), boot = FALSE)
for (g in list(NULL, "sexo")) {
  oo <- o; if (!is.null(g)) { oo$group <- g; oo$paths <- oo$paths[1:2] }
  oo$estimate <- comet:::sem_key(comet:::apply_visibility(a, comet:::resolve_options(a, oo, d)))
  rs <- run_analysis("sem", d, oo)
  ty <- vapply(rs$items, `[[`, "", "type")
  stopifnot(!"error" %in% ty, sum(ty == "table") >= 3)
}
# SEM con una moderadora nominal (variables ficticias).
oc <- list(observed = c("ansiedad_pre", "grupo", "ansiedad_post"), exogenous = c("ansiedad_pre", "grupo"), endogenous = "ansiedad_post",
           paths = list(list(from = "ansiedad_pre", to = "ansiedad_post"), list(from = "grupo", to = "ansiedad_post"),
                        list(from = c("ansiedad_pre", "grupo"), to = "ansiedad_post")), boot = FALSE)
oc$estimate <- comet:::sem_key(comet:::apply_visibility(a, comet:::resolve_options(a, oc, d)))
rs <- run_analysis("sem", d, oc)
stopifnot(!"error" %in% vapply(rs$items, `[[`, "", "type"),
          any(vapply(rs$items, function(i) i$type == "table" && grepl("condicionados", comet:::localize(i$title)), TRUE)))
# AFEC con el SRMR insesgado (falló en la 0.1.5 con el lavaan del instalador).
af <- comet:::default_options(comet:::get_analysis("factor"))
af$items <- c(paste0("apo", 1:4), paste0("pro", 1:4)); af$model <- "ecfa"; af$n_factors <- 2
ra <- run_analysis("factor", d, af)
stopifnot(!"error" %in% vapply(ra$items, `[[`, "", "type"))
# Shapiro-Wilk sin el límite de 5000 casos de shapiro.test().
sw <- comet:::comet_shapiro(stats::rnorm(6000))
stopifnot(is.finite(sw$W), is.finite(sw$p))
s <- callr::r_session$new()
stopifnot(isTRUE(s$run(function() requireNamespace("comet"))))
s$close()
# Exportación a Word (sin navegador) y página web.
f <- tempfile(fileext = ".docx")
export_results_docx(list(list(title = "Descriptivos", result = r)), f)
stopifnot(file.exists(f), file.size(f) > 2000)
stopifnot(grepl("Tabla 1", export_results_html(list(list(title = "Descriptivos", result = r))), fixed = TRUE))
# Los paquetes encuentran lo que necesitan tras quitar la documentación.
stopifnot(nzchar(comet:::comet_citation()), nrow(comet:::third_party_components()$r) > 10)
# Análisis cualitativo: ejemplo, resultados y lectura de PDF.
q <- quali_example()
stopifnot(!"error" %in% vapply(quali_run(q, list(cooc = TRUE, relations = TRUE, line = TRUE, cloud = TRUE))$items, `[[`, "", "type"))
f <- tempfile(fileext = ".docx"); quali_export_documents(q, f); stopifnot(file.size(f) > 5000, length(manual_index("es", "quali")) > 5)
fp <- tempfile(fileext = ".pdf")
grDevices::pdf(fp); graphics::plot.new(); graphics::text(.5, .5, "Texto de prueba para el PDF."); grDevices::dev.off()
stopifnot(grepl("Texto de prueba", quali_read_document(fp)))
app <- comet_app()
stopifnot(inherits(app, "shiny.appobj"))
cat("COMET", as.character(packageVersion("comet")), "OK en", R.version.string, "\n")
