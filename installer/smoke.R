# Comprobación del R del instalador: COMET carga, calcula y arranca el
# proceso de segundo plano con los paquetes incluidos.
.libPaths(.Library)
library(comet)
a <- comet:::get_analysis("descriptives")
o <- comet:::default_options(a)
o$vars <- c("ans1", "ans2")
r <- run_analysis("descriptives", example_dataset(), o)
stopifnot(inherits(r, "comet_results"), !"error" %in% vapply(r$items, `[[`, "", "type"))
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
app <- comet_app()
stopifnot(inherits(app, "shiny.appobj"))
cat("COMET", as.character(packageVersion("comet")), "OK en", R.version.string, "\n")
