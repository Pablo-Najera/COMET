# Instala en el R del instalador las dependencias de COMET (binarios de CRAN)
# y el propio COMET (binario compilado en la carpeta pkg/).
# Solo la biblioteca del R propio (no las del sistema de compilación).
.libPaths(.Library)
options(repos = c(CRAN = "https://cloud.r-project.org"))
imports <- read.dcf("DESCRIPTION", "Imports")[1, 1]
pk <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
pk <- setdiff(pk[nzchar(pk)], rownames(utils::installed.packages(priority = "base")))
utils::install.packages(pk, lib = .Library, type = "binary")
zip <- list.files("pkg", pattern = "\\.zip$", full.names = TRUE)
utils::install.packages(zip, lib = .Library, repos = NULL, type = "win.binary")
stopifnot(requireNamespace("comet", lib.loc = .Library))
