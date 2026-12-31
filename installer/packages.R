# Instala en el R del instalador las dependencias de COMET (binarios de CRAN)
# y el propio COMET: en Windows, el binario compilado en la carpeta pkg/; en
# macOS, el paquete fuente de pkg/, que se compila aquí.
# Solo la biblioteca del R propio (no las del sistema de compilación).
.libPaths(.Library)
options(repos = c(CRAN = "https://cloud.r-project.org"))
imports <- read.dcf("DESCRIPTION", "Imports")[1, 1]
pk <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
pk <- setdiff(pk[nzchar(pk)], rownames(utils::installed.packages(priority = "base")))
# pbkrtest (grados de libertad de Kenward-Roger) es opcional en el paquete de R,
# porque necesita R 4.5; el programa instalado siempre lo lleva.
pk <- c(pk, "pbkrtest")
utils::install.packages(pk, lib = .Library, type = "binary")
src <- list.files("pkg", pattern = "\\.(zip|tar\\.gz)$", full.names = TRUE)
utils::install.packages(src, lib = .Library, repos = NULL,
                        type = if (all(grepl("\\.zip$", src))) "win.binary" else "source")
stopifnot(requireNamespace("comet", lib.loc = .Library), requireNamespace("pbkrtest", lib.loc = .Library))
