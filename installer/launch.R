# Arranque de COMET instalado en Windows (lo ejecuta COMET.vbs con el R que
# trae el instalador). Solo se usan los paquetes del propio COMET, no los que
# el usuario tenga en otra instalación de R.
.libPaths(.Library)
log_dir <- file.path(Sys.getenv("LOCALAPPDATA"), "COMET")
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
log <- file(file.path(log_dir, "comet.log"), open = "wt")
sink(log)
sink(log, type = "message")
cat("COMET", as.character(utils::packageVersion("comet")), "-", R.version.string, "-", format(Sys.time()), "\n")
comet::run_desktop()
