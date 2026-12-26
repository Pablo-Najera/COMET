# Arranque de COMET instalado en Windows o macOS: lo ejecuta el programa de
# escritorio (app/main.js) con el R incluido. Solo se usan los paquetes del
# propio COMET, no los que el usuario tenga en otra instalación de R. La
# ventana ya muestra la pantalla de carga y el puerto está elegido (COMET_PORT);
# si se ocupa mientras tanto, se usa uno de los cuatro siguientes, que la
# pantalla de carga también prueba.
.libPaths(.Library)
main <- function() {
  # El registro se abre antes de cargar COMET, para que recoja cualquier fallo.
  log_dir <- Sys.getenv("COMET_DATA")
  if (!nzchar(log_dir)) log_dir <- comet:::desktop_dir()
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  log <- file(file.path(log_dir, "comet.log"), open = "wt")
  sink(log)
  sink(log, type = "message")
  port <- suppressWarnings(as.integer(Sys.getenv("COMET_PORT")))
  free <- function(p) tryCatch({ s <- httpuv::startServer("127.0.0.1", p, list()); httpuv::stopServer(s); TRUE },
                               error = function(e) FALSE)
  if (!is.na(port)) {
    ok <- Filter(free, port + 0:4)
    port <- if (length(ok)) ok[[1]] else NA_integer_
  }
  cat("COMET", as.character(utils::packageVersion("comet")), "-", R.version.string, "-", format(Sys.time()),
      "- puerto", port, "-", Sys.getlocale("LC_CTYPE"), "\n")
  project <- Sys.getenv("COMET_PROJECT")
  comet::run_desktop(port = if (is.na(port)) NULL else port, open_window = FALSE,
                     project = if (nzchar(project)) enc2native(project) else NULL)
}
main()
