# Arranque de COMET instalado en Windows o macOS (lo ejecuta COMET.vbs o, en
# macOS, el lanzador macos/COMET, con el R que trae el instalador). Solo se
# usan los paquetes del propio COMET, no los que el usuario tenga en otra
# instalación de R. El lanzador ya ha abierto la ventana con la pantalla de
# carga y ha elegido el puerto (COMET_PORT); si está ocupado, se usa uno de
# los cuatro siguientes, que la pantalla de carga también prueba.
.libPaths(.Library)
main <- function() {
  log_dir <- comet:::desktop_dir()
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  log <- file(file.path(log_dir, "comet.log"), open = "wt")
  sink(log)
  sink(log, type = "message")
  lock <- file.path(log_dir, "instancia.txt")
  port <- suppressWarnings(as.integer(Sys.getenv("COMET_PORT")))
  free <- function(p) tryCatch({ s <- httpuv::startServer("127.0.0.1", p, list()); httpuv::stopServer(s); TRUE },
                               error = function(e) FALSE)
  if (!is.na(port)) {
    ok <- Filter(free, port + 0:4)
    port <- if (length(ok)) ok[[1]] else NA_integer_
  }
  # Al cerrarse R, se quita el bloqueo (si sigue siendo el de esta instancia).
  first <- as.integer(Sys.getenv("COMET_PORT"))
  on.exit({
    l <- tryCatch(readLines(lock, warn = FALSE), error = function(e) "")
    if (length(l) && startsWith(l[1], paste0(first, "\t"))) unlink(lock)
  }, add = TRUE)
  cat("COMET", as.character(utils::packageVersion("comet")), "-", R.version.string, "-", format(Sys.time()),
      "- puerto", port, "\n")
  project <- Sys.getenv("COMET_PROJECT")
  comet::run_desktop(port = if (is.na(port)) NULL else port,
                     open_window = !identical(Sys.getenv("COMET_WINDOW"), "0"),
                     project = if (nzchar(project)) enc2native(project) else NULL)
}
main()
