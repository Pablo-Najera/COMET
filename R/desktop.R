# Programa de escritorio -----------------------------------------------------------------
#
# El instalador de Windows (installer/) abre COMET así (el de macOS,
# installer/macos/, igual, con el lanzador COMET en lugar de COMET.vbs):
# 1. COMET.vbs muestra al instante la pantalla de carga (installer/splash.html)
#    en una ventana propia (Microsoft Edge o Google Chrome en modo aplicación,
#    sin barra de direcciones, con un perfil aparte) y arranca R en segundo
#    plano con launch.R. Si COMET ya está abierto (o abriéndose), no abre otro:
#    trae la ventana al frente.
# 2. launch.R llama a run_desktop(): la aplicación se sirve en el puerto que ha
#    elegido COMET.vbs, y la pantalla de carga pasa a ella en cuanto responde.
# 3. Al cerrar la ventana termina la sesión y, si no se abre otra en unos
#    segundos (p. ej., al recargar), se cierra R. Si nadie llega a abrir la
#    aplicación (se cerró la pantalla de carga), R se cierra solo.
# Los proyectos .comet abiertos con doble clic llegan como argumento al
# arrancar o, con COMET ya abierto, por un archivo de avisos (abrir.txt).

desktop_state <- new.env(parent = emptyenv())
desktop_state$sessions <- 0L
desktop_state$ever <- FALSE
desktop_state$project <- NULL
desktop_state$inbox <- NULL

# Carpeta de COMET en el perfil del usuario (bloqueo, avisos y registro). En
# macOS, ~/Library/Application Support/COMET (la misma que usa el lanzador de
# installer/macos/COMET).
desktop_dir <- function() {
  base <- Sys.getenv("LOCALAPPDATA")
  if (!nzchar(base) && Sys.info()[["sysname"]] == "Darwin")
    base <- file.path(path.expand("~"), "Library", "Application Support")
  if (!nzchar(base)) base <- tools::R_user_dir("comet", "data")
  file.path(base, "COMET")
}

# Navegador para la ventana de la aplicación. Windows: Edge viene con Windows
# 10 y 11; si no, Chrome. macOS: Chrome o Edge si están instalados (Safari no
# tiene modo aplicación; sin ellos se usa el navegador predeterminado). NULL si
# no hay ninguno.
desktop_browser <- function() {
  if (Sys.info()[["sysname"]] == "Darwin") {
    apps <- c("Google Chrome", "Microsoft Edge", "Chromium")
    cand <- c(file.path("/Applications", paste0(apps, ".app"), "Contents", "MacOS", apps),
              file.path(path.expand("~"), "Applications", paste0(apps, ".app"), "Contents", "MacOS", apps))
    cand <- cand[file.exists(cand)]
    return(if (length(cand)) cand[1] else NULL)
  }
  if (.Platform$OS.type != "windows") return(NULL)
  roots <- c(Sys.getenv("ProgramFiles(x86)"), Sys.getenv("ProgramFiles"), Sys.getenv("LOCALAPPDATA"))
  roots <- roots[nzchar(roots)]
  cand <- c(file.path(roots, "Microsoft", "Edge", "Application", "msedge.exe"),
            file.path(roots, "Google", "Chrome", "Application", "chrome.exe"))
  cand <- cand[file.exists(cand)]
  if (length(cand)) cand[1] else NULL
}

# Abre la dirección en una ventana de aplicación maximizada (o, si no se
# puede, en el navegador predeterminado). Mismo perfil que COMET.vbs. Es una
# ventana solo de COMET: puede abrir la de QUALI sin un clic.
desktop_open <- function(url) {
  browser <- desktop_browser()
  if (is.null(browser)) return(utils::browseURL(url))
  profile <- file.path(desktop_dir(), "ventana")
  dir.create(profile, recursive = TRUE, showWarnings = FALSE)
  system2(browser, c(paste0("--app=", url), paste0("--user-data-dir=", shQuote(profile)), "--no-first-run",
                     "--no-default-browser-check", "--start-maximized", "--disable-popup-blocking"), wait = FALSE)
}

desktop_session_started <- function() {
  if (!isTRUE(getOption("comet.desktop"))) return(invisible())
  desktop_state$sessions <- desktop_state$sessions + 1L
  desktop_state$ever <- TRUE
}

desktop_session_ended <- function() {
  if (!isTRUE(getOption("comet.desktop"))) return(invisible())
  desktop_state$sessions <- desktop_state$sessions - 1L
  later::later(function() if (desktop_state$sessions <= 0L) shiny::stopApp(), 5)
}

# Proyecto con el que se abrió COMET (solo lo recoge la primera sesión).
desktop_take_project <- function() {
  p <- desktop_state$project
  desktop_state$project <- NULL
  p
}

# Proyecto pedido con COMET ya abierto (doble clic en otro .comet): COMET.vbs
# lo escribe en el archivo de avisos y la sesión lo recoge.
desktop_inbox_read <- function() {
  f <- desktop_state$inbox
  if (is.null(f) || !file.exists(f)) return(NULL)
  path <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
  unlink(f)
  path <- trimws(sub("^\ufeff", "", path))
  path <- path[nzchar(path)]
  if (length(path)) enc2native(path[length(path)]) else NULL
}

#' Abre COMET como programa de escritorio
#'
#' Lo usan los instaladores de Windows y macOS: sirve la aplicación en un
#' puerto local y la muestra en una ventana propia (Edge o Chrome en modo
#' aplicación; en macOS sin ellos, el navegador predeterminado). Al cerrar la
#' ventana, se cierra R.
#'
#' @inheritParams run_app
#' @param port Puerto; por defecto, uno libre al azar.
#' @param open_window Abrir la ventana desde R. `FALSE` cuando ya la ha abierto
#'   el lanzador (con la pantalla de carga).
#' @param project Proyecto `.comet` que se abre al arrancar.
#' @param timeout Segundos que se espera a que se abra la aplicación antes de
#'   cerrar R (si se cerró la pantalla de carga).
#' @export
run_desktop <- function(lang = "es", port = NULL, open_window = TRUE, project = NULL, timeout = 120) {
  old <- options(comet.desktop = TRUE, comet.recovery = TRUE)
  on.exit(options(old), add = TRUE)
  desktop_state$project <- if (!is.null(project) && nzchar(project) && file.exists(project)) project
  # El archivo de avisos lo vacía COMET.vbs al abrir una instancia nueva (así
  # no se pierde un proyecto pedido mientras R arranca).
  desktop_state$inbox <- file.path(desktop_dir(), "abrir.txt")
  later::later(function() if (!desktop_state$ever) shiny::stopApp(), timeout)
  args <- list(comet_app(lang = lang), host = "127.0.0.1", quiet = TRUE,
               launch.browser = if (open_window) desktop_open else FALSE)
  if (!is.null(port)) args$port <- as.integer(port)
  do.call(shiny::runApp, args)
}
