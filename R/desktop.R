# Programa de escritorio -----------------------------------------------------------------
#
# El programa instalado (installer/) es una aplicación de Electron con su propia
# ventana, igual en Windows y en macOS (installer/app/main.js):
# 1. Muestra al instante la pantalla de carga (installer/splash.html) y arranca
#    con launch.R el R incluido. Si COMET ya está abierto, trae su ventana al
#    frente en vez de abrir otro.
# 2. launch.R llama a run_desktop(): la aplicación se sirve en el puerto que ha
#    elegido el programa, y la pantalla de carga pasa a ella en cuanto responde.
# 3. Al cerrar la ventana termina la sesión y, si no se abre otra en unos
#    segundos (p. ej., al recargar), se cierra R. Si nadie llega a abrir la
#    aplicación (se cerró la pantalla de carga), R se cierra solo.
# Los proyectos .comet abiertos con doble clic llegan al arrancar
# (COMET_PROJECT) o, con COMET ya abierto, por un archivo de avisos (abrir.txt).

desktop_state <- new.env(parent = emptyenv())
desktop_state$sessions <- 0L
desktop_state$ever <- FALSE
desktop_state$project <- NULL
desktop_state$inbox <- NULL

# Carpeta de COMET en el perfil del usuario (avisos, registro y copias de
# seguridad). En macOS, ~/Library/Application Support/COMET. El programa
# instalado indica la suya en COMET_DATA.
desktop_dir <- function() {
  if (nzchar(Sys.getenv("COMET_DATA"))) return(Sys.getenv("COMET_DATA"))
  base <- Sys.getenv("LOCALAPPDATA")
  if (!nzchar(base) && Sys.info()[["sysname"]] == "Darwin")
    base <- file.path(path.expand("~"), "Library", "Application Support")
  if (!nzchar(base)) base <- tools::R_user_dir("comet", "data")
  file.path(base, "COMET")
}

# Navegador para la ventana de la aplicación con run_desktop() desde R (sin el
# programa instalado). Windows: Edge viene con Windows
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
# puede, en el navegador predeterminado). Con un perfil aparte. Es una
# ventana solo de COMET: puede abrir la de QUALIA sin un clic.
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
  later::later(function() if (desktop_state$sessions <= 0L) shiny::stopApp(),
               if (nzchar(Sys.getenv("COMET_APP"))) 1 else 5)
}

# Proyecto con el que se abrió COMET (solo lo recoge la primera sesión).
desktop_take_project <- function() {
  p <- desktop_state$project
  desktop_state$project <- NULL
  p
}

# Proyecto pedido con COMET ya abierto (doble clic en otro .comet): el programa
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
#' Lo usa el programa instalado en Windows y macOS, que tiene su propia ventana.
#' Desde R, sirve la aplicación en un puerto local y la muestra en una ventana de
#' Edge o Chrome en modo aplicación (sin ellos, en el navegador predeterminado).
#' Al cerrar la ventana, se cierra la aplicación.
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
  # El archivo de avisos lo vacía el programa al abrir una instancia nueva (así
  # no se pierde un proyecto pedido mientras R arranca).
  desktop_state$inbox <- file.path(desktop_dir(), "abrir.txt")
  later::later(function() if (!desktop_state$ever) shiny::stopApp(), timeout)
  args <- list(comet_app(lang = lang), host = "127.0.0.1", quiet = TRUE,
               launch.browser = if (open_window) desktop_open else FALSE)
  if (!is.null(port)) args$port <- as.integer(port)
  do.call(shiny::runApp, args)
}
