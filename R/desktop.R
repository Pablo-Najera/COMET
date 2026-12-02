# Programa de escritorio -----------------------------------------------------------------
#
# El instalador de Windows (installer/) abre COMET con run_desktop(): la
# aplicación se sirve en un puerto local y se muestra en una ventana propia
# (Microsoft Edge o Google Chrome en modo aplicación, sin barra de
# direcciones, con un perfil aparte). Al cerrar la ventana termina la sesión
# y, si no se abre otra en unos segundos (p. ej., al recargar), se cierra R.

desktop_state <- new.env(parent = emptyenv())
desktop_state$sessions <- 0L

# Navegador para la ventana de la aplicación (Windows): Edge viene con Windows
# 10 y 11; si no, Chrome. NULL si no hay ninguno.
desktop_browser <- function() {
  if (.Platform$OS.type != "windows") return(NULL)
  roots <- c(Sys.getenv("ProgramFiles(x86)"), Sys.getenv("ProgramFiles"), Sys.getenv("LOCALAPPDATA"))
  roots <- roots[nzchar(roots)]
  cand <- c(file.path(roots, "Microsoft", "Edge", "Application", "msedge.exe"),
            file.path(roots, "Google", "Chrome", "Application", "chrome.exe"))
  cand <- cand[file.exists(cand)]
  if (length(cand)) cand[1] else NULL
}

# Abre la dirección en una ventana de aplicación (o, si no se puede, en el
# navegador predeterminado).
desktop_open <- function(url) {
  browser <- desktop_browser()
  if (is.null(browser)) return(utils::browseURL(url))
  profile <- file.path(tools::R_user_dir("comet", "data"), "ventana")
  dir.create(profile, recursive = TRUE, showWarnings = FALSE)
  system2(browser, c(paste0("--app=", url), paste0("--user-data-dir=", shQuote(profile)), "--no-first-run",
                     "--no-default-browser-check", "--window-size=1440,900"), wait = FALSE)
}

desktop_session_started <- function() {
  if (!isTRUE(getOption("comet.desktop"))) return(invisible())
  desktop_state$sessions <- desktop_state$sessions + 1L
}

desktop_session_ended <- function() {
  if (!isTRUE(getOption("comet.desktop"))) return(invisible())
  desktop_state$sessions <- desktop_state$sessions - 1L
  later::later(function() if (desktop_state$sessions <= 0L) shiny::stopApp(), 5)
}

#' Abre COMET como programa de escritorio
#'
#' Lo usa el instalador de Windows: sirve la aplicación en un puerto local
#' libre y la muestra en una ventana propia (Edge o Chrome en modo
#' aplicación). Al cerrar la ventana, se cierra R.
#'
#' @inheritParams run_app
#' @param port Puerto; por defecto, uno libre al azar.
#' @export
run_desktop <- function(lang = "es", port = NULL) {
  old <- options(comet.desktop = TRUE)
  on.exit(options(old), add = TRUE)
  args <- list(comet_app(lang = lang), host = "127.0.0.1", launch.browser = desktop_open, quiet = TRUE)
  if (!is.null(port)) args$port <- port
  do.call(shiny::runApp, args)
}
