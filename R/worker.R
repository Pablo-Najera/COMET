# Cálculo en segundo plano ------------------------------------------------------------------
#
# Los análisis se calculan en un proceso de R aparte y persistente (callr), con
# COMET ya cargado, de modo que la interfaz no se bloquea y un cálculo se
# puede cancelar. Hay un solo proceso por sesión (así la caché de los cálculos
# costosos, cached(), se conserva entre cálculos) y una cola con, como mucho,
# un trabajo por análisis:
#
# - Si se pide de nuevo un análisis que está en la cola, se sustituye.
# - Si se pide de nuevo el que se está calculando (p. ej., porque cambió una
#   opción), se interrumpe y se calcula el nuevo.
# - cancel() interrumpe o quita de la cola el de un análisis.
# - Si un cálculo interrumpido no se detiene en unos segundos (p. ej., porque
#   está dentro de código en C), se cierra el proceso y se abre otro.
#
# El avance de los métodos largos (make_progress()) llega por un archivo
# temporal que el proceso principal lee cada 0,1 s. Los datos solo se envían
# al proceso cuando cambian.
#
# Si el proceso no se puede iniciar o se detiene, los trabajos pendientes
# reciben on_error y worker$ok() pasa a FALSE; la aplicación calcula entonces
# como antes, en el proceso principal.
#
# Las funciones que se ejecutan en el proceso (worker_init(), worker_job())
# han de ser autónomas: callr no envía su entorno.

# Dónde está COMET para cargarlo en el proceso: la carpeta del código si se
# trabaja con devtools::load_all(); si no (NULL), el paquete instalado.
worker_package_path <- function() {
  if (isNamespaceLoaded("pkgload") && isTRUE(tryCatch(pkgload::is_dev_package("comet"), error = function(e) FALSE)))
    return(getNamespaceInfo("comet", "path"))
  NULL
}

worker_init <- function(path) {
  if (!is.null(path)) pkgload::load_all(path, quiet = TRUE, export_all = TRUE, helpers = FALSE, attach_testthat = FALSE)
  else loadNamespace("comet")
  invisible(TRUE)
}

# Datos que guarda el proceso entre cálculos.
worker_store <- new.env(parent = emptyenv())

worker_job <- function(fun, args, data, set_data, progress_file) {
  store <- get("worker_store", envir = asNamespace("comet"))
  if (set_data) store$data <- data
  options(comet.progress = function(text) try(writeLines(text, progress_file), silent = TRUE))
  on.exit(options(comet.progress = NULL), add = TRUE)
  args$data <- store$data
  do.call(get(fun, envir = asNamespace("comet")), args)
}

# Análisis que se ejecuta en el proceso.
worker_run_analysis <- function(data, analysis, options, lang, settings) {
  run_analysis(analysis, data, options, lang = lang, settings = settings)
}

# Espera (para las pruebas): avisa del avance con los textos de progress.
worker_sleep <- function(data, seconds, progress = character(0)) {
  steps <- max(length(progress), 1)
  for (i in seq_len(steps)) {
    if (length(progress)) { f <- getOption("comet.progress"); if (is.function(f)) f(progress[i]) }
    Sys.sleep(seconds / steps)
  }
  TRUE
}

#' Proceso de cálculo en segundo plano
#'
#' @param poll Intervalo de consulta, en segundos.
#' @param min_run Segundos mínimos de cálculo antes de interrumpirlo.
#' @param kill_after Segundos que se espera a que un cálculo interrumpido se
#'   detenga antes de cerrar el proceso.
#' @return Lista de funciones: `submit(id, fun, args, data, data_key,
#'   on_done, on_error, on_progress, on_cancel)`, `cancel(id)`, `busy(id)`,
#'   `ok()`, `state()` y `close()`.
#' @keywords internal
#' @noRd
comet_worker <- function(poll = 0.1, kill_after = 3, min_run = 0.5) {
  w <- new.env(parent = emptyenv())
  w$queue <- list()           # trabajos pendientes, por identificador
  w$job <- NULL               # trabajo en curso
  w$ticking <- FALSE
  w$restarts <- 0L
  path <- worker_package_path()

  start_session <- function() {
    w$data_key <- NULL
    # En Windows, sin ventana de consola (programa de escritorio).
    opts <- callr::r_session_options(extra = list(windows_hide_window = TRUE))
    w$rs <- tryCatch(callr::r_session$new(options = opts, wait = FALSE), error = function(e) NULL)
    w$state <- if (is.null(w$rs)) "failed" else "starting"   # starting, init, idle, busy, failed, closed
  }
  start_session()

  schedule <- function() {
    if (w$ticking || w$state %in% c("failed", "closed")) return()
    w$ticking <- TRUE
    later::later(tick, poll)
  }

  start_next <- function() {
    if (w$state != "idle" || !length(w$queue)) return()
    job <- w$queue[[1]]; w$queue[[1]] <- NULL
    set_data <- !identical(job$data_key, w$data_key)
    job$progress_file <- tempfile("comet-progress-")
    job$last_progress <- ""
    ok <- tryCatch({
      w$rs$call(worker_job, list(fun = job$fun, args = job$args, data = if (set_data) job$data,
                                 set_data = set_data, progress_file = job$progress_file))
      TRUE
    }, error = function(e) FALSE)
    job$data <- NULL
    job$started_at <- Sys.time()
    w$job <- job
    if (!ok) { restart(); return() }
    if (set_data) w$data_key <- job$data_key
    w$state <- "busy"
  }

  # El proceso falla: los trabajos pendientes reciben on_error (salvo los ya
  # cancelados, que reciben on_cancel).
  fail_all <- function(msg = "worker failed") {
    jobs <- c(if (!is.null(w$job)) list(w$job), unname(w$queue))
    w$job <- NULL; w$queue <- list()
    w$state <- "failed"
    if (!is.null(w$rs)) try(w$rs$kill(), silent = TRUE)
    for (j in jobs) {
      if (isTRUE(j$cancelled)) { if (is.function(j$on_cancel)) j$on_cancel() }
      else if (is.function(j$on_error)) j$on_error(msg)
    }
  }

  read_progress <- function() {
    f <- w$job$progress_file
    if (is.null(f) || !file.exists(f)) return()
    txt <- tryCatch(readLines(f, warn = FALSE), error = function(e) character(0))
    if (length(txt) && !identical(txt[length(txt)], w$job$last_progress)) {
      w$job$last_progress <- txt[length(txt)]
      if (is.function(w$job$on_progress)) tryCatch(w$job$on_progress(txt[length(txt)]), error = function(e) NULL)
    }
  }

  # Cierra el proceso y abre otro; el trabajo en curso se da por cancelado
  # (si lo estaba) o vuelve a la cola. Tras dos reinicios seguidos sin
  # terminar ningún trabajo, se desiste.
  restart <- function() {
    job <- w$job
    w$job <- NULL
    if (!is.null(job$progress_file)) unlink(job$progress_file)
    try(w$rs$kill(), silent = TRUE)
    w$restarts <- w$restarts + 1L
    if (w$restarts > 2L) { if (!is.null(job) && !isTRUE(job$cancelled)) w$queue <- c(stats::setNames(list(job), job$id), w$queue); fail_all(); return() }
    start_session()
    if (is.null(job)) return()
    if (isTRUE(job$cancelled)) { if (is.function(job$on_cancel)) job$on_cancel() }
    else if (is.null(w$queue[[job$id]])) w$queue <- c(stats::setNames(list(job), job$id), w$queue)
  }

  finish_job <- function(msg) {
    job <- w$job
    if (!is.null(job$progress_file)) unlink(job$progress_file)
    w$job <- NULL
    w$state <- "idle"
    w$restarts <- 0L
    # Una interrupción a destiempo puede dejar el proceso en mal estado.
    if (!identical(tryCatch(w$rs$get_state(), error = function(e) "error"), "idle")) {
      try(w$rs$kill(), silent = TRUE)
      start_session()
    }
    # Un error en la respuesta (p. ej., una sesión que ya se cerró) no debe
    # detener el servidor: se descarta.
    safe <- function(expr) tryCatch(expr, error = function(e) invisible(NULL))
    if (isTRUE(job$cancelled)) {
      if (is.function(job$on_cancel)) safe(job$on_cancel())
    } else if (!is.null(msg$error)) {
      err <- msg$error
      txt <- if (!is.null(err$parent)) conditionMessage(err$parent) else conditionMessage(err)
      if (is.function(job$on_error)) safe(job$on_error(txt))
    } else if (is.function(job$on_done)) {
      safe(job$on_done(msg$result))
    }
  }

  tick <- function() {
    w$ticking <- FALSE
    if (w$state %in% c("failed", "closed")) return()
    if (!w$rs$is_alive()) { fail_all("worker stopped"); return() }
    st <- tryCatch(w$rs$poll_process(0), error = function(e) "error")
    if (identical(st, "error")) { fail_all(); return() }
    if (w$state == "starting" && st == "ready") {
      msg <- w$rs$read()
      if (is.null(msg) || identical(w$rs$get_state(), "starting")) { schedule(); return() }
      ok <- tryCatch({ w$rs$call(worker_init, list(path = path)); TRUE }, error = function(e) FALSE)
      if (!ok) { fail_all(); return() }
      w$state <- "init"
    } else if (w$state == "init" && st == "ready") {
      msg <- w$rs$read()
      code <- if (is.null(msg$code)) 0 else msg$code
      if (code >= 500 || !is.null(msg$error)) { fail_all("init failed"); return() }
      if (code >= 200 && code < 300) w$state <- "idle"
    } else if (w$state == "busy") {
      msg <- if (st == "ready") w$rs$read()
      code <- if (is.null(msg$code)) 0 else msg$code
      if (code >= 500) {
        # El proceso se ha cerrado o ha fallado.
        restart()
      } else if (code >= 200 && code < 300) {
        finish_job(msg)
      } else if (isTRUE(w$job$cancelled) && is.null(w$job$interrupted_at) && secs(w$job$started_at) > min_run) {
        interrupt_now()
      } else if (!is.null(w$job$interrupted_at) && secs(w$job$interrupted_at) > kill_after) {
        # No se detiene: se cierra el proceso y se abre otro.
        restart()
      } else {
        read_progress()
      }
    }
    start_next()
    if (w$state %in% c("starting", "init", "busy") || length(w$queue)) schedule()
  }

  # Se interrumpe el cálculo en curso. Una interrupción justo al empezar
  # puede dejar el proceso en mal estado, así que antes de min_run segundos
  # solo se marca (si no termina antes, se interrumpe en la consulta
  # siguiente).
  secs <- function(t) as.numeric(difftime(Sys.time(), t, units = "secs"))
  interrupt_now <- function() {
    w$job$interrupted_at <- Sys.time()
    try(w$rs$interrupt(), silent = TRUE)
  }
  interrupt_current <- function(notify) {
    if (is.null(w$job)) return()
    if (!notify) w$job$on_cancel <- NULL
    if (isTRUE(w$job$cancelled)) return()
    w$job$cancelled <- TRUE
    if (secs(w$job$started_at) > min_run) interrupt_now()
  }

  schedule()

  list(
    submit = function(id, fun, args = list(), data = NULL, data_key = NULL,
                      on_done = NULL, on_error = NULL, on_progress = NULL, on_cancel = NULL) {
      if (w$state %in% c("failed", "closed")) return(invisible(FALSE))
      job <- list(id = id, fun = fun, args = args, data = data, data_key = data_key, on_done = on_done,
                  on_error = on_error, on_progress = on_progress, on_cancel = on_cancel)
      # Si se está calculando este mismo análisis, se interrumpe sin avisar:
      # lo sustituye el nuevo.
      if (!is.null(w$job) && identical(w$job$id, id)) interrupt_current(notify = FALSE)
      w$queue[[id]] <- NULL
      w$queue[[id]] <- job
      start_next()
      schedule()
      invisible(TRUE)
    },
    cancel = function(id) {
      if (!is.null(w$queue[[id]])) {
        job <- w$queue[[id]]; w$queue[[id]] <- NULL
        if (is.function(job$on_cancel)) job$on_cancel()
      }
      if (!is.null(w$job) && identical(w$job$id, id)) interrupt_current(notify = TRUE)
      invisible(TRUE)
    },
    # Quita un análisis (p. ej., al cerrarlo) sin avisar.
    drop = function(id) {
      w$queue[[id]] <- NULL
      if (!is.null(w$job) && identical(w$job$id, id)) interrupt_current(notify = FALSE)
      invisible(TRUE)
    },
    busy = function(id = NULL) {
      if (is.null(id)) return(!is.null(w$job) || length(w$queue) > 0)
      (!is.null(w$job) && identical(w$job$id, id) && !isTRUE(w$job$cancelled)) || !is.null(w$queue[[id]])
    },
    ok = function() !w$state %in% c("failed", "closed"),
    state = function() w$state,
    close = function() {
      w$state <- "closed"
      w$queue <- list(); w$job <- NULL
      if (!is.null(w$rs)) try(w$rs$close(grace = 0), silent = TRUE)
      invisible(TRUE)
    }
  )
}
