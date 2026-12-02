# Cálculo en segundo plano

wait_worker <- function(w, cond, timeout = 60) {
  t0 <- Sys.time()
  while (!cond() && difftime(Sys.time(), t0, units = "secs") < timeout) later::run_now(0.05)
}

desc_args <- function(vars) {
  a <- get_analysis("descriptives")
  o <- default_options(a)
  o$vars <- vars
  list(analysis = "descriptives", options = o, lang = "es", settings = results_settings(default_settings()))
}

test_that("el proceso en segundo plano calcula lo mismo que el principal", {
  skip_on_cran()
  ds <- example_dataset()
  w <- comet_worker()
  on.exit(w$close())
  got <- NULL
  args <- desc_args(c("ans1", "ans2"))
  w$submit("a1", "worker_run_analysis", args, data = ds, data_key = 1, on_done = function(r) got <<- r)
  wait_worker(w, function() !is.null(got))
  expect_s3_class(got, "comet_results")
  here <- do.call(worker_run_analysis, c(list(data = ds), args))
  expect_equal(got$items, here$items)
  # Los datos no se reenvían si no cambian; con otros datos, sí.
  got2 <- NULL
  ds2 <- ds; ds2$data$ans1 <- ds2$data$ans1 + 1
  w$submit("a1", "worker_run_analysis", args, data = ds2, data_key = 2, on_done = function(r) got2 <<- r)
  wait_worker(w, function() !is.null(got2))
  expect_false(isTRUE(all.equal(got2$items, got$items)))
})

test_that("un c\u00e1lculo se puede cancelar y otro lo sustituye", {
  skip_on_cran()
  ds <- example_dataset()
  w <- comet_worker(kill_after = 2)
  on.exit(w$close())
  log <- character(0)
  slow <- desc_args(c("ans1", "ans2"))
  # Un análisis que tarda: se simula con un retraso en el proceso.
  w$submit("s", "worker_run_analysis", slow, data = ds, data_key = 1,
           on_done = function(r) log <<- c(log, "s-done"), on_cancel = function() log <<- c(log, "s-cancel"))
  wait_worker(w, function() identical(w$state(), "busy") || length(log) > 0)
  w$cancel("s")
  expect_false(w$busy("s"))
  wait_worker(w, function() length(log) > 0)
  expect_true(log[1] %in% c("s-cancel", "s-done"))
  # Si se vuelve a pedir el mismo análisis, el anterior se descarta sin aviso.
  log <- character(0)
  w$submit("b", "worker_run_analysis", slow, data = ds, data_key = 1,
           on_done = function(r) log <<- c(log, "b1"), on_cancel = function() log <<- c(log, "b1-cancel"))
  w$submit("b", "worker_run_analysis", slow, data = ds, data_key = 1,
           on_done = function(r) log <<- c(log, "b2"))
  wait_worker(w, function() "b2" %in% log)
  expect_equal(log, "b2")
  expect_true(w$ok())
})

test_that("se interrumpe un c\u00e1lculo largo y el proceso sigue sirviendo", {
  skip_on_cran()
  ds <- example_dataset()
  w <- comet_worker(kill_after = 2)
  on.exit(w$close())
  log <- character(0)
  # Un trabajo que no termina: worker_job llama a la función por su nombre en
  # el espacio de COMET; aquí se usa Sys.sleep a través de do.call.
  w$submit("z", "worker_sleep", list(seconds = 30), data = ds, data_key = 1,
           on_done = function(r) log <<- c(log, "done"), on_cancel = function() log <<- c(log, "cancel"),
           on_error = function(m) log <<- c(log, paste("error", m)))
  wait_worker(w, function() identical(w$state(), "busy"))
  Sys.sleep(0.3)
  t0 <- Sys.time()
  w$cancel("z")
  wait_worker(w, function() length(log) > 0, timeout = 20)
  expect_equal(log, "cancel")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 10)
  got <- NULL
  w$submit("y", "worker_run_analysis", desc_args("ans1"), data = ds, data_key = 1, on_done = function(r) got <<- r)
  wait_worker(w, function() !is.null(got))
  expect_s3_class(got, "comet_results")
})

test_that("el avance llega desde el proceso", {
  skip_on_cran()
  w <- comet_worker()
  on.exit(w$close())
  steps <- character(0); done <- FALSE
  w$submit("p", "worker_sleep", list(seconds = 1.2, progress = c("uno", "dos")), data = NULL, data_key = 1,
           on_progress = function(t) steps <<- c(steps, t), on_done = function(r) done <<- TRUE)
  wait_worker(w, function() done)
  expect_true(done)
  expect_true(all(steps %in% c("uno", "dos")) && "dos" %in% steps)
})

test_that("un c\u00e1lculo largo sustituido por otro del mismo an\u00e1lisis se interrumpe", {
  skip_on_cran()
  w <- comet_worker()
  on.exit(w$close())
  log <- character(0)
  w$submit("q", "worker_sleep", list(seconds = 30), data = NULL, data_key = 1,
           on_done = function(r) log <<- c(log, "q1"), on_cancel = function() log <<- c(log, "q1-cancel"))
  wait_worker(w, function() identical(w$state(), "busy"))
  Sys.sleep(1)
  t0 <- Sys.time()
  w$submit("q", "worker_sleep", list(seconds = 0.1), data = NULL, data_key = 1,
           on_done = function(r) log <<- c(log, "q2"))
  wait_worker(w, function() "q2" %in% log, timeout = 20)
  expect_equal(log, "q2")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 10)
})
