# La aplicación con el cálculo en segundo plano

test_that("la aplicaci\u00f3n calcula en segundo plano, cancela y vuelve a calcular", {
  skip_on_cran()
  old <- options(comet.background = TRUE)
  on.exit(options(old), add = TRUE)
  wait_for <- function(cond, timeout = 60) {
    t0 <- Sys.time()
    while (!cond() && difftime(Sys.time(), t0, units = "secs") < timeout) later::run_now(0.05)
  }
  shiny::testServer(
    comet:::app_server,
    {
      session$setInputs(ribbon_action = list(action = "example", nonce = 1))
      session$setInputs(new_analysis = list(id = "descriptives", nonce = 1))
      id <- ids$analysis
      expect_true(worker$ok())
      st$inst[[id]]$options$vars <- c("ans1", "ans2")
      compute(id)
      wait_for(function() !worker$busy() && inherits(shiny::isolate(st$res[[id]]()), "comet_results") &&
                 !identical(shiny::isolate(st$res[[id]]())$items[[1]]$type, "note"))
      r <- shiny::isolate(st$res[[id]]())
      expect_equal(r$items, run_analysis("descriptives", dataset(), st$inst[[id]]$options,
                                         lang = "es", settings = results_settings(settings()))$items)
      # Cancelar: queda una nota y el botón para calcular de nuevo.
      compute(id)
      session$setInputs(cm_cancel = list(id = id, t = 1))
      wait_for(function() !worker$busy())
      later::run_now(0.1)
      r <- shiny::isolate(st$res[[id]]())
      expect_true(isTRUE(r$cancelled))
      session$setInputs(cm_rerun = list(id = id, t = 2))
      wait_for(function() !worker$busy() && !isTRUE(shiny::isolate(st$res[[id]]())$cancelled))
      expect_false(isTRUE(shiny::isolate(st$res[[id]]())$cancelled))
      worker$close()
    }
  )
})
