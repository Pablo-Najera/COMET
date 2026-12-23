# Deshacer y Rehacer de COMET, y barra superior común a las dos ventanas

test_that("deshace y rehace datos, variables, an\u00e1lisis y opciones, en orden", {
  shiny::testServer(comet:::app_server, {
    go <- function(dir) session$setInputs(cm_history = list(dir = dir, nonce = stats::runif(1)))
    session$setInputs(ribbon_action = list(action = "example", nonce = 1))
    session$elapse(600)
    ds0 <- dataset()
    # Reci\u00e9n abierto no hay nada que deshacer.
    expect_length(hist$undo, 0); go("undo"); expect_identical(dataset(), ds0)
    # 1. Una celda.
    session$setInputs(grid_edits = list(edits = list(list(row = 1, var = "edad", value = "99")), nonce = 1))
    ds1 <- dataset(); expect_equal(ds1$data$edad[1], 99)
    # 2. Se cambia el nombre de una variable.
    session$setInputs(new_analysis = list(id = "descriptives", nonce = 1))
    session$elapse(600)
    id <- names(st$inst)
    st$inst[[id]]$options$vars <- "edad"
    session$elapse(600)
    session$setInputs(var_edit = list(var = "edad", field = "name", value = "anios", nonce = 1))
    expect_equal(st$inst[[id]]$options$vars, "anios"); ds2 <- dataset()
    # 3. Se elimina el an\u00e1lisis.
    res <- st$res[[id]]()
    session$setInputs(remove_instance = id)
    expect_length(st$inst, 0)
    session$elapse(600)
    n <- length(hist$undo); expect_equal(n, 5)     # celda, alta, variables, nombre y baja
    go("undo"); expect_equal(names(st$inst), id); expect_equal(ids$analysis, id)
    expect_identical(st$res[[id]](), res)          # sin recalcular
    go("undo"); expect_identical(dataset(), ds1); expect_equal(st$inst[[id]]$options$vars, "edad")
    go("undo"); expect_length(st$inst[[id]]$options$vars, 0)
    go("undo"); expect_length(st$inst, 0)
    go("undo"); expect_identical(dataset(), ds0); expect_length(hist$undo, 0); expect_length(hist$redo, 5)
    for (k in 1:4) go("redo")
    expect_identical(dataset(), ds2); expect_equal(st$inst[[id]]$options$vars, "anios")
    go("redo"); expect_length(st$inst, 0); expect_length(hist$redo, 0)
    # Un cambio nuevo olvida lo que se pod\u00eda rehacer.
    go("undo"); session$setInputs(grid_action = list(action = "delete_case", row = 1, nonce = 1)); session$elapse(600)
    expect_length(hist$redo, 0)
    # Otros datos: empieza de nuevo.
    load_dataset(example_dataset()); session$elapse(600)
    expect_length(hist$undo, 0)
  })
})

test_that("guardar variables con los resultados no es un paso aparte ni borra Rehacer", {
  shiny::testServer(comet:::app_server, {
    go <- function(dir) session$setInputs(cm_history = list(dir = dir, nonce = stats::runif(1)))
    session$setInputs(ribbon_action = list(action = "example", nonce = 1)); session$elapse(600)
    session$setInputs(new_analysis = list(id = "descriptives", nonce = 1)); session$elapse(600)
    id <- names(st$inst); st$inst[[id]]$options$vars <- "edad"
    n <- length(hist$undo)
    r <- results(note("x")); r$save <- list(z_edad = list(values = as.numeric(seq_len(nrow(dataset()$data)))))
    finish(id, r); session$elapse(600)
    expect_true("z_edad" %in% names(dataset()$vars)); expect_length(hist$undo, n + 1)
    go("undo"); expect_false("z_edad" %in% names(dataset()$vars)); expect_length(st$inst[[id]]$options$vars, 0)
    session$elapse(1200); expect_length(hist$redo, 1)
    go("redo"); expect_true("z_edad" %in% names(dataset()$vars))
  })
})

test_that("el diagrama de SEM usa el mismo historial y Estimar no es un paso", {
  shiny::testServer(comet:::app_server, {
    go <- function(dir) session$setInputs(cm_history = list(dir = dir, nonce = stats::runif(1)))
    session$setInputs(ribbon_action = list(action = "example", nonce = 1)); session$elapse(600)
    add_analysis("sem", options = resolve_options(get_analysis("sem"), modifyList(default_options("sem"), list(observed = c("ansiedad_pre", "ansiedad_post", "edad"),
      exogenous = c("ansiedad_pre", "edad"), endogenous = "ansiedad_post")), dataset()))
    session$elapse(600); id <- names(st$inst); n <- length(hist$undo)
    session$setInputs(sem_edit = list(id = id, from = "ansiedad_pre", to = "ansiedad_post", nonce = 1))
    session$setInputs(sem_edit = list(id = id, from = "edad", to = "ansiedad_post", nonce = 2))
    two <- st$inst[[id]]$options$paths; session$elapse(600)
    expect_length(hist$undo, n + 2)
    session$setInputs(sem_estimate = list(id = id, nonce = 1)); session$elapse(600)
    expect_true(nzchar(st$inst[[id]]$options$estimate)); expect_length(hist$undo, n + 2)
    go("undo"); one <- st$inst[[id]]$options$paths; expect_false(identical(one, two))
    go("redo"); expect_identical(st$inst[[id]]$options$paths, two)
    go("undo"); go("undo"); expect_length(st$inst[[id]]$options$paths, 0)
  })
})

test_that("los mismos botones, en el mismo orden, en las dos ventanas", {
  keys <- function(x) regmatches(x, gregexpr('data-cm-(do="[a-z]+"|manual|drawer-tab)', x))[[1]]
  for (l in comet_languages()) {
    a <- as.character(comet:::header_actions_ui(l)); b <- as.character(comet:::header_actions_ui(l, quali = TRUE))
    expect_equal(keys(a), keys(b))
    expect_equal(sub("data-cm-", "", keys(a)), c('do="window"', 'do="undo"', 'do="redo"', 'do="save"', "manual", "drawer-tab"))
  }
  expect_match(as.character(comet:::header_actions_ui("es")), "Guardar proyecto (Ctrl + S)", fixed = TRUE)
  expect_match(as.character(comet:::header_actions_ui("es", TRUE)), "Manual de COMET + QUALI", fixed = TRUE)
})

test_that("las preferencias cambiadas en QUALI llegan a COMET y al rev\u00e9s", {
  shiny::testServer(comet:::app_server, {
    session$setInputs(stored_settings = list())
    expect_equal(hub$windows(), 0)
    hub$settings_in(list(settings = modifyList(settings(), list(decimals = 4L)), nonce = 1)); session$flushReact()
    expect_equal(settings()$decimals, 4L); expect_equal(hub$settings()$decimals, 4L)
  })
  hub <- shiny::isolate(comet:::quali_hub())
  shiny::testServer(function(input, output, session) comet:::quali_server(input, output, session, hub), {
    expect_equal(shiny::isolate(hub$windows()), 1)
    session$flushReact(); session$setInputs(set_lang = "en", set_decimal = "."); session$elapse(1000)
    session$setInputs(set_lang = "es"); session$elapse(1000)
    session$setInputs(set_decimal = ","); session$elapse(1000)
    expect_equal(shiny::isolate(hub$settings_in())$settings$decimal, ",")
  })
  expect_equal(shiny::isolate(hub$windows()), 0)
})
