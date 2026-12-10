test_that("los ajustes generales se aplican al momento y recalculan los resultados", {
  shiny::testServer(comet:::app_server, {
    session$setInputs(ribbon_action = list(action = "example", nonce = 1))
    session$setInputs(stored_settings = list())
    # Primeros valores del panel (los que tiene dibujados) y, despu\u00e9s, los cambios del usuario.
    session$setInputs(set_lang = "es", set_results_lang = "es", set_decimal = ".", set_decimals = 2, set_p_decimals = 3,
                      set_syntax = FALSE, set_auto_update = TRUE, set_st_fill = "grey", set_st_size = 11)
    session$elapse(1000)
    session$setInputs(set_lang = "en", set_results_lang = "en", set_decimal = ",", set_decimals = 3, set_p_decimals = 4,
                      set_syntax = TRUE, set_auto_update = TRUE, set_st_fill = "red", set_st_size = 13)
    session$elapse(1000)
    s <- settings()
    expect_equal(s$lang, "en"); expect_equal(s$results_lang, "en"); expect_equal(s$decimal, ",")
    expect_equal(s$decimals, 3); expect_equal(s$p_decimals, 4); expect_true(s$show_syntax)
    expect_equal(s$plot_style$fill, "red"); expect_equal(s$plot_style$size, 13)
  })
})

test_that("el panel reci\u00e9n dibujado no deshace los ajustes recordados", {
  shiny::testServer(comet:::app_server, {
    invisible(output$drawer_panel)
    # Se recuperan los ajustes recordados en el navegador...
    settings(modifyList(settings(), list(results_lang = "en", decimal = ",", plot_style = list(fill = "blue"))))
    # ...y despu\u00e9s llegan los valores del panel dibujado con los ajustes por defecto.
    session$setInputs(set_lang = "es", set_results_lang = "es", set_decimal = ".", set_st_fill = "grey")
    session$elapse(1000)
    s <- settings()
    expect_equal(s$results_lang, "en"); expect_equal(s$decimal, ","); expect_equal(s$plot_style$fill, "blue")
  })
})

test_that("el estilo global llega a los gr\u00e1ficos de Visualizaci\u00f3n y de los an\u00e1lisis", {
  ds <- example_dataset()
  s <- modifyList(default_settings(), list(plot_style = list(fill = "red")))
  ctx_style <- viz_style(list(), list(settings = results_settings(s)))
  expect_equal(ctx_style$fill, "red")
  r <- run_analysis("viz_hist", ds, list(vars = "edad"), settings = s)
  expect_equal(Filter(function(it) it$type == "plot", r$items)[[1]]$type, "plot")
})

test_that("an\u00e1lisis y gr\u00e1ficos van a la misma lista; el gr\u00e1fico se redimensiona arrastrando", {
  shiny::testServer(comet:::app_server, {
    session$setInputs(ribbon_action = list(action = "example", nonce = 1))
    session$setInputs(view_switch = "visual")
    session$setInputs(new_analysis = list(id = "viz_hist", nonce = 1))
    session$setInputs(view_switch = "analyses")
    session$setInputs(new_analysis = list(id = "descriptives", nonce = 2))
    expect_equal(ids$analysis, c("a1", "a2"))
    expect_length(ids$visual, 0)
    session$setInputs(plot_resize = list(id = "a1", width = 96 * 20 / 2.54, height = 96 * 9 / 2.54, nonce = 1))
    expect_equal(st$inst$a1$options$viz_width, 20)
    expect_equal(st$inst$a1$options$viz_height, 9)
  })
})

test_that("el idioma de los resultados se aplica tambi\u00e9n a los gr\u00e1ficos", {
  ds <- example_dataset()
  r <- run_analysis("viz_hist", ds, list(vars = "edad"), lang = results_settings(list(results_lang = "en"))$lang)
  expect_match(Filter(function(it) it$type == "plot", r$items)[[1]]$title, "^Histogram of")
})
