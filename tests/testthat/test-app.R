test_that("la aplicación se construye y responde a los flujos básicos", {
  app <- comet_app()
  expect_s3_class(app, "shiny.appobj")

  shiny::testServer(
    comet:::app_server,
    {
      session$setInputs(load_example = 1)
      expect_equal(nrow(dataset()$data), 120)

      session$setInputs(new_analysis = "descriptives")
      expect_equal(ids(), "a1")
      expect_equal(active(), "a1")

      session$setInputs(set_measure = list(var = "edad", measure = "ordinal", nonce = 1))
      expect_true(is.ordered(dataset()$data$edad))

      session$setInputs(remove_instance = "a1")
      expect_length(ids(), 0)
    }
  )
})
