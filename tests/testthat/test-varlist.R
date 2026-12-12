test_that("la sección Variables empieza con la lista de variables y cada caja lleva sus datos", {
  ds <- example_dataset()
  for (id in c("anova", "ttest_ind", "viz_hist", "factor")) {
    a <- get_analysis(id)
    vals <- default_options(a)
    sec <- Filter(function(o) identical(o$type, "section") && identical(o$kind, "variables"), a$options)[[1]]
    html <- as.character(comet:::build_option_ui(sec, "a1", vals, ds, "es"))
    expect_match(html, "cm-varlist", info = id)
    expect_lt(regexpr("cm-varlist", html), regexpr("cm-opt-variables\"", html, fixed = TRUE) + 1e6)
    expect_equal(lengths(regmatches(html, gregexpr("class=\"cm-varlist-item\"", html))), length(ds$vars), info = id)
    expect_match(html, "data-measures=\"", info = id)
    expect_match(html, "cm-varlist-send", info = id)
  }
  # Sin datos, no hay lista.
  a <- get_analysis("anova")
  sec <- Filter(function(o) identical(o$type, "section") && identical(o$kind, "variables"), a$options)[[1]]
  expect_false(grepl("cm-varlist\"", as.character(comet:::build_option_ui(sec, "a1", default_options(a), NULL, "es"))))
})
