# Opciones que se muestran u ocultan según lo elegido (show_if)

test_that("las condiciones ocultan opciones, subgrupos y secciones vacías", {
  v <- default_options("factor")
  hid <- option_visibility("factor", v)
  # AFE por defecto: sin sintaxis, sin las opciones del regularizado ni del ECFA.
  expect_true(all(c("syntax", "reg_bic", "reg_position", "ecfa_rule") %in% hid))
  expect_false(any(c("rotation", "n_factors") %in% hid))
  # La sección de opciones avanzadas queda vacía y se oculta; su clave es "secN".
  a <- get_analysis("factor")
  keys <- vapply(a$options, `[[`, "", "key")
  kinds <- vapply(a$options, `[[`, "", "kind")
  expect_true(keys[kinds == "advanced"] %in% hid)
  v$model <- "reg"
  hid <- option_visibility("factor", v)
  expect_false(any(c("factors", "reg_bic", "reg_penalty", "reg_n_lambda") %in% hid))
  expect_true(all(c("rotation", "n_factors", "missing", "reg_position", "reg_gamma") %in% hid))
  expect_false("estimator" %in% hid)
  v$reg_bic <- FALSE; v$reg_penalty <- "mcp"
  expect_false(any(c("reg_position", "reg_gamma") %in% option_visibility("factor", v)))
})

test_that("lo oculto conserva su valor pero no se aplica", {
  a <- get_analysis("descriptives")
  v <- resolve_options(a, list(vars = "x", ci = FALSE, ci_level = 90))
  expect_equal(v$ci_level, 90)
  expect_equal(apply_visibility(a, v)$ci_level, 95)
  v$ci <- TRUE
  expect_equal(apply_visibility(a, v)$ci_level, 90)
})

test_that("las condiciones de comet_analysis() se comprueban", {
  expect_error(comet_analysis("x", "X", "descriptives", options = list(opt_checkbox("a", "A")),
                              run = function(...) NULL, conditions = list(b = function(v) TRUE)), "no existen")
})

test_that("el panel lleva las claves y las opciones ocultas", {
  a <- get_analysis("factor")
  html <- paste(vapply(a$options, function(o) as.character(build_option_ui(o, "i1", default_options(a), NULL, "es",
                                                                           hidden = option_visibility(a, default_options(a)))), ""),
                collapse = "")
  expect_match(html, 'data-cm-key="syntax"')
  expect_match(html, 'cm-cond-hidden[^>]*data-cm-key="syntax"|data-cm-key="syntax"[^>]*cm-cond-hidden')
})
