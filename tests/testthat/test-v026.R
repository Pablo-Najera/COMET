# Versión 0.2.6: correlaciones entre errores en SEM, nivel de confianza en % y coherencia general.
datos_err <- function() {
  set.seed(21); n <- 400; g <- rep(1:2, each = n / 2)
  A <- rnorm(n); B <- .5 * A + rnorm(n); u <- rnorm(n, 0, .5)
  it <- function(f, p) { x <- sapply(c(.9, .8, .7), function(k) k * f + rnorm(n, 0, .7)); colnames(x) <- paste0(p, 1:3); x }
  a <- it(A, "a"); a[, 1:2] <- a[, 1:2] + u
  d <- data.frame(a, it(B, "b"), g = g); ds <- comet_dataset(d, "err")
  for (v in names(d)) ds <- set_measure(ds, v, if (v == "g") "nominal" else "continuous")
  ds
}
opc_err <- function(...) c(list(items = c(paste0("a", 1:3), paste0("b", 1:3)),
  factors = list(list(name = "A", items = paste0("a", 1:3)), list(name = "B", items = paste0("b", 1:3))),
  exogenous = "A", endogenous = "B", paths = list(list(from = "A", to = "B", type = "reg", eq = "")), estimator = "ML"), list(...))
sem_err <- function(o, ds, ...) {
  a <- get_analysis("sem"); o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, ds)))
  run_analysis("sem", ds, o, ...)
}
tabla_err <- function(r, titulo) {
  t <- Filter(function(i) identical(i$type, "table") && identical(localize(i$title), titulo), r$items)
  if (length(t)) t[[1]] else NULL
}
errores <- c("a1 \u2013 a2", "b2 \u2013 b3")

test_that("SEM: las correlaciones entre errores salen sin marcar nada y coinciden con lavaan", {
  ds <- datos_err()
  m <- "A =~ a1+a2+a3\nB =~ b1+b2+b3\nB ~ A\na1 ~~ a2\nb2 ~~ b3"
  ref <- lavaan::sem(m, ds$data, std.lv = TRUE)
  pe <- lavaan::parameterEstimates(ref, standardized = TRUE); pe <- pe[pe$op == "~~" & pe$lhs != pe$rhs, ]
  t <- tabla_err(sem_err(opc_err(error_cors = errores), ds), "Correlaciones entre errores")$data
  expect_equal(t$label, errores)
  expect_equal(t$b, pe$est, tolerance = 1e-4); expect_equal(t$se, pe$se, tolerance = 1e-4)
  expect_equal(t$p, pe$pvalue, tolerance = 1e-4); expect_equal(t$beta, pe$std.all, tolerance = 1e-4)
  # Sin ellas, no hay tabla.
  expect_null(tabla_err(sem_err(opc_err(), ds), "Correlaciones entre errores"))
  # Con sintaxis propia.
  s <- tabla_err(sem_err(list(syntax = m), ds), "Correlaciones entre errores")$data
  expect_equal(s$beta, pe$std.all, tolerance = 1e-3)
  # En multigrupo, las de cada grupo.
  rg <- lavaan::sem(m, ds$data, std.lv = TRUE, group = "g", group.label = c("1", "2"), group.equal = c("loadings", "intercepts"))
  pg <- lavaan::parameterEstimates(rg, standardized = TRUE); pg <- pg[pg$op == "~~" & pg$lhs != pg$rhs, ]
  g <- tabla_err(sem_err(opc_err(error_cors = errores, group = "g", inv_level = "scalar", invariance = FALSE), ds), "Correlaciones entre errores")$data
  expect_equal(g$beta, pg$std.all, tolerance = 1e-3); expect_equal(as.character(g$group), as.character(pg$group))
})

test_that("SEM y An\u00e1lisis factorial dan las mismas correlaciones entre errores", {
  ds <- datos_err(); o <- opc_err(error_cors = errores)
  f <- run_analysis("factor", ds, list(items = o$items, model = "cfa", factors = o$factors, error_cors = errores, estimator = "ML"))
  expect_equal(tabla_err(f, "Correlaciones entre errores")$data$r, tabla_err(sem_err(o, ds), "Correlaciones entre errores")$data$beta, tolerance = 1e-3)
})

test_that("Diagrama de SEM: valor de las correlaciones entre errores", {
  esp <- sem_spec(resolve_options(get_analysis("sem"), opc_err(error_cors = errores), datos_err()))
  textos <- function(coef) {
    g <- sem_diagram(esp, coef = coef)$plot
    unlist(lapply(g$layers, function(l) if (is.data.frame(l$data)) l$data$label))
  }
  expect_true(all(c(".31*", "-.12") %in% textos(list("cov:a1|a2" = ".31*", "cov:b2|b3" = "-.12"))))
  expect_false(any(c(".31*", "-.12") %in% textos(list())))
})

test_that("Diagrama de SEM: un arco no pasa por detr\u00e1s de otra variable; el movido a mano se respeta", {
  nm <- c("F1", "F2", "F3", "W")
  esp <- list(latents = stats::setNames(lapply(1:3, function(i) paste0("i", i, 1:3)), nm[1:3]), observed = c("W", "Y"),
              roles = list(exo = nm, med = character(0), endo = "Y"), vars = c(nm, "Y"), errors = character(0), nocov = list(), eqs = list(),
              paths = lapply(nm, function(v) list(from = v, to = "Y", type = "reg", eq = "")))
  factor_de <- function(pos, k = "cov:F1|W") Filter(function(p) p$key == k, sem_diagram(esp, FALSE, pos = pos)$picks)[[1]]$m
  expect_equal(factor_de(list(), "cov:F1|F2"), 1)
  expect_false(isTRUE(all.equal(factor_de(list(W = c(4, .4))), 1)))
  expect_equal(factor_de(list(W = c(4, .4), "~cov:F1|W" = 1.5)), 1.5)
  expect_equal(factor_de(list(W = c(4, .4), "~cov:F1|W" = -.5)), -.5)
})

test_that("SEM: nivel de confianza en %, y los proyectos anteriores (0.95) dan lo mismo", {
  a <- get_analysis("sem"); ds <- datos_err()
  expect_equal(default_options(a)$ci_level, 95)
  viejo <- resolve_options(a, opc_err(ci_level = .9), ds); nuevo <- resolve_options(a, opc_err(ci_level = 90), ds)
  expect_equal(viejo$ci_level, 90); expect_identical(sem_key(viejo), sem_key(nuevo))
  # La clave de un modelo ya estimado no cambia respecto a la 0.2.5.
  x <- nuevo[intersect(sem_spec_ids(), names(nuevo))]; x$ci_level <- .9
  expect_identical(sem_key(nuevo), substr(rlang::hash(x), 1, 16))
  t <- tabla_err(sem_err(opc_err(ci_level = 90), ds), "Efectos directos")
  pe <- lavaan::parameterEstimates(lavaan::sem("A =~ a1+a2+a3\nB =~ b1+b2+b3\nB ~ A", ds$data, std.lv = TRUE), level = .9)
  expect_equal(t$data$ci, format_ci(pe$ci.lower[pe$op == "~"], pe$ci.upper[pe$op == "~"], 2, "es"))
  expect_true(any(vapply(t$columns, function(c) identical(localize(c$title), "IC 90 %"), TRUE)))
})

test_that("Coherencia: el nivel de confianza es el mismo campo en todos los an\u00e1lisis", {
  for (a in list_analyses(available_only = TRUE)) for (o in Filter(function(o) o$id %in% c("ci_level", "band_level"), flatten_options(a$options))) {
    expect_equal(c(o$default, o$min, o$max), c(95, 50, 99.9), info = a$id)
    expect_equal(localize(o$label), "Nivel de confianza (%)", info = a$id)
  }
  expect_equal(level_text(95), "95"); expect_equal(level_text(99.9), "99.9")
})

test_that("Coherencia: la nota de los asteriscos sigue el separador decimal y el estilo", {
  op <- options(comet.decimal = ".", comet.style = "apa"); on.exit(options(op))
  expect_match(stars_note(), "< .05. ", fixed = TRUE); expect_equal(dec_text("CFI .010 (Chen, 2007)."), "CFI .010 (Chen, 2007).")
  options(comet.decimal = ",")
  expect_match(stars_note(), "< ,05. ", fixed = TRUE); expect_equal(dec_text("CFI .010 (Chen, 2007)."), "CFI ,010 (Chen, 2007).")
})
