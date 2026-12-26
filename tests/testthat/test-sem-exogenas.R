# Covarianzas entre las exógenas en el diagrama (0.2.5): tenues, normales o sin dibujar.
datos_exo <- function() {
  set.seed(7); n <- 200; z <- rnorm(n)
  d <- data.frame(a = z + rnorm(n), b = z + rnorm(n), c = z + rnorm(n))
  d$y <- .4 * d$a + .2 * d$b + rnorm(n)
  ds <- comet_dataset(d, "exo"); for (v in names(d)) ds <- set_measure(ds, v, "continuous")
  ds
}
opciones <- function(...) c(list(observed = c("a", "b", "c", "y"), exogenous = c("a", "b", "c"), endogenous = "y", estimate = TRUE,
                                 paths = lapply(c("a", "b", "c"), function(v) list(from = v, to = "y", type = "reg", eq = ""))), list(...))
plot_de <- function(k) sem_diagram(sem_spec(resolve_options(get_analysis("sem"), opciones(), datos_exo())), exo_draw = k)$plot
dibujo <- function(r) Filter(function(i) !is.null(i$sem), r$items)[[1]]
capas <- function(p, g) which(vapply(p$layers, function(l) inherits(l$geom, g), TRUE))
colores <- function(p) vapply(p$layers[capas(p, "GeomCurve")], function(l) l$data$colour, "")

test_that("por defecto son tenues y los arcos van detrás de las variables", {
  r <- run_analysis("sem", datos_exo(), opciones())
  p <- dibujo(r)
  expect_equal(p$sem$exo, "faint")
  g <- plot_de("faint")
  expect_length(colores(g), 3)
  expect_false("black" %in% colores(g))
  expect_lt(max(capas(g, "GeomCurve")), min(capas(g, "GeomRect")))
  expect_true(all(colores(plot_de("normal")) == "black"))
})

test_that("sin dibujar: nota en la figura y las mismas estimaciones", {
  f <- function(k) {
    a <- get_analysis("sem"); o <- opciones(diagram_exo = k); o$estimate <- sem_key(apply_visibility(a, resolve_options(a, o, datos_exo())))
    run_analysis("sem", datos_exo(), o)
  }
  a <- f("faint"); b <- f("none"); p <- dibujo(b)
  expect_length(capas(plot_de("none"), "GeomCurve"), 0)
  expect_match(p$note, "que no se dibujan"); expect_no_match(dibujo(a)$note, "que no se dibujan")
  tab <- function(r) lapply(Filter(function(i) identical(i$type, "table"), r$items), `[[`, "data")
  expect_gt(length(tab(a)), 0)
  expect_equal(tab(a), tab(b))
  expect_identical(sem_key(opciones(diagram_exo = "none")), sem_key(opciones(diagram_exo = "faint")))
})

test_that("sin covarianzas entre exógenas no hay botón ni nota", {
  nc <- lapply(list(c("a", "b"), c("a", "c"), c("b", "c")), function(p) list(from = p[1], to = p[2], type = "nocov", eq = ""))
  o <- opciones(diagram_exo = "none"); o$paths <- c(o$paths, nc)
  p <- dibujo(run_analysis("sem", datos_exo(), o))
  expect_null(p$sem$exo); expect_no_match(p$note, "que no se dibujan")
})
