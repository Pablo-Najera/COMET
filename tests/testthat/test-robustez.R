# Fallos encontrados en la revisión de la 0.2.4 con datos y opciones al azar.
errores_de <- function(r) unlist(lapply(Filter(function(i) identical(i$type, "error"), r$items), function(i) i$text))
sin_error_de_R <- function(r) {
  e <- errores_de(r)
  expect_false(any(grepl("\\[.*\\(", e)), info = paste(e, collapse = " | "))
}
valores <- function(r, k = 1) {
  t <- Filter(function(i) identical(i$type, "table"), r$items)[[k]]$data
  attr(t, "values") %||% t
}
`%||%` <- function(a, b) if (is.null(a)) b else a
datos_r <- function() {
  set.seed(4)
  n <- 40
  z <- rnorm(n)
  data.frame(y = rnorm(n) + z, a1 = rnorm(n) + z, a2 = rnorm(n) + z, a3 = rnorm(n) + z,
             ord = sample(c(0, 1, 2, 5), n, TRUE), g = rep(1:2, n / 2), sexo = sample(1:2, n, TRUE), const = 3, vacia = NA_real_)
}
preparados <- function(d, ord = "ord", nom = c("g", "sexo")) {
  ds <- comet_dataset(d, "robustez")
  for (v in names(d)) ds <- set_measure(ds, v, if (v %in% ord) "ordinal" else if (v %in% nom) "nominal" else "continuous")
  ds
}

test_that("la kappa ponderada respeta el orden aunque un juez no use una categoría", {
  set.seed(5)
  a <- sample(1:4, 60, TRUE)
  b <- pmin(4, pmax(1, a + sample(-1:1, 60, TRUE)))
  a[a == 2] <- 3
  d <- data.frame(j1 = a, j2 = b)
  k <- vapply(c("continuous", "ordinal"), function(m) {
    ds <- comet_dataset(d, "k")
    for (v in names(d)) ds <- set_measure(ds, v, m)
    v <- valores(run_analysis("agreement", ds, list(raters = names(d), weights = "quadratic", level = "ordinal", kripp = TRUE)))
    v$value[grepl("Kappa|Krippendorff", v$coef)]
  }, numeric(2))
  expect_equal(k[, 1], k[, 2])
  expect_equal(k[[1, 1]], 0.5820322, tolerance = 1e-6)  # psych::cohen.kappa(d)$weighted.kappa
  # Con etiquetas de texto: el orden de los niveles, aunque el primer juez se salte uno.
  R <- data.frame(j1 = factor(c("bajo", "alto"), levels = c("bajo", "medio", "alto"), ordered = TRUE),
                  j2 = factor(c("medio", "alto"), levels = c("bajo", "medio", "alto"), ordered = TRUE))
  expect_equal(rater_categories(R), c("bajo", "medio", "alto"))
  R$j1 <- factor(R$j1, levels = c("bajo", "alto"), ordered = TRUE)
  expect_equal(rater_categories(R), c("bajo", "medio", "alto"))
})

test_that("las correlaciones usan los códigos de las variables ordinales", {
  d <- datos_r()
  r <- run_analysis("correlation", preparados(d), list(vars = c("y", "ord"), layout = "pairs"))
  expect_equal(valores(r, 2)$pearson[[1]][["r"]], cor(d$y, d$ord))
})

test_that("los gráficos aceptan variables ordinales donde piden números", {
  ds <- preparados(datos_r())
  op <- list(viz_hist = list(vars = "ord"), viz_density = list(vars = "ord"), viz_box = list(vars = "ord", group = "g"),
             viz_violin = list(vars = "ord", group = "g"), viz_dots = list(vars = "ord"), viz_ridge = list(var = "ord", group = "g"),
             viz_qq = list(vars = "ord"), viz_scatter = list(x = "ord", y = "y"), viz_pairs = list(vars = c("ord", "y")),
             viz_corrheat = list(vars = c("ord", "y")), viz_density2d = list(x = "ord", y = "y"), viz_means = list(vars = "ord", group = "g"),
             viz_lines = list(measures = c("ord", "y")), viz_spaghetti = list(measures = c("ord", "y")))
  for (id in names(op)) {
    r <- suppressMessages(suppressWarnings(run_analysis(id, ds, op[[id]])))
    expect_null(errores_de(r), info = id)
  }
  r <- run_analysis("viz_box", ds, list(vars = "ord", group = "ord"))
  expect_match(errores_de(r), "dos cajas")
  r <- suppressWarnings(run_analysis("viz_corrheat", ds, list(vars = c("y", "a1", "const"), order = "cluster")))
  expect_null(errores_de(r))
  r <- suppressWarnings(run_analysis("viz_box", ds, list(vars = c("y", "vacia"))))
  sin_error_de_R(r)
})

test_that("en inglés, las medidas repetidas sin nombre de factor admiten todos los contrastes", {
  ds <- preparados(datos_r())
  for (lang in c("es", "en")) {
    r <- run_analysis("anova", ds, list(dv = c("a1", "a2", "a3"), between = "g", posthoc_terms = "Medida", contrast_factors = "Medida",
                                        se_factors = "Medida", se_compare = TRUE, plot_means = TRUE), lang = lang)
    expect_null(errores_de(r), info = lang)
    r <- run_analysis("manova", ds, list(dv = c("a1", "a2", "a3"), between = "g", posthoc_terms = "g"), lang = lang)
    sin_error_de_R(r)
  }
})

test_that("datos degenerados: mensajes claros, no errores de R", {
  ds <- preparados(datos_r())
  casos <- list(
    list("descriptives", list(vars = c("y", "vacia", "const"), freq = TRUE, plot_hist = TRUE, plot_box = TRUE)),
    list("ttest_one", list(vars = c("const", "y"))),
    list("ttest_ind", list(vars = c("const", "y"), group = "g")),
    list("ttest_paired", list(vars1 = c("const", "y"), vars2 = c("const", "y"), sign = TRUE, wilcoxon = TRUE)),
    list("anova", list(dv = "y", between = "g", covariates = "y")),
    list("anova", list(dv = "y", between = "g", covariates = "const")),
    list("manova", list(dv = c("y", "a1"))),
    list("manova", list(dv = c("y", "a1"), between = "g", covariates = "a1")),
    list("correlation", list(vars = c("y", "const", "a1"), mardia = TRUE)),
    list("logreg", list(dv = "g", block1 = c("y", "const"))),
    list("logreg", list(dv = "ord", block1 = c("y", "y"))))
  for (k in casos) sin_error_de_R(suppressWarnings(run_analysis(k[[1]], ds, k[[2]])))
})

test_that("la escala de una covariable no cambia el ANCOVA ni la logística", {
  d <- datos_r()
  d$grande <- d$a1 * 1e9; d$peq <- d$a1 * 1e-9
  ds <- preparados(d)
  F_de <- function(cv) valores(run_analysis("anova", ds, list(dv = "y", between = "g", covariates = cv)))$F
  expect_equal(F_de("grande"), F_de("a1"), tolerance = 1e-8)
  expect_equal(F_de("peq"), F_de("a1"), tolerance = 1e-8)
  X <- cbind(1, d$a1)
  expect_equal(xtx_inv(X), solve(crossprod(X)), tolerance = 1e-10)
  z <- lapply(c("a1", "grande"), function(v) logit_binary_fit(cbind(1, d[[v]]), d$g - 1))
  expect_equal(unname(z[[1]]$B[2] / sqrt(z[[1]]$V[2, 2])), unname(z[[2]]$B[2] / sqrt(z[[2]]$V[2, 2])), tolerance = 1e-6)
})

test_that("la homogeneidad de pendientes solo incluye interacciones con la covariable", {
  d <- transform(datos_r(), s = a1, g = factor(g), sexo = factor(sexo))  # "s" está contenida en "sexo"
  h <- anova_slopes(d, d, c("g", "sexo"), "s", as.matrix(d["y"]))
  expect_equal(sort(h$effect), sort(c("s \u00d7 g", "s \u00d7 sexo", "s \u00d7 g \u00d7 sexo")))
  contrasts(d$g) <- contrasts(d$sexo) <- "contr.sum"
  f <- stats::lm(y ~ s * g * sexo, d)
  expect_equal(h$F[h$effect == "s \u00d7 g \u00d7 sexo"], stats::anova(stats::update(f, . ~ . - s:g:sexo), f)$F[2])
})

test_that("Bowker omite los pares de casillas vacías", {
  tab <- rbind(c(33, 16, 0, 0), c(9, 26, 7, 0), c(1, 7, 23, 5), c(0, 0, 3, 20))
  i <- which(tab > 0, arr.ind = TRUE)
  d <- as.data.frame(i[rep(seq_len(nrow(i)), tab[tab > 0]), ])
  names(d) <- c("m1", "m2")
  v <- valores(run_analysis("mcnemar", preparados(d, ord = "", nom = c("m1", "m2")), list(vars = c("m1", "m2"))), 2)
  expect_equal(v$statistic, 7^2 / 25 + 1 + 0 + 4 / 8)
  expect_equal(v$parameter, 4)
  # Sin casillas vacías, como stats::mcnemar.test.
  set.seed(2)
  d <- data.frame(m1 = sample(1:3, 300, TRUE), m2 = sample(1:3, 300, TRUE))
  v <- valores(run_analysis("mcnemar", preparados(d, ord = "", nom = c("m1", "m2")), list(vars = c("m1", "m2"))), 2)
  b <- stats::mcnemar.test(table(d))
  expect_equal(v$statistic, unname(b$statistic))
  expect_equal(v$p.value, b$p.value)
})

test_that("el caso Heywood se avisa con claridad", {
  set.seed(1)
  f <- rnorm(80)
  d <- as.data.frame(sapply(1:7, function(j) f * .6 + rnorm(80)))
  r <- suppressWarnings(run_analysis("factor", preparados(d, ord = "", nom = ""), list(items = names(d), model = "efa", n_factors = 2, estimator = "ML")))
  expect_match(unlist(lapply(Filter(function(i) identical(i$type, "note"), r$items), `[[`, "text")), "Heywood", all = FALSE)
})

test_that("con enlace probit, las notas no hablan de logit ni de OR", {
  r <- run_analysis("logreg", preparados(datos_r()), list(dv = "ord", block1 = "y", link = "probit", or = TRUE))
  tx <- paste(unlist(lapply(r$items, function(i) c(i$text, i$note))), collapse = " ")
  expect_match(tx, "probit(*P*", fixed = TRUE)
  expect_false(grepl("logit|OR = exp|odds", tx))
})
