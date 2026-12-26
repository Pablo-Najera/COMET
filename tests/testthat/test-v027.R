# Versión 0.2.7: valores por defecto, cero inicial según el formato y cita corta.
tab_named <- function(r, title) Filter(function(i) i$type == "table" && identical(localize(i$title), title), r$items)[[1]]
cells <- function(r, st = default_settings()) as.character(render_results(r, st))

test_that("tamaños del efecto y supuestos por defecto", {
  def <- function(id) default_options(get_analysis(id))
  for (id in c("ttest_one", "ttest_ind", "ttest_paired")) expect_true(def(id)$es_g && !def(id)$es_d, info = id)
  expect_true(def("anova")$es_omegap && !def("anova")$es_etap)
  expect_true(def("manova")$es_omegap && !def("manova")$es_etap)
  expect_true(def("chisq_ind")$v && def("chisq_ind")$or)
  expect_true(def("sem")$usrmr)
  expect_true(def("descriptives")$shapiro && def("manova")$normality && def("linreg")$dw)
})

test_that("ω² multivariado: casi sin sesgo cuando no hay efecto; η², sesgado", {
  set.seed(1); g <- gl(3, 10)
  es <- replicate(400, {
    s <- summary(manova(matrix(rnorm(120), ncol = 4) ~ g))$stats[1, ]
    unlist(manova_effect(s[[3]], s[[4]], s[[5]]))
  })
  expect_gt(mean(es["eta2p", ]), .10)
  expect_lt(mean(es["omega2p", ]), .05)
})

test_that("cero inicial: APA y Chicago lo quitan en lo acotado por 1; AMA solo en las probabilidades", {
  old <- options(comet.style = "apa"); on.exit(options(old))
  f <- function() c(format_number(.45, 2, "es", leading_zero = FALSE), format_p(.03, 3, "es"), format_number(.45, 2, "es"),
                    dec_text("\u0394CFI \u2265 \u2212.010"), dec_text("\u03b1 = .30", p = TRUE))
  expect_equal(f(), c(".45", ".030", "0.45", "\u0394CFI \u2265 \u2212.010", "\u03b1 = .30"))
  options(comet.style = "chicago"); expect_equal(f(), c(".45", ".030", "0.45", "\u0394CFI \u2265 \u2212.010", "\u03b1 = .30"))
  options(comet.style = "ama"); expect_equal(f(), c("0.45", ".030", "0.45", "\u0394CFI \u2265 \u22120.010", "\u03b1 = .30"))
  # Por filas: W de Shapiro-Wilk sin cero y F de Levene con cero, en la misma tabla.
  options(comet.style = "apa")
  cl <- res_col("stat", "Estad\u00edstico", nolead = c(TRUE, FALSE))
  expect_equal(format_res_col(cl, data.frame(stat = c(.98, .45)), default_settings()), c(".98", "0.45"))
  ci <- res_col("ci", "IC", "ci", nolead = c(TRUE, FALSE))
  expect_equal(format_res_col(ci, list(ci = list(c(.1, .2), c(.1, .2))), default_settings()), c("[.10, .20]", "[0.10, 0.20]"))
})

test_that("cita corta, con los autores de DESCRIPTION", {
  v <- as.character(utils::packageVersion("comet"))
  expect_equal(comet_citation(), paste0("N\u00e1jera, P. (2026). *COMET* (Version ", v, ") [Computer software]. https://github.com/Pablo-Najera/COMET"))
  old <- options(comet.style = "ama"); on.exit(options(old))
  expect_equal(package_reference("comet"), paste0("N\u00e1jera P. *COMET*. Version ", v, ". 2026. https://github.com/Pablo-Najera/COMET"))
  options(comet.style = "chicago")
  expect_equal(package_reference("comet"), paste0("N\u00e1jera, P. 2026. *COMET*. Version ", v, ". https://github.com/Pablo-Najera/COMET."))
  cit <- utils::citation("comet")
  expect_match(attr(unclass(cit)[[1]], "textVersion"), paste0("N\u00e1jera, P. (2026). COMET (Version ", v, ") [Computer software]."), fixed = TRUE)
  expect_equal(cit$author[[1]]$family, "N\u00e1jera")
})

test_that("manual de QUALIA: las capturas existen y son las mismas en los dos idiomas", {
  pics <- function(lang) unlist(lapply(manual_index(lang, "quali"), function(ch) {
    h <- manual_chapter_html(ch$id, lang, book = "quali")
    sub("^src=\"(.*)\"$", "\\1", regmatches(h, gregexpr("src=\"[^\"]+\"", h))[[1]])
  }))
  es <- pics("es"); en <- pics("en")
  expect_gt(length(es), 15)
  for (p in c(es, en)) expect_true(file.exists(system.file("manual", sub("^comet-manual/", "", p), package = "comet")), info = p)
  expect_setequal(basename(es), basename(en))
})
