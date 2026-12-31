# Modelos mixtos (0.2.9)

rec <- function(k, a, b = "", v = TRUE) list(k = k, a = a, b = b, v = v)
values_of <- function(r, start) {
  for (i in r$items) if (i$type == "table" && startsWith(localize(i$title, "es"), start)) return(attr(i$data, "values") %||% i$data)
  NULL
}
no_error <- function(r) expect_false("error" %in% vapply(r$items, `[[`, "", "type"),
  info = paste(unlist(lapply(r$items, function(i) if (i$type == "error") i$text)), collapse = " "))
all_text <- function(r) paste(unlist(lapply(r$items, function(i) c(localize(i$text %||% "", "es"), vapply(i$notes, localize, "", lang = "es")))), collapse = "\n")

# 12 colegios x 3 aulas (identificador repetido) x 6 alumnos x 5 ítems.
school <- function() {
  set.seed(5)
  e <- expand.grid(al = 1:6, aula = 1:3, col = 1:12, item = 1:5); n <- nrow(e)
  g <- function(...) interaction(..., drop = TRUE); u <- function(f, s) stats::rnorm(nlevels(f), 0, s)[f]
  e$x <- stats::rnorm(n); e$tam <- round(stats::rnorm(12, 20, 4))[e$col]; e$met <- c("A", "B", "C")[1 + (e$aula + e$col) %% 3]
  e$y <- 10 + .5 * e$x + (e$met == "B") + u(factor(e$col), 1) + u(g(e$col, e$aula), .7) + u(g(e$col, e$aula, e$al), .8) + u(factor(e$item), .6) + u(factor(e$col), .3) * e$x + stats::rnorm(n)
  e$al <- as.integer(g(e$col, e$aula, e$al)); e$col <- paste0("C", e$col); e$item <- paste0("i", e$item)
  e
}

test_that("detecta los niveles, los identificadores repetidos y las agrupaciones cruzadas", {
  e <- school()
  l <- mixed_layout(e, c("al", "col", "item"), c("x", "tam", "met"))
  expect_equal(l$chain, c("col", "al")); expect_equal(l$crossed, "item")
  expect_equal(l$vi$x$level, ""); expect_equal(l$vi$tam$level, "col"); expect_equal(l$vi$met$level, "al")
  expect_setequal(l$vi$x$slopes, c("al", "col", "item")); expect_equal(l$vi$tam$slopes, "item"); expect_setequal(l$vi$met$slopes, c("col", "item"))
  expect_equal(l$groups$item$ask, "al")
  # El aula 1 de cada colegio: cruzada hasta que se indica que está dentro.
  l <- mixed_layout(e, c("al", "aula", "col"), "met")
  expect_equal(l$groups$aula$ask, "col")
  l <- mixed_layout(e, c("al", "aula", "col"), "met", list(rec("in", "aula", v = "col")))
  expect_equal(l$chain, c("col", "aula", "al")); expect_equal(l$groups$aula$n, 36); expect_equal(l$vi$met$level, "aula"); expect_true(l$groups$aula$repeated)
  # El nivel de una VI se puede corregir, y un error en los datos se avisa.
  e2 <- e; e2$tam[1] <- 99
  l <- mixed_layout(e2, "al", "tam"); expect_equal(l$vi$tam$level, ""); expect_equal(l$vi$tam$near$group, "al")
  expect_equal(mixed_layout(e2, "al", "tam", list(rec("level", "tam", v = "al")))$vi$tam$level, "al")
})

test_that("limita los niveles y las agrupaciones cruzadas", {
  set.seed(1); n <- 400
  d <- data.frame(a = rep(1:2, each = 200), b = rep(1:4, each = 100), c = rep(1:8, each = 50), d = rep(1:16, each = 25), e = rep(1:80, each = 5))
  expect_length(mixed_layout(d, c("a", "b", "c", "d"), character(0))$chain, 4)
  expect_error(mixed_layout(d, names(d), character(0)), class = "comet_mixed_error")
  cr <- as.data.frame(lapply(1:5, function(i) sample(1:(5 + i), n, TRUE))); names(cr) <- letters[1:5]
  expect_length(mixed_layout(cr[1:4], letters[1:4], character(0))$crossed, 3)
  expect_error(mixed_layout(cr, letters[1:5], character(0)), class = "comet_mixed_error")
  expect_error(mixed_layout(data.frame(a = d$b, b = letters[d$b]), c("a", "b"), character(0)), class = "comet_mixed_error")
})

test_that("escribe las ecuaciones por niveles", {
  e <- school(); fam <- mixed_family(list(dv_type = "continuous"))
  des <- list(rec("slope", "col", "x"), rec("mod", "tam", "x"))
  l <- mixed_layout(e, "col", c("x", "tam"), des); q <- mixed_equations(l, mixed_spec(l, list(design = des)), fam, "y")
  expect_equal(q$levels[[1]]$text, "y = \u03b2~0~ + \u03b2~1~\u00b7x + *e*")
  expect_equal(q$levels[[2]]$text, c("\u03b2~0~ = \u03b3~00~ + \u03b3~01~\u00b7tam + *u*~0~", "\u03b2~1~ = \u03b3~10~ + \u03b3~11~\u00b7tam + *u*~1~"))
  l <- mixed_layout(e, c("al", "item"), "x"); expect_null(mixed_equations(l, mixed_spec(l, list()), fam, "y")$levels)
})

test_that("coincide con lme4, lmerTest y pbkrtest", {
  skip_if_not_installed("pbkrtest")
  s <- lme4::sleepstudy; s$Subject <- as.character(s$Subject)
  o <- list(dv = "Reaction", cluster = "Subject", covariates = "Days", design = list(rec("slope", "Subject", "Days")), ranova = TRUE)
  r <- run_analysis("mixed", s, o); no_error(r)
  m <- lmerTest::lmer(Reaction ~ Days + (Days | Subject), s); k <- summary(m)$coefficients
  b <- values_of(r, "Efectos fijos: coef")
  expect_equal(b$est, unname(k[, 1]), tolerance = 1e-5); expect_equal(b$se, unname(k[, 2]), tolerance = 1e-4); expect_equal(b$df, unname(k[, 3]), tolerance = 1e-4)
  expect_equal(values_of(r, "Efectos aleatorios")$sd, as.data.frame(lme4::VarCorr(m))$sdcor[c(1, 2, 4)], tolerance = 1e-3)
  f <- values_of(r, "Ajuste"); expect_equal(f$aic[2], stats::AIC(lme4::refitML(m)), tolerance = 1e-6)
  a <- lmerTest::ranova(m); p <- values_of(r, "Pruebas de los efectos")
  expect_equal(p$chi, a$LRT[2], tolerance = 1e-4)
  expect_equal(p$p, .5 * stats::pchisq(p$chi, 1, lower.tail = FALSE) + .5 * stats::pchisq(p$chi, 2, lower.tail = FALSE))
  r <- run_analysis("mixed", s, c(o, list(ddf = "kr"))); a <- stats::anova(m, ddf = "Kenward-Roger"); g <- values_of(r, "Efectos fijos: pruebas")
  expect_equal(g$stat, a[["F value"]], tolerance = 1e-4); expect_equal(g$df2, a$DenDF, tolerance = 1e-4)
  kr <- values_of(r, "Efectos fijos: coef"); ks <- summary(m, ddf = "Kenward-Roger")$coefficients
  expect_equal(kr$se, unname(ks[, 2]), tolerance = 1e-4); expect_equal(kr$df, unname(ks[, 3]), tolerance = 1e-4)
})

test_that("tres niveles y agrupaciones cruzadas, como lme4", {
  p <- lme4::Pastes; r <- run_analysis("mixed", p, list(dv = "strength", cluster = c("batch", "cask"), design = list(rec("in", "cask", v = "batch")))); no_error(r)
  v <- as.data.frame(lme4::VarCorr(lme4::lmer(strength ~ 1 + (1 | batch) + (1 | batch:cask), p)))
  n <- values_of(r, "Modelo nulo"); expect_equal(n$var, v$vcov[match(c("batch", "batch:cask", "Residual"), v$grp)], tolerance = 1e-3)
  expect_equal(n$icc[2], sum(n$var[1:2]) / sum(n$var))
  r <- run_analysis("mixed", lme4::Penicillin, list(dv = "diameter", cluster = c("plate", "sample"))); no_error(r)
  v <- as.data.frame(lme4::VarCorr(lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), lme4::Penicillin)))
  expect_equal(values_of(r, "Efectos aleatorios")$sd, v$sdcor, tolerance = 1e-3)
})

test_that("pruebas de tipo III, medias, comparaciones y pendientes simples, como lmerTest y emmeans", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("car")
  e <- school(); e$sx <- ifelse(e$al %% 2 == 0, "h", "m")
  r <- run_analysis("mixed", e, list(dv = "y", cluster = c("col", "al"), covariates = c("x", "tam"), factors = c("met", "sx"), interactions = c("met \u00d7 sx", "met \u00d7 x"),
    emm = TRUE, posthoc_terms = "met", ph_holm = TRUE, se_factors = c("met", "sx"), simple_slopes = TRUE, contrast_factors = "met", contrast_type = "helmert"))
  no_error(r)
  op <- options(contrasts = c("contr.sum", "contr.poly")); on.exit(options(op))
  m <- lmerTest::lmer(y ~ met * sx + x * met + tam + (1 | col) + (1 | al), e); a <- stats::anova(m)
  g <- values_of(r, "Efectos fijos: pruebas"); g <- g[match(c("met", "sx", "x", "tam", "met \u00d7 sx", "met \u00d7 x"), g$effect), ]
  expect_equal(g$stat, a[["F value"]], tolerance = 1e-4); expect_equal(g$df2, a$DenDF, tolerance = 1e-3)
  em <- suppressMessages(emmeans::emmeans(m, "met", lmer.df = "satterthwaite")); s <- as.data.frame(em); v <- values_of(r, "Medias marginales")
  expect_equal(v$m, s$emmean, tolerance = 1e-5); expect_equal(v$low, s$lower.CL, tolerance = 1e-4)
  s <- as.data.frame(emmeans::contrast(em, "pairwise", adjust = "tukey")); v <- values_of(r, "Comparaciones post hoc")
  expect_equal(v$est, s$estimate, tolerance = 1e-5); expect_equal(v$p_tukey, s$p.value, tolerance = 1e-3)
  s <- as.data.frame(emmeans::emtrends(m, "met", var = "x", lmer.df = "satterthwaite")); v <- values_of(r, "Pendientes simples")
  expect_equal(v$est, s$x.trend, tolerance = 1e-5); expect_equal(v$se, s$SE, tolerance = 1e-4)
  s <- as.data.frame(emmeans::contrast(suppressMessages(emmeans::emmeans(m, ~ met * sx, lmer.df = "satterthwaite")), interaction = "pairwise", adjust = "holm")); v <- values_of(r, "Comparaci\u00f3n entre efectos")
  expect_equal(v$est, s$estimate, tolerance = 1e-5); expect_equal(v$p, s$p.value, tolerance = 1e-3)
})

test_that("centrado en la media del grupo, con la media como predictor", {
  e <- school(); des <- list(rec("center", "x", "col", "group"), rec("means", "x"), rec("center", "tam", v = "grand"))
  r <- run_analysis("mixed", e, list(dv = "y", cluster = c("col", "al"), covariates = c("x", "tam"), design = des, save_center = TRUE)); no_error(r)
  e$xw <- e$x - stats::ave(e$x, e$col); e$xm <- stats::ave(e$x, e$col); e$xm <- e$xm - mean(e$xm); e$tc <- e$tam - mean(e$tam)
  m <- lme4::lmer(y ~ xw + tc + xm + (1 | col) + (1 | al), e); b <- values_of(r, "Efectos fijos: coef")
  expect_equal(b$est[match(c("Intersecci\u00f3n", "x", "tam", "x (media de col)"), b$term)], unname(lme4::fixef(m)), tolerance = 1e-4)
  expect_setequal(names(r$save), c("c_x", "c_tam", "m_x")); expect_equal(r$save$c_x$values, e$xw)
})

test_that("casos l\u00edmite: medias de grupo constantes, efectos simples sin interacci\u00f3n y optimizador que falla", {
  e <- school(); e$sx <- ifelse(e$al %% 2 == 0, "h", "m")
  # El dise\u00f1o es equilibrado: la media de tam es la misma en todos los \u00edtems.
  r <- run_analysis("mixed", e, list(dv = "y", cluster = c("al", "item"), covariates = "tam", design = list(rec("center", "tam", "item", "group"), rec("means", "tam")))); no_error(r)
  expect_equal(nrow(values_of(r, "Efectos fijos: coef")), 2)
  r <- run_analysis("mixed", e, list(dv = "y", cluster = "al", factors = c("met", "sx"), se_factors = c("met", "sx"), ddf = "kr")); no_error(r)
  expect_match(all_text(r), "no incluye la interacci\u00f3n met")
})

test_that("modelos generalizados con lme4", {
  cb <- lme4::cbpp; cb$herd <- as.character(cb$herd)
  r <- run_analysis("mixed", cb, list(dv = "incidence", dv_type = "trials", trials = "size", cluster = "herd", factors = "period", posthoc_terms = "period", test_type = "lrt")); no_error(r)
  m <- lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), cb, stats::binomial); b <- values_of(r, "Efectos fijos: coef")
  expect_equal(b$est, unname(lme4::fixef(m)), tolerance = 1e-3); expect_equal(b$ratio, exp(b$est))
  m0 <- lme4::glmer(cbind(incidence, size - incidence) ~ 1 + (1 | herd), cb, stats::binomial)
  expect_equal(values_of(r, "Efectos fijos: pruebas")$stat, as.numeric(2 * (stats::logLik(m) - stats::logLik(m0))), tolerance = 1e-3)
  e <- school(); e$b <- ifelse(e$y > 11, "s\u00ed", "no")
  r <- run_analysis("mixed", e, list(dv = "b", dv_type = "binary", cluster = "al", covariates = "x")); no_error(r)
  m <- lme4::glmer((y > 11) ~ x + (1 | al), e, stats::binomial); expect_equal(values_of(r, "Efectos fijos: coef")$est, unname(lme4::fixef(m)), tolerance = 1e-3)
  v <- as.numeric(lme4::VarCorr(lme4::glmer((y > 11) ~ 1 + (1 | al), e, stats::binomial))$al); expect_equal(values_of(r, "Modelo nulo")$icc[1], v / (v + pi^2 / 3), tolerance = 1e-3)
  b <- run_analysis("mixed", e, list(dv = "b", dv_type = "binary", dv_reference = "first", cluster = "al", covariates = "x"))
  expect_equal(values_of(b, "Efectos fijos: coef")$est, -values_of(r, "Efectos fijos: coef")$est, tolerance = 1e-3)
})

test_that("distribuciones con glmmTMB: par\u00e1metros conocidos y residuos uniformes", {
  set.seed(3); n <- 1500; g <- rep(1:50, 30); x <- stats::rnorm(n); eta <- .4 + .3 * x + stats::rnorm(50, 0, .5)[g]
  d <- data.frame(g = paste0("g", g), x = x, nb = stats::rnbinom(n, mu = exp(eta), size = 2), zi = stats::rpois(n, exp(eta)) * stats::rbinom(n, 1, .7),
                  ga = stats::rgamma(n, shape = 4, scale = exp(eta) / 4), be = pmin(.9999, pmax(.0001, stats::rbeta(n, 8 * stats::plogis(eta), 8 * (1 - stats::plogis(eta))))))
  u <- stats::runif(n); d$ob <- ifelse(u < stats::plogis(-2 - eta), 0, ifelse(u > stats::plogis(3 - eta), 1, d$be))
  cases <- list(nb = list(dv_type = "count", count_dist = "nbinom"), zi = list(dv_type = "count", zero_inflated = TRUE), ga = list(dv_type = "time"), be = list(dv_type = "proportion"), ob = list(dv_type = "proportion", ordbeta = TRUE))
  for (v in names(cases)) {
    r <- run_analysis("mixed", d, c(list(dv = v, cluster = "g", covariates = "x", save_pred = TRUE), cases[[v]])); no_error(r)
    b <- values_of(r, "Efectos fijos: coef")
    expect_true(all(b$low < c(.4, .3) & b$high > c(.4, .3)), info = v)
    s <- Filter(function(i) i$type == "table" && localize(i$title, "es") == "Comprobaci\u00f3n de supuestos", r$items)[[1]]$data
    expect_gt(s$p[1], .01, label = paste("p de", v))
    expect_equal(mean(r$save[[1]]$values), mean(d[[v]]), tolerance = .05, info = v)
  }
  expect_match(all_text(run_analysis("mixed", d, list(dv = "ob", dv_type = "proportion", cluster = "g"))), "Beta ordenada")
  # Poisson con m\u00e1s dispersi\u00f3n o m\u00e1s ceros de los que admite.
  expect_match(all_text(run_analysis("mixed", d, list(dv = "nb", dv_type = "count", cluster = "g", covariates = "x"))), "binomial negativa")
  expect_match(all_text(run_analysis("mixed", d, list(dv = "zi", dv_type = "count", cluster = "g", covariates = "x"))), "m\u00e1s ceros de los esperados")
})

test_that("lognormal: *AIC* en la escala original y razones de medias", {
  set.seed(4); d <- data.frame(g = rep(1:30, each = 8), x = stats::rnorm(240)); d$t <- exp(1 + .2 * d$x + stats::rnorm(30, 0, .3)[d$g] + stats::rnorm(240, 0, .4)); d$g <- paste0("s", d$g)
  r <- run_analysis("mixed", d, list(dv = "t", dv_type = "time", time_dist = "lognormal", cluster = "g", covariates = "x")); no_error(r)
  m <- lme4::lmer(log(t) ~ x + (1 | g), d, REML = FALSE)
  expect_equal(values_of(r, "Ajuste")$aic[2], stats::AIC(m) + 2 * sum(log(d$t)), tolerance = 1e-5)
})

test_that("comparaci\u00f3n por pasos: del nulo al elegido", {
  e <- school(); des <- list(rec("slope", "col", "x"), rec("mod", "tam", "x"))
  o <- list(dv = "y", cluster = c("col", "al"), covariates = c("x", "tam"), design = des, steps = TRUE)
  r <- run_analysis("mixed", e, o); s <- values_of(r, "Comparaci\u00f3n de modelos"); f <- values_of(r, "Ajuste")
  expect_equal(nrow(s), 5); expect_equal(s$aic[c(1, 5)], f$aic, tolerance = 1e-6); expect_equal(s$df[-1], c(1, 2, 1, 1))
  m <- function(fo) lme4::lmer(fo, e, REML = FALSE)
  a <- stats::anova(m(y ~ x + (x | col) + (1 | al)), m(y ~ x + tam + (x | col) + (1 | al)))
  expect_equal(s$chi[4], a$Chisq[2], tolerance = 1e-2)
})

test_that("ajuste singular: dice qu\u00e9 efecto lo causa y no lo quita; el R\u00b2 se calcula igual", {
  set.seed(9); d <- data.frame(g = paste0("g", rep(1:20, each = 10)), x = stats::rnorm(200)); d$y <- d$x + stats::rnorm(200); d$y <- d$y - stats::ave(d$y, d$g)
  r <- run_analysis("mixed", d, list(dv = "y", cluster = "g", covariates = "x")); no_error(r)
  expect_match(all_text(r), "Ajuste singular: la varianza de las intersecciones de g"); expect_true(is.finite(values_of(r, "Ajuste")$r2c[2]))
  expect_equal(nrow(values_of(r, "Efectos aleatorios")), 2)
})

test_that("mensajes claros cuando el modelo no se puede estimar", {
  e <- school(); msg <- function(...) all_text(run_analysis("mixed", e, list(...)))
  e$id <- seq_len(nrow(e)); expect_match(msg(dv = "y", cluster = "id"), "Reestructurar")
  expect_match(msg(dv = "y", cluster = "al", design = list(rec("int", "al", v = FALSE))), "no tiene efectos aleatorios")
  expect_match(msg(dv = "y", cluster = "al", covariates = "y"), "m\u00e1s de una caja")
  expect_match(msg(dv = "met", cluster = "al"), "Binaria"); expect_match(msg(dv = "y", dv_type = "count", cluster = "al"), "enteros no negativos")
  e$k <- 1; expect_match(msg(dv = "y", cluster = "k"), "un solo grupo")
  s <- lme4::sleepstudy[lme4::sleepstudy$Days < 2, ]; s$Subject <- as.character(s$Subject)
  expect_match(all_text(run_analysis("mixed", s, list(dv = "Reaction", cluster = "Subject", covariates = "Days", design = list(rec("slope", "Subject", "Days"))))), "tantos efectos aleatorios como observaciones")
})

test_that("perdidos por filas, opciones avanzadas, gr\u00e1ficos y variables guardadas, en los dos idiomas", {
  e <- school(); e$x[1:3] <- NA; e <- e[e$item %in% c("i1", "i2", "i3"), ]
  o <- list(dv = "y", cluster = c("col", "al"), covariates = c("x", "tam"), factors = "met", design = list(rec("slope", "col", "x"), rec("cor", "col", v = FALSE)), influence = TRUE, vc_ci = TRUE, boot = TRUE, n_boot = 100,
            plot_effect = TRUE, plot_x = "x", plot_lines = "met", plot_groups = TRUE, plot_data = TRUE, plot_ranef = TRUE, plot_resid = TRUE, plot_qq = TRUE, plot_qq_ranef = TRUE,
            save_pred = TRUE, save_fixed = TRUE, save_resid = TRUE, save_ranef = TRUE, apa_report = TRUE)
  r <- run_analysis("mixed", e, o); no_error(r)
  expect_match(all_text(r), "Se excluyen 3 casos"); expect_true(all(is.na(r$save$pred_y$values[1:3])))
  expect_equal(r$save$pred_y$values + r$save$res_y$values, ifelse(is.na(e$x), NA, e$y)); expect_true(all(c("u0_col", "u1_col", "u0_al") %in% names(r$save)))
  b <- values_of(r, "IC con bootstrap"); expect_true(all(b$low <= b$high)); expect_true(all(is.finite(values_of(r, "Efectos aleatorios")$low)))
  h <- gsub("data:image[^\"]*", "", as.character(render_results(r))); expect_false(grepl("NaN|\\bInf\\b", h))
  o$boot <- FALSE; r <- run_analysis("mixed", e, o, lang = "en"); no_error(r)
  expect_true("Model summary" %in% unlist(lapply(r$items, function(i) i$title)))
})

test_that("las tarjetas del panel y los registros de la opci\u00f3n", {
  ds <- comet_dataset(school()); v <- default_options("mixed")
  expect_match(as.character(mixed_cards_ui(ds, v, "es")), "Elige arriba")
  v <- utils::modifyList(v, list(dv = "y", cluster = c("col", "aula", "item"), covariates = c("x", "tam"), factors = "met"))
  h <- as.character(mixed_cards_ui(ds, v, "es")); expect_match(h, "Agrupaci\u00f3n cruzada"); expect_match(h, "Son los mismos")
  v$design <- list(rec("in", "aula", v = "col"), rec("mod", "tam", "x"))
  h <- as.character(mixed_cards_ui(ds, v, "en")); expect_match(h, "Level 3"); expect_match(h, "Make it random")
  # Lo de variables que ya no est\u00e1n se quita; el \u00faltimo registro es el que vale.
  a <- get_analysis("mixed"); js <- '[{"k":"slope","a":"col","b":"x","v":true},{"k":"slope","a":"col","b":"x","v":false},{"k":"slope","a":"otra","b":"x","v":true},{"k":"main","a":"nada","v":false},5]'
  z <- resolve_options(a, list(dv = "y", cluster = "col", covariates = "x", design = js), ds); expect_equal(z$design, list(rec("slope", "col", "x", FALSE)))
  expect_equal(mixed_suggest_type(ds, "met"), "continuous"); expect_equal(mixed_suggest_type(comet_dataset(data.frame(b = c("a", "b", "a"))), "b"), "binary")
})

test_that("con nombres para los resultados distintos, el modelo es el mismo", {
  ds <- comet_dataset(school()); o <- list(dv = "y", cluster = "col", covariates = c("x", "tam"), design = list(rec("slope", "col", "x"), rec("mod", "tam", "x"), rec("center", "tam", v = "grand")))
  a <- values_of(run_analysis("mixed", ds, o), "Efectos fijos: coef")
  ds$vars$x$display <- "Horas"; ds$vars$col$display <- "Colegio"; ds$vars$tam$display <- "Tama\u00f1o"
  r <- run_analysis("mixed", ds, o); no_error(r); expect_equal(values_of(r, "Efectos fijos: coef")$est, a$est)
})

test_that("el ANOVA de medidas repetidas remite a los modelos mixtos si pierde casos incompletos", {
  r <- run_analysis("anova", example_dataset(), list(dv = c("ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento")))
  expect_match(all_text(r), "Un modelo mixto")
})

# Modelos de las diapositivas de Pablo (jamovi 2.6, GAMLj 3.6.3, y JASP). Los
# datos no se publican: la prueba solo se ejecuta con su ruta en COMET_ML3.
test_that("coincide con jamovi y JASP en los modelos de referencia", {
  f <- Sys.getenv("COMET_ML3"); skip_if(!nzchar(f) || !file.exists(f), "sin los datos de referencia")
  d <- utils::read.csv(f, check.names = FALSE, encoding = "UTF-8", stringsAsFactors = TRUE); dv <- names(d)[17]
  run <- function(cov, ...) run_analysis("mixed", d, list(dv = dv, cluster = "centro", covariates = cov, design = list(...), ranova = TRUE))
  sl <- rec("slope", "centro", "cbasal"); nc <- rec("cor", "centro", v = FALSE); md <- rec("mod", "cedad_media", "cbasal")
  chk <- function(r, b, se, df, sd, chi, r2 = NULL) { no_error(r); k <- values_of(r, "Efectos fijos: coef")
    expect_equal(k$est, b, tolerance = 1e-3); expect_equal(k$se, se, tolerance = 1e-3); expect_equal(k$df, df, tolerance = 2e-3)
    expect_equal(values_of(r, "Efectos aleatorios")$sd, sd, tolerance = 1e-3); expect_equal(values_of(r, "Pruebas de los efectos")$chi, chi, tolerance = 5e-3)
    if (!is.null(r2)) { g <- values_of(r, "Ajuste"); expect_equal(c(utils::tail(g$r2m, 1), utils::tail(g$r2c, 1)), r2, tolerance = 2e-3) } }
  chk(run(character(0)), 9.1472, .9404, 10.2954, c(3.0150, 4.2428), 144, c(0, .336))
  chk(run("cbasal", sl, nc), c(9.1381, .3677), c(.7692, .1067), c(10.614, 10.0039), c(2.4462, .3329, 3.5551), c(144, 69.9))
  chk(run("cbasal", sl), c(9.1469, .3654), c(.7718, .1065), c(10.5947, 10.0196), c(2.4557, .3322, 3.5549), 70.5, c(.197, .567))
  chk(run(c("cbasal", "cedad_media"), sl, md), c(9.4196, .3617, -.2603, -.0052), c(.6039, .1093, .0936, .0169), c(9.2851, 8.9374, 9.6093, 9.3019), c(1.8441, .3378, 3.559), 68.1, c(.331, .596))
})
