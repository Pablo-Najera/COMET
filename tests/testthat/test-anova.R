tab_of <- function(r, title) {
  Filter(function(it) it$type == "table" && identical(it$title, title), r$items)[[1]]$data
}
sim_rm <- function(seed = 3, n = 40) {
  set.seed(seed)
  d <- data.frame(id = 1:n, g = rep(c("A", "B"), each = n / 2))
  for (t in c("pre", "post")) for (k in c("x", "y", "z"))
    d[[paste0(t, "_", k)]] <- rnorm(n, 10 + (t == "post") * (d$g == "B") * 2 + (k == "z"), 2) + rnorm(n) * (k == "z")
  ds <- comet_dataset(d, "sim")
  set_measure(ds, "g", "nominal")
}
rm_cols <- c("pre_x", "pre_y", "pre_z", "post_x", "post_y", "post_z")

test_that("ANOVA entre-sujetos: SC de tipo I, II y III", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  d <- d[stats::complete.cases(d[c("ansiedad_post", "grupo", "sexo")]), ]
  r1 <- run_analysis("anova", ds, list(dv = "ansiedad_post", between = c("grupo", "sexo"), ss_type = "1"))
  ref <- anova(lm(ansiedad_post ~ grupo * sexo, d))
  expect_equal(tab_of(r1, "ANOVA")$ss, ref[["Sum Sq"]])
  expect_equal(tab_of(r1, "ANOVA")$p[1:3], ref[["Pr(>F)"]][1:3])
  r3 <- run_analysis("anova", ds, list(dv = "ansiedad_post", between = c("grupo", "sexo")))
  op <- options(contrasts = c("contr.sum", "contr.poly"))
  dr <- drop1(lm(ansiedad_post ~ grupo * sexo, d), ~ ., test = "F")
  options(op)
  expect_equal(tab_of(r3, "ANOVA")$ss[1:3], dr[["Sum of Sq"]][-1])
  r2 <- run_analysis("anova", ds, list(dv = "ansiedad_post", between = c("grupo", "sexo"), ss_type = "2"))
  ss_grupo <- deviance(lm(ansiedad_post ~ sexo, d)) - deviance(lm(ansiedad_post ~ grupo + sexo, d))
  expect_equal(tab_of(r2, "ANOVA")$ss[1], ss_grupo)
})

test_that("ANOVA: tama\u00f1os del efecto e IC coinciden con effectsize", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  d <- d[stats::complete.cases(d[c("ansiedad_post", "grupo", "sexo")]), ]
  r <- run_analysis("anova", ds, list(dv = "ansiedad_post", between = c("grupo", "sexo"), ss_type = "1", es_eta = TRUE,
                                      es_omega = TRUE, es_omegap = TRUE, es_ci = FALSE))
  et <- attr(tab_of(r, "ANOVA"), "values")
  fit <- aov(ansiedad_post ~ grupo * sexo, d)
  pick <- function(m) et[[c("\u03b7\u00b2" = "eta2", "\u03b7\u00b2~p~" = "eta2p", "\u03c9\u00b2" = "omega2", "\u03c9\u00b2~p~" = "omega2p")[[m]]]]
  expect_equal(pick("\u03b7\u00b2"), effectsize::eta_squared(fit, partial = FALSE, ci = NULL)$Eta2, tolerance = 1e-8)
  expect_equal(pick("\u03b7\u00b2~p~"), effectsize::eta_squared(fit, ci = NULL)$Eta2_partial, tolerance = 1e-8)
  expect_equal(pick("\u03c9\u00b2"), effectsize::omega_squared(fit, partial = FALSE, ci = NULL)$Omega2, tolerance = 1e-8)
  expect_equal(pick("\u03c9\u00b2~p~"), effectsize::omega_squared(fit, ci = NULL)$Omega2_partial, tolerance = 1e-8)
  # IC de F no centrada (con ambos límites positivos coincide con effectsize).
  # Los l\u00edmites dejan exactamente un 2,5 % a cada lado en la F no centrada
  # (effectsize los aproxima con un optimizador y se desv\u00eda unas cent\u00e9simas).
  ci <- es_ci(26.49 / (26.49 + 38), 1, 38, 0.95)
  ncp <- ci / (1 - ci) * 40
  expect_equal(pf(26.49, 1, 38, ncp), c(0.975, 0.025), tolerance = 1e-6)
  # Con el límite inferior en 0, el superior deja exactamente un 2,5 % en la F no centrada.
  up <- es_ci(4.0428 / (4.0428 + 28), 1, 28, 0.95)[2]
  expect_equal(pf(4.0428, 1, 28, up / (1 - up) * 30), 0.025, tolerance = 1e-6)
})

test_that("medidas repetidas (mixto, dos factores intra): F, esfericidad y tama\u00f1os del efecto", {
  ds <- sim_rm()
  d <- ds$data
  r <- run_analysis("anova", ds, list(dv = rm_cols, within = "tiempo(pre, post); tarea(x, y, z)", between = "g",
                                      sph_none = TRUE, sph_hf = TRUE, es_eta = TRUE, es_etag = TRUE, es_omega = TRUE, es_omegap = TRUE,
                                      es_ci = FALSE, ss_type = "1"))
  long <- data.frame(id = factor(rep(d$id, 6)), g = factor(rep(d$g, 6)),
                     tiempo = factor(rep(c("pre", "post"), each = 3 * 40), levels = c("pre", "post")),
                     tarea = factor(rep(rep(c("x", "y", "z"), each = 40), 2)), y = unlist(d[rm_cols]))
  fit <- aov(y ~ g * tiempo * tarea + Error(id / (tiempo * tarea)), long)
  sm <- summary(fit)
  wt <- tab_of(r, "Efectos intra-sujetos")
  Fw <- wt$F[wt$corr %in% c("\u2014", "Ninguna")]
  Fw <- Fw[!is.na(Fw)]
  ref <- c(sm[["Error: id:tiempo"]][[1]][c("tiempo", "g:tiempo"), "F value"],
           sm[["Error: id:tarea"]][[1]][c("tarea", "g:tarea"), "F value"],
           sm[["Error: id:tiempo:tarea"]][[1]][c("tiempo:tarea", "g:tiempo:tarea"), "F value"])
  expect_equal(Fw, unname(ref))
  expect_equal(tab_of(r, "Efectos entre-sujetos")$F[1], sm[["Error: id"]][[1]]["g", "F value"])
  # Esfericidad de tarea: como anova.mlm (test = "Spherical") y mauchly.test.
  Ym <- as.matrix(d[rm_cols])
  mlm <- lm(Ym ~ g, d)
  idata <- data.frame(tiempo = factor(rep(c("pre", "post"), each = 3)), tarea = factor(rep(c("x", "y", "z"), 2)))
  sp <- anova(mlm, M = ~ tiempo + tarea, X = ~ tiempo, idata = idata, test = "Spherical")
  mt <- mauchly.test(mlm, M = ~ tiempo + tarea, X = ~ tiempo, idata = idata)
  sup <- tab_of(r, "Comprobaci\u00f3n de supuestos")
  mrow <- which(sup$variable == "tarea")
  expect_equal(sup$stat[mrow], unname(mt$statistic))
  expect_equal(sup$p[mrow], mt$p.value, tolerance = 1e-3)
  tr <- which(wt$effect == "tarea")
  expect_equal(wt$p[tr + 1], sp[["G-G Pr"]][1])
  # Tamaños del efecto (aovlist) frente a effectsize.
  et <- attr(tab_of(r, "Efectos intra-sujetos"), "values")
  key <- c("\u03b7\u00b2" = "eta2", "\u03b7\u00b2~p~" = "eta2p", "\u03b7\u00b2~G~" = "eta2g", "\u03c9\u00b2" = "omega2", "\u03c9\u00b2~p~" = "omega2p")
  get <- function(eff, meas) et[[key[[meas]]]][et$effect == eff]
  e_p <- effectsize::eta_squared(fit, ci = NULL)
  e_g <- effectsize::eta_squared(fit, generalized = TRUE, ci = NULL)
  o_p <- effectsize::omega_squared(fit, ci = NULL)
  o_n <- effectsize::omega_squared(fit, partial = FALSE, ci = NULL)
  for (k in c("tiempo", "tarea")) {
    expect_equal(get(k, "\u03b7\u00b2~p~"), e_p$Eta2_partial[e_p$Parameter == k], tolerance = 1e-8)
    expect_equal(get(k, "\u03b7\u00b2~G~"), e_g$Eta2_generalized[e_g$Parameter == k], tolerance = 1e-8)
    expect_equal(get(k, "\u03c9\u00b2~p~"), o_p$Omega2_partial[o_p$Parameter == k], tolerance = 1e-8)
    expect_equal(get(k, "\u03c9\u00b2"), o_n$Omega2[o_n$Parameter == k], tolerance = 1e-8)
  }
  expect_equal(get("g", "\u03b7\u00b2~G~"), e_g$Eta2_generalized[e_g$Parameter == "g"], tolerance = 1e-8)
})

test_that("efectos simples: evaluaci\u00f3n y comparaci\u00f3n (como emmeans interaction pairwise)", {
  ds <- sim_rm()
  r <- run_analysis("anova", ds, list(dv = rm_cols, within = "tiempo(pre, post); tarea(x, y, z)", between = "g",
                                      se_factors = c("g", "tiempo"), se_adjust = "none"))
  wt <- tab_of(r, "Efectos intra-sujetos")
  ic <- tab_of(r, "Comparaci\u00f3n entre efectos simples")
  expect_equal(ic$t^2, wt$F[wt$effect == "g \u00d7 tiempo"])
  se <- tab_of(r, "Efectos simples (omnibus)")
  pw <- tab_of(r, "Efectos simples (por parejas)")
  expect_equal(se$F, pw$t^2)
  # Con tres factores, los tres aparecen como "Efecto de".
  r3 <- run_analysis("anova", ds, list(dv = rm_cols, within = "tiempo(pre, post); tarea(x, y, z)", between = "g",
                                       se_factors = c("g", "tiempo", "tarea")))
  om <- tab_of(r3, "Efectos simples (omnibus)")
  expect_equal(setdiff(unique(om$effect), ""), c("g", "tiempo", "tarea"))
  expect_equal(nrow(om), 6 + 6 + 4)
  # AB-CA equilibrado: la diferencia de diferencias es la de las medias de celda,
  # con ET = sqrt(MCE * 4 / n).
  set.seed(5)
  d <- data.frame(a = rep(c("a1", "a2"), each = 30), b = rep(rep(c("b1", "b2", "b3"), each = 10), 2))
  d$y <- rnorm(60, 10 + (d$a == "a2") * (d$b == "b3") * 3)
  ds2 <- set_measure(set_measure(comet_dataset(d, "x"), "a", "nominal"), "b", "nominal")
  r2 <- run_analysis("anova", ds2, list(dv = "y", between = c("a", "b"), se_factors = c("a", "b")))
  ic2 <- tab_of(r2, "Comparaci\u00f3n entre efectos simples")
  cm <- tapply(d$y, list(d$a, d$b), mean)
  mse <- deviance(lm(y ~ a * b, d)) / 54
  expect_equal(ic2$est, c((cm[1, 1] - cm[2, 1]) - (cm[1, 2] - cm[2, 2]), (cm[1, 1] - cm[2, 1]) - (cm[1, 3] - cm[2, 3]),
                          (cm[1, 2] - cm[2, 2]) - (cm[1, 3] - cm[2, 3])))
  expect_equal(ic2$se, rep(sqrt(mse * 4 / 10), 3))
})

test_that("post hoc: Tukey (Tukey-Kramer) como TukeyHSD; intra como t pareada", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  d <- d[!is.na(d$edad) & !is.na(d$satisfaccion), ]
  r <- run_analysis("anova", ds, list(dv = "edad", between = "satisfaccion", posthoc_terms = "satisfaccion",
                                      ph_bonferroni = TRUE))
  ph <- tab_of(r, "Comparaciones post hoc")
  tk <- TukeyHSD(aov(edad ~ satisfaccion, d))$satisfaccion
  expect_equal(abs(ph$est), abs(unname(tk[, "diff"])))
  expect_equal(ph$p_tukey, unname(tk[, "p adj"]), tolerance = 1e-6)
  desc <- tab_of(r, "Medias marginales estimadas y descriptivos")
  expect_equal(desc$emm, as.vector(tapply(d$edad, d$satisfaccion, mean)))
  mse <- deviance(lm(edad ~ satisfaccion, d)) / (nrow(d) - 3)
  expect_equal(desc$se, as.vector(sqrt(mse / table(d$satisfaccion))))
  # Un factor intra sin factores entre: la comparación es la t pareada.
  ds2 <- sim_rm()
  r2 <- run_analysis("anova", ds2, list(dv = c("pre_x", "pre_y", "pre_z"), posthoc_terms = "Medida", ph_none = TRUE))
  # A-MR sin factores entre-sujetos: sin "\u00d7" sobrante.
  expect_equal(tab_of(r2, "Efectos intra-sujetos")$effect[1], "Medida")
  ph2 <- tab_of(r2, "Comparaciones post hoc")
  tt <- t.test(ds2$data$pre_x, ds2$data$pre_z, paired = TRUE)
  expect_equal(ph2$t[2], unname(tt$statistic))
  expect_equal(ph2$p_none[2], tt$p.value)
})

test_that("pruebas alternativas: Welch, Kruskal-Wallis y Friedman", {
  ds <- example_dataset()
  d <- analysis_data(ds)
  d <- d[!is.na(d$edad) & !is.na(d$satisfaccion), ]
  r <- run_analysis("anova", ds, list(dv = "edad", between = "satisfaccion", welch = TRUE, kruskal = TRUE,
                                      brown_forsythe = TRUE))
  alt <- tab_of(r, "Pruebas alternativas")
  expect_equal(alt$p[1], oneway.test(edad ~ satisfaccion, d)$p.value)
  # Kruskal-Wallis: p de Monte Carlo (reproducible con la semilla) y, aparte, el asint\u00f3tico.
  expect_equal(alt$p_asym[3], kruskal.test(edad ~ satisfaccion, d)$p.value)
  expect_equal(alt$p[3], kruskal_perm(d$edad, d$satisfaccion, perm_control(list()))$p)
  expect_lt(abs(alt$p[3] - alt$p_asym[3]), 0.03)
  expect_true(alt$p_low[3] <= alt$p[3] && alt$p[3] <= alt$p_high[3] + 1e-4)
  expect_equal(alt$es[3], effectsize::rank_epsilon_squared(d$edad, d$satisfaccion, ci = NULL)$rank_epsilon_squared)
  ds2 <- sim_rm()
  r2 <- run_analysis("anova", ds2, list(dv = c("pre_x", "pre_y", "pre_z"), friedman = TRUE))
  alt2 <- tab_of(r2, "Pruebas alternativas")
  Y <- as.matrix(ds2$data[c("pre_x", "pre_y", "pre_z")])
  expect_equal(alt2$p_asym, friedman.test(Y)$p.value)
  expect_equal(alt2$p, friedman_perm(Y, perm_control(list()))$p)
  expect_equal(alt2$es, effectsize::kendalls_w(Y, ci = NULL)$Kendalls_W)
})

test_that("errores de dise\u00f1o y gr\u00e1ficos", {
  ds <- sim_rm()
  bad <- run_analysis("anova", ds, list(dv = rm_cols, within = "tiempo(pre, post)"))
  expect_equal(bad$items[[1]]$type, "error")
  bad2 <- run_analysis("anova", ds, list(dv = rm_cols, within = "tiempo pre post"))
  expect_equal(bad2$items[[1]]$type, "error")
  # Una sola VD con factor intra: error claro.
  bad3 <- run_analysis("anova", ds, list(dv = "pre_x", within = "tiempo(pre, post)"))
  expect_equal(bad3$items[[1]]$type, "error")
  expect_equal(bad2$items[[1]]$type, "error")
  r <- run_analysis("anova", ds, list(dv = rm_cols, within = "tiempo 2; tarea 3", between = "g", plot_means = TRUE,
                                      plot_x = "tiempo", plot_lines = "g", plot_panels = "tarea", plot_qq = TRUE,
                                      apa_report = TRUE), lang = "en")
  expect_equal(sum(vapply(r$items, function(it) it$type == "plot", TRUE)), 2)
  expect_equal(report_item(r)$type, "report")
  html <- as.character(render_results(r, modifyList(default_settings(), list(lang = "en"))))
  expect_match(html, "Within-subjects effects")
})
