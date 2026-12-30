# Cambios de la 0.2.8: decisiones estadísticas y ventanas de Datos

caso_validacion <- function(caso, o = list()) {
  dir <- test_path("validacion"); e <- new.env()
  source(file.path(dir, "casos.R"), local = e, encoding = "UTF-8")
  ds <- e$preparar(utils::read.csv(file.path(dir, "datos.csv")))
  k <- e$casos[[caso]]
  suppressWarnings(run_analysis(k$id, ds, utils::modifyList(k$o, o), settings = utils::modifyList(default_settings(), list(decimals = 10, p_decimals = 10))))
}
tabla <- function(r, pat) { t <- Filter(function(i) i$type == "table" && grepl(pat, i$title), r$items)[[1]]$data; v <- attr(t, "values"); if (is.null(v)) t else v }

test_that("Levene del ANCOVA, sobre los residuos (JASP 0.96.0) o sobre la VD", {
  lev <- function(...) { d <- tabla(caso_validacion("ancova", list(...)), "supuestos"); d[grepl("Levene", d$check), ] }
  expect_equal(lev()$stat, 0.66650860788544, tolerance = 1e-8); expect_equal(lev()$p, 0.6494661440816263, tolerance = 1e-8)
  expect_equal(lev(levene_on = "dv")$stat, 0.6177986238828204, tolerance = 1e-8)
  # Sin covariables da lo mismo.
  a <- tabla(caso_validacion("anova_dos"), "supuestos"); b <- tabla(caso_validacion("anova_dos", list(levene_on = "dv")), "supuestos")
  expect_equal(a, b)
})

test_that("VIF de la logística, ponderado (jamovi y car) o entre los predictores", {
  v <- tabla(caso_validacion("log_bin"), "Colinealidad")$vif
  expect_equal(v, c(1.004173747092322, 1.00520739205964, 1.008798737756087), tolerance = 1e-6)
  u <- tabla(caso_validacion("log_bin", list(vif_type = "unweighted")), "Colinealidad")$vif
  expect_false(isTRUE(all.equal(u, v, tolerance = 1e-6)))
  m <- caso_validacion("log_multi"); expect_match(paste(unlist(Filter(function(i) i$type == "table" && i$title == "Colinealidad", m$items)[[1]]$notes)), "no depende de la VD")
})

test_that("omega del AFC de un factor (JASP) y minres (jamovi)", {
  om <- function(...) { d <- tabla(caso_validacion("fiabilidad", list(...)), "escala"); d$omega }
  expect_equal(om(omega_method = "cfa"), 0.7331552424556367, tolerance = 1e-6)
  expect_equal(om(omega_method = "minres"), 0.73077185, tolerance = 1e-6)
  skip_if_not_installed("lavaan")
  X <- stats::na.omit(example_dataset()$data[paste0("ans", c(1:3, 5:6))])
  f <- lavaan::cfa(paste("F =~", paste(names(X), collapse = " + ")), X, std.lv = TRUE)
  p <- lavaan::parameterEstimates(f); l <- p$est[p$op == "=~"]; th <- p$est[p$op == "~~" & p$lhs != "F"]
  expect_equal(rel_omega(as.matrix(X)), sum(l)^2 / (sum(l)^2 + sum(th)), tolerance = 1e-5)
  # No depende de que los ítems tengan distinta escala... pero sí la suma: con
  # un ítem multiplicado por 10, omega cambia y minres no.
  Y <- as.matrix(X); Y[, 1] <- 10 * Y[, 1]
  expect_equal(rel_omega(Y, "minres"), rel_omega(as.matrix(X), "minres")); expect_false(isTRUE(all.equal(rel_omega(Y), rel_omega(as.matrix(X)))))
})

test_that("χ² del AFE con la corrección de Bartlett (jamovi, JASP y factanal)", {
  skip_if_not_installed("lavaan"); skip_if_not_installed("GPArotation")
  a <- tabla(caso_validacion("afe_ml"), "Ajuste")
  expect_equal(a$chisq, 13.257427830514157, tolerance = 1e-5); expect_equal(a$p, 0.3506107642688151, tolerance = 1e-5)
  expect_equal(a$cfi, 0.9948511500312227, tolerance = 1e-5)
  b <- tabla(caso_validacion("afe_ml", list(chisq_bartlett = FALSE)), "Ajuste")
  expect_equal(b$chisq, 13.8991687, tolerance = 1e-5); expect_equal(a$aic, b$aic)
  # Con ULS no se corrige.
  expect_equal(tabla(caso_validacion("afe_uls"), "Ajuste")$chisq, tabla(caso_validacion("afe_uls", list(chisq_bartlett = FALSE)), "Ajuste")$chisq)
  # IC del RMSEA: el de lavaan cuando no hay corrección que aplicar.
  X <- stats::na.omit(example_dataset()$data[paste0("ans", c(1:3, 5:6))]); n <- nrow(X)
  fm <- lavaan::fitMeasures(lavaan::cfa("F =~ ans1 + ans2 + ans3 + ans5 + ans6", X))
  z <- fm; z[["chisq"]] <- fm[["chisq"]] * n / (n - 1 - 15 / 6 - 2 / 3); z[["baseline.chisq"]] <- fm[["baseline.chisq"]] * n / (n - 1 - 15 / 6)
  z <- bartlett_fit(z, 5, 1)
  for (k in c("chisq", "pvalue", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "cfi", "tli", "nfi", "ifi", "rfi", "pnfi")) expect_equal(z[[k]], fm[[k]], tolerance = 1e-4, info = k)
})

test_that("índices robustos o escalados con ítems ordinales (JASP da los escalados)", {
  skip_if_not_installed("lavaan")
  s <- tabla(caso_validacion("afc_wlsmv", list(fit_version = "scaled")), "Ajuste"); expect_equal(s$tli, 1.019019907529757, tolerance = 1e-5)
  r <- tabla(caso_validacion("afc_wlsmv"), "Ajuste"); expect_false(isTRUE(all.equal(r$tli, s$tli, tolerance = 1e-4)))
  expect_equal(r$chisq, s$chisq)
})

test_that("reestructurar, combinar, segmentar y ponderar desde la aplicación", {
  shiny::testServer(comet:::app_server, {
    act <- function(a) session$setInputs(ribbon_action = list(action = a, nonce = stats::runif(1)))
    act("example"); n <- nrow(dataset()$data); k <- ncol(dataset()$data)
    # Segmentar y ponderar: se aplican a los análisis y salen en la barra de estado.
    act("split"); session$setInputs(sp_vars = "sexo", sp_layout = "compare", sp_active = TRUE)
    expect_match(output$sp_preview$html, "Mujer: ")
    session$setInputs(sp_ok = 1); expect_equal(dataset()$split$vars, "sexo"); expect_match(output$status_data$html, "Segmentado: sexo")
    act("weight"); session$setInputs(wt_var = "ansiedad_pre", wt_active = TRUE); expect_match(output$wt_preview$html, "decimales")
    session$setInputs(wt_ok = 1); expect_null(dataset()$weight)
    session$setInputs(wt_var = "ans1"); expect_match(output$wt_preview$html, "cuentan como"); session$setInputs(wt_ok = 2)
    expect_equal(dataset()$weight$var, "ans1"); expect_match(output$ribbon_data$html, 'is-on[^>]*data-action="weight"')
    act("weight"); session$setInputs(wt_remove = 1); act("split"); session$setInputs(sp_remove = 1)
    expect_null(dataset()$weight); expect_null(dataset()$split)
    # De ancho a largo.
    act("restructure"); id <- paste0("rs_cols_1"); nm <- "rs_name_1"
    session$setInputs(rs_kind = "long", rs_name_1 = "ansiedad", rs_cols_1 = c("ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"),
                      rs_index = "tiempo(pre, post, seg)", rs_id = "id", rs_drop = FALSE)
    expect_match(output$rs_preview$html, paste0("Resultado: ", 3 * n, " filas"))
    session$setInputs(rs_index = "tiempo(pre, post)"); expect_match(output$rs_preview$html, "3 columnas y 2 niveles")
    session$setInputs(rs_ok = 1); expect_equal(nrow(dataset()$data), n)
    session$setInputs(rs_index = "tiempo(pre, post, seg)", rs_ok = 2)
    expect_equal(nrow(dataset()$data), 3 * n); expect_true(all(c("ansiedad", "tiempo") %in% names(dataset()$vars)))
    # Y de vuelta, con Deshacer después.
    act("restructure"); session$setInputs(rs_kind = "wide", rs_ids = "id", rs_index_vars = "tiempo", rs_values = "ansiedad", rs_order = "variable", rs_ok = 3)
    expect_equal(nrow(dataset()$data), n); expect_equal(dataset()$data$ansiedad_post, example_dataset()$data$ansiedad_post)
    session$setInputs(cm_history = list(dir = "undo", nonce = 9)); expect_equal(nrow(dataset()$data), 3 * n)
    session$setInputs(cm_history = list(dir = "undo", nonce = 10)); expect_equal(nrow(dataset()$data), n)
    # Combinar: añadir variables y casos desde un archivo.
    ids <- dataset()$data$id
    f <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(id = rev(ids), extra = rev(seq_along(ids))), f, row.names = FALSE)
    act("merge"); session$setInputs(mg_file = list(name = "extra.csv", datapath = f))
    expect_match(output$mg_options$html, "extra: ")
    session$setInputs(mg_kind = "variables", mg_match = "id", mg_by = "id", mg_by_other = "id", mg_keep = "first", mg_repeated = "suffix")
    expect_match(output$mg_preview$html, paste0("emparejados: ", n, " de ", n))
    session$setInputs(mg_ok = 1); expect_equal(dataset()$data$extra, seq_along(ids)); expect_equal(ncol(dataset()$data), k + 1)
    act("merge"); session$setInputs(mg_file = list(name = "extra.csv", datapath = f))
    session$setInputs(mg_kind = "cases", mg_source = TRUE, mg_common = FALSE, mg_ok = 2)
    expect_equal(nrow(dataset()$data), 2 * n); expect_true("origen" %in% names(dataset()$vars))
  })
})
