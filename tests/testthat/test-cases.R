# Ponderar casos y segmentar archivo (0.2.8)

freq_data <- function() {
  d <- expand.grid(fuma = c("no", "si"), sexo = c("h", "m"), nota = 1:4)
  d$n <- c(5, 3, 8, 2, 0, 7, 4, 6, 3, 3, 9, 1, 2, 5, 4, 4)
  d$z <- d$nota * 2 + c(0, 1, 0, -1)
  comet_dataset(d)
}
full_data <- function() { x <- freq_data(); x$data <- x$data[rep(seq_len(nrow(x$data)), x$data$n), ]; rownames(x$data) <- NULL; x }
# Tablas de unos resultados, sin las notas de los casos usados.
tabs <- function(r) lapply(Filter(function(i) i$type == "table", r$items), function(i) list(title = i$title, data = i$data, notes = i$notes))
expect_no_errors <- function(r) expect_false(any(vapply(r$items, `[[`, "", "type") == "error"))

test_that("ponderar da lo mismo que la base completa en todos los análisis", {
  w <- set_weight(freq_data(), "n"); f <- full_data()
  runs <- list(
    descriptives = list(vars = c("nota", "z", "fuma"), shapiro = TRUE), ttest_ind = list(vars = "nota", group = "fuma"), ttest_one = list(vars = "nota"),
    ttest_paired = list(vars1 = "nota", vars2 = "z"), anova = list(dv = "nota", between = c("fuma", "sexo")), correlation = list(vars = c("nota", "z")),
    linreg = list(dv = "nota", block1 = c("fuma", "z")), logreg = list(dv = "fuma", block1 = c("nota", "sexo")), chisq_ind = list(rows = "fuma", cols = "sexo"),
    binomial = list(vars = "fuma"), chisq_gof = list(var = "sexo"))
  for (id in names(runs)) {
    a <- run_analysis(id, w, runs[[id]]); b <- run_analysis(id, f, runs[[id]])
    expect_no_errors(a)
    expect_gt(length(tabs(a)), 0)
    expect_equal(tabs(a), tabs(b), info = id)
    expect_match(a$items[[1]]$text, "66", info = id)
  }
})

test_that("χ² con recuentos: la tabla de siempre", {
  d <- comet_dataset(data.frame(trat = c("A", "A", "B", "B"), mejora = c("si", "no", "si", "no"), n = c(30, 10, 18, 22)))
  r <- run_analysis("chisq_ind", set_weight(d, "n"), list(rows = "trat", cols = "mejora"))
  x <- suppressWarnings(chisq.test(matrix(c(30, 18, 10, 22), 2), correct = FALSE))
  vals <- unlist(lapply(tabs(r), function(t) unlist(Filter(is.numeric, t$data))))
  expect_true(any(abs(vals - x$statistic) < 1e-8, na.rm = TRUE)); expect_true(any(abs(vals - x$p.value) < 1e-10, na.rm = TRUE))
})

test_that("pesos que no son de frecuencia", {
  d <- freq_data()
  key <- function(x) { d$data$n[1] <- x; tryCatch({ set_weight(d, "n"); "ninguno" }, comet_bad_cases = function(e) e$key) }
  expect_equal(key(1.5), "err_decimals"); expect_equal(key(-1), "err_negative"); expect_equal(key(1e9), "err_too_many"); expect_equal(key(NA), "ninguno")
  expect_error(set_weight(d, "sexo"), class = "comet_bad_cases")
  # Si los datos cambian después, el análisis lo dice en lugar de fallar.
  w <- set_weight(d, "n"); w$data$n[2] <- .5
  expect_equal(run_analysis("descriptives", w, list(vars = "nota"))$items[[1]]$type, "error")
  w <- set_weight(d, "n", active = FALSE)
  expect_equal(tabs(run_analysis("descriptives", w, list(vars = "nota"))), tabs(run_analysis("descriptives", d, list(vars = "nota"))))
})

test_that("número de caso y variables guardadas con filtro y ponderación", {
  ds <- example_dataset()
  ds$data$ansiedad_pre[50] <- 500
  o <- list(vars = "ansiedad_pre", extremes = TRUE, extremes_n = 2)
  ex <- function(r) Filter(function(t) "case" %in% names(t$data), tabs(r))[[1]]$data
  expect_equal(ex(run_analysis("descriptives", set_filter(ds, "edad > 0 & !is.na(edad)"), o))$case[1], 50)
  f <- set_filter(ds, "ansiedad_pre > 20")
  expect_equal(ex(run_analysis("descriptives", f, o))$case[1], 50)
  ds <- compute_variable(ds, "peso", "ifelse(sexo == 1, 2, 1)")
  w <- set_weight(ds, "peso")
  e <- ex(run_analysis("descriptives", w, o)); expect_equal(e$case[1], 50); expect_equal(anyDuplicated(e$case[1:2]), 0L)
  s <- run_analysis("linreg", w, list(dv = "ansiedad_post", block1 = "edad", save_resid = TRUE))$save[[1]]$values
  expect_length(s, nrow(ds$data))
  x <- ds$data; k <- !is.na(x$ansiedad_post) & !is.na(x$edad) & !is.na(x$peso)
  m <- lm(ansiedad_post ~ edad, x, weights = x$peso)
  expect_equal(s[k], unname(residuals(m)), tolerance = 1e-8)
})

test_that("segmentar da lo mismo que analizar cada grupo por separado", {
  ds <- example_dataset(); g <- levels(analysis_data(ds)$sexo)
  sp <- set_split(ds, "sexo")
  for (id in c("ttest_ind", "linreg", "correlation", "descriptives")) {
    o <- switch(id, ttest_ind = list(vars = "ansiedad_pre", group = "grupo"), linreg = list(dv = "ansiedad_post", block1 = "edad"),
                correlation = list(vars = c("ansiedad_pre", "ansiedad_post")), descriptives = list(vars = c("ansiedad_pre", "edad")))
    r <- run_analysis(id, sp, o); expect_no_errors(r)
    one <- lapply(1:2, function(i) run_analysis(id, set_filter(ds, paste("sexo ==", i)), o))
    expect_equal(lapply(tabs(r), `[[`, "data"), unlist(lapply(one, function(x) lapply(tabs(x), `[[`, "data")), recursive = FALSE), info = id)
    heads <- vapply(Filter(function(i) i$type == "heading", r$items), function(i) paste(i$text), "")
    expect_true(all(paste0("sexo: ", g) %in% heads))
    # Un solo recuadro de paquetes, al final.
    ty <- vapply(r$items, `[[`, "", "type"); expect_equal(sum(ty == "credits"), 1); expect_equal(ty[length(ty)], "credits")
  }
})

test_that("segmentar por tablas, con varias variables, informe y guardado", {
  ds <- set_split(example_dataset(), "sexo", layout = "compare")
  r <- run_analysis("ttest_ind", ds, list(vars = "ansiedad_pre", group = "grupo", apa_report = TRUE))
  ti <- vapply(tabs(r), function(t) plain_text(localize(t$title)), "")
  expect_match(ti[1], "(Mujer)", fixed = TRUE); expect_equal(sub(" \\(Mujer\\)$", "", ti[1]), sub(" \\(Hombre\\)$", "", ti[2]))
  rep <- Filter(function(i) i$type == "report", r$items); expect_length(rep, 1)
  expect_match(paste(unlist(rep[[1]]$text), collapse = " "), "\\*\\*Mujer\\.\\*\\*.*\\*\\*Hombre\\.\\*\\*")
  ds <- set_split(example_dataset(), c("sexo", "grupo"))
  expect_length(split_groups(ds), 4)
  s <- run_analysis("descriptives", ds, list(vars = "edad", save_z = TRUE))$save
  if (length(s)) {
    d <- analysis_data(ds); z <- ave(d$edad, d$sexo, d$grupo, FUN = function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE))
    expect_equal(s[[1]]$values, z)
  }
  # Con filtro y ponderación a la vez.
  d <- set_split(set_weight(set_filter(freq_data(), "nota < 4"), "n"), "sexo")
  r <- run_analysis("descriptives", d, list(vars = "nota")); expect_no_errors(r)
  n <- unlist(lapply(tabs(r), function(t) t$data$n)); x <- freq_data()$data; x <- x[x$nota < 4, ]
  if (length(n)) expect_equal(unname(n), as.vector(tapply(x$n, x$sexo, sum)))
})

test_that("gráficos y modelos complejos con la segmentación", {
  ds <- set_split(example_dataset(), "grupo")
  r <- run_analysis("viz_hist", ds, list(vars = "edad")); expect_equal(sum(vapply(r$items, `[[`, "", "type") == "plot"), 2)
  r <- run_analysis("items", ds, list(items = paste0("ans", 1:6))); expect_no_errors(r)
  r <- run_analysis("factor", ds, list(items = paste0("ans", 1:6), n_factors = 1)); expect_no_errors(r)
  r <- run_analysis("ttest_ind", ds, list(vars = "edad", group = "grupo"))
  expect_match(r$items[[1]]$text, "siempre el mismo valor")
  expect_error(set_split(example_dataset(), "edad"), class = "comet_bad_cases")
})

test_that("renombrar, eliminar y sintaxis", {
  d <- set_split(set_weight(freq_data(), "n"), "sexo", layout = "compare")
  r <- rename_variable(rename_variable(d, "n", "frec"), "sexo", "s")
  expect_equal(r$weight$var, "frec"); expect_equal(r$split$vars, "s")
  code <- transform_code(d); expect_match(code[1], 'set_weight(datos, variable = "n")', fixed = TRUE); expect_match(code[2], "compare")
  x <- remove_variables(d, c("n", "sexo")); expect_null(x$weight); expect_null(x$split)
})
