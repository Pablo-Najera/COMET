# Reestructurar y combinar (0.2.8)

wide <- function() {
  set.seed(4)
  d <- data.frame(id = sprintf("s%02d", 1:12), sexo = rep(c("M", "H"), 6), pre = round(rnorm(12, 20, 4), 1), post = round(rnorm(12, 18, 4), 1),
                  seg = round(rnorm(12, 17, 4), 1), d_pre = sample(1:5, 12, TRUE), d_post = sample(1:5, 12, TRUE), d_seg = sample(1:5, 12, TRUE))
  d$post[3] <- NA
  comet_dataset(d, measures = c(id = "id"))
}
notes_of <- function(ds) vapply(restructure_notes(ds), `[[`, "", "key")

test_that("de ancho a largo coincide con stats::reshape", {
  ds <- wide()
  l <- to_long(ds, list(ans = c("pre", "post", "seg"), dep = c("d_pre", "d_post", "d_seg")), "tiempo(pre, post, seg)", id = "id")
  expect_equal(names(l$data), c("id", "sexo", "tiempo", "ans", "dep"))
  expect_equal(nrow(l$data), 36)
  r <- stats::reshape(ds$data, direction = "long", idvar = "id", v.names = c("ans", "dep"), timevar = "tiempo",
                      varying = list(c("pre", "post", "seg"), c("d_pre", "d_post", "d_seg")))
  r <- r[order(r$id, r$tiempo), ]
  expect_equal(l$data$ans, r$ans); expect_equal(l$data$dep, r$dep); expect_equal(l$data$id, r$id); expect_equal(l$data$tiempo, r$tiempo)
  expect_equal(l$vars$tiempo$measure, "ordinal")
  expect_equal(levels(analysis_data(l)$tiempo), c("pre", "post", "seg"))
  expect_equal(nrow(to_long(ds, list(ans = c("pre", "post", "seg")), "t(pre, post, seg)", id = "id", drop_empty = TRUE)$data), 35)
})

test_that("ida y vuelta: los datos quedan como estaban", {
  ds <- wide()
  l <- to_long(ds, list(ans = c("pre", "post", "seg")), "tiempo(pre, post, seg)", id = "id", keep = c("sexo", "d_pre"))
  w <- to_wide(l, "id", "tiempo", "ans")
  expect_equal(w$data$ans_pre, ds$data$pre); expect_equal(w$data$ans_post, ds$data$post); expect_equal(w$data$ans_seg, ds$data$seg)
  expect_equal(w$data$sexo, ds$data$sexo); expect_equal(w$data$d_pre, ds$data$d_pre)
  expect_match(w$vars$ans_post$label, "tiempo: post")
  # Sin importar el orden de las filas.
  l2 <- l; l2$data <- l$data[sample(nrow(l$data)), ]; rownames(l2$data) <- NULL
  w2 <- to_wide(l2, "id", "tiempo", "ans")
  expect_equal(w2$data[order(w2$data$id), names(w$data)], w$data, ignore_attr = TRUE)
  # La t relacionada sobre los datos de vuelta es la misma.
  a <- run_analysis("ttest_paired", ds, list(vars1 = "pre", vars2 = "post"))
  b <- run_analysis("ttest_paired", w, list(vars1 = "ans_pre", vars2 = "ans_post"))
  t_of <- function(r) { x <- Filter(function(i) i$type == "table" && any(c("stat", "t") %in% names(i$data)), r$items)[[1]]$data; unlist(x[intersect(c("stat", "t", "p"), names(x))]) }
  expect_equal(t_of(a), t_of(b))
})

test_that("dos factores, niveles numéricos e identificador nuevo", {
  d <- data.frame(a1 = 1:3, a2 = 4:6, b1 = 7:9, b2 = 10:12)
  l <- to_long(d <- comet_dataset(d), list(y = c("a1", "a2", "b1", "b2")), "tarea(A, B); mes(0, 6)")
  expect_equal(names(l$data), c("caso", "tarea", "mes", "y"))
  expect_equal(l$data$y[1:4], c(1, 4, 7, 10)); expect_equal(l$data$mes[1:4], c(0, 6, 0, 6))
  expect_equal(l$data$tarea[1:4], c(1, 1, 2, 2))
  w <- to_wide(l, "caso", c("tarea", "mes"), "y")
  expect_equal(names(w$data), c("caso", "y_A_0", "y_A_6", "y_B_0", "y_B_6")); expect_equal(w$data$y_B_0, 7:9)
  w <- to_wide(to_long(wide(), list(u = c("pre", "post"), v = c("d_pre", "d_post")), "t(1, 2)", id = "id", keep = "sexo"), "id", "t", c("u", "v"), group_by = "index")
  expect_equal(names(w$data)[3:6], c("u_1", "v_1", "u_2", "v_2"))
})

test_that("etiquetas y perdidos se conservan sin confundir códigos", {
  d <- comet_dataset(data.frame(x1 = c(1, 9, 2), x2 = c(9, 2, 1)))
  d <- set_variable_info(d, "x1", missing = "9", values = data.frame(value = c("1", "2"), label = c("No", "S\u00ed")))
  l <- to_long(d, list(x = c("x1", "x2")), "t(1, 2)")
  # El 9 es perdido en x1 y válido en x2: el de x1 pasa a vacío.
  expect_equal(l$data$x, c(1, 9, NA, 2, 2, 1)); expect_length(l$vars$x$missing, 0)
  expect_equal(l$vars$x$values$label, c("No", "S\u00ed"))
  d <- set_variable_info(d, "x2", missing = "9")
  l <- to_long(d, list(x = c("x1", "x2")), "t(1, 2)")
  expect_equal(l$data$x, c(1, 9, 9, 2, 2, 1)); expect_equal(l$vars$x$missing, "9")
})

test_that("errores y avisos al reestructurar", {
  ds <- wide()
  key <- function(expr) tryCatch({ expr; "ninguno" }, comet_bad_restructure = function(e) e$key)
  expect_equal(key(to_long(ds, list(a = c("pre", "post")), "t(1, 2, 3)", id = "id")), "err_index_count")
  expect_equal(key(to_long(ds, list(a = c("pre", "post"), b = "seg"), "t(1, 2)")), "err_unequal")
  expect_equal(key(to_long(ds, list(a = c("pre", "post"), b = c("post", "seg")), "t(1, 2)")), "err_repeated")
  expect_equal(key(to_long(ds, list(sexo = c("pre", "post")), "t(1, 2)", id = "id")), "err_names")
  expect_equal(key(to_long(ds, list(c("pre", "post")), "t(1, 2)")), "err_set_names")
  expect_equal(key(to_long(ds, list(a = c("pre", "post")), "t(1, 1)")), "err_levels")
  l <- to_long(ds, list(ans = c("pre", "post", "seg")), "tiempo(pre, post, seg)", id = "id")
  expect_equal(key(to_wide(l, "sexo", "tiempo", "ans")), "err_duplicates")
  l$data$otra <- seq_len(nrow(l$data)); l$vars$otra <- new_variable("otra")
  w <- to_wide(l, "id", "tiempo", "ans")
  expect_true("note_varying" %in% notes_of(w)); expect_false("otra" %in% names(w$data))
  l$data <- l$data[-2, ]
  w <- to_wide(l, "id", "tiempo", "ans")
  expect_true("note_holes" %in% notes_of(w)); expect_true(is.na(w$data$ans_post[1]))
  # Todos los textos existen en los dos idiomas.
  for (lg in c("es", "en")) for (n in restructure_notes(w)) expect_false(grepl("restructure\\.|\\{", restructure_text(n, lg)))
  e <- tryCatch(to_long(ds, list(a = c("pre", "post")), "t(1, 2, 3)"), error = identity)
  expect_match(restructure_text(e, "en"), "2 columns and 3 levels")
})

test_that("calculadas, filtro, ponderación y sintaxis al reestructurar", {
  ds <- compute_variable(wide(), "dif", "post - pre")
  ds <- set_filter(ds, "pre > 10")
  l <- to_long(ds, list(ans = c("pre", "post")), "t(pre, post)", id = "id")
  expect_null(l$vars$dif$derive); expect_null(l$filter); expect_true("note_filter" %in% notes_of(l))
  code <- transform_code(l)
  datos <- wide()
  for (x in sub("^datos <- ", "", code)) datos <- eval(parse(text = x))
  expect_equal(datos$data, l$data); expect_equal(lapply(datos$vars, `[[`, "values"), lapply(l$vars, `[[`, "values"))
})

test_that("añadir casos", {
  a <- comet_dataset(data.frame(id = 1:3, x = c(1, 2, 3), g = c("a", "b", "a")), "uno")
  b <- comet_dataset(data.frame(id = 4:5, x = c("7", "8"), z = c(1, 1)), "dos")
  m <- merge_cases(a, b, source = "origen")
  expect_equal(m$data$x, c(1, 2, 3, 7, 8)); expect_equal(m$data$z, c(NA, NA, NA, 1, 1)); expect_equal(m$data$g, c("a", "b", "a", NA, NA))
  expect_equal(as.character(analysis_data(m)$origen), c("uno", "uno", "uno", "dos", "dos"))
  expect_setequal(notes_of(m), c("note_only_a", "note_only_b", "note_measures"))
  expect_equal(names(merge_cases(a, b, only_common = TRUE)$data), c("id", "x"))
  b$data$x <- c("7", "ocho")
  m <- merge_cases(a, b); expect_equal(m$data$x, c("1", "2", "3", "7", "ocho")); expect_true("note_text" %in% notes_of(m))
  expect_equal(m$vars$x$measure, "nominal")
  expect_error(merge_cases(a, data.frame(q = 1)), class = "comet_bad_restructure")
})

test_that("añadir variables coincide con merge()", {
  a <- comet_dataset(data.frame(id = c(3, 1, 2, 5), x = c(30, 10, 20, 50)))
  b <- comet_dataset(data.frame(id = c("1", "2", "3", "4"), y = c("u", "v", "w", "q"), x = 1:4), measures = c(id = "id"))
  m <- merge_variables(a, b, by = "id")
  expect_equal(m$data$y, c("w", "u", "v", NA)); expect_equal(m$data$x_2, c(3, 1, 2, NA)); expect_equal(m$data$x, a$data$x)
  for (k in c("both", "all")) {
    m <- merge_variables(a, b, by = "id", keep = k, repeated = "skip")
    r <- merge(a$data, transform(b$data, id = as.numeric(id))[c("id", "y")], by = "id", all = k == "all")
    d <- m$data[order(m$data$id), ]
    expect_equal(d$id, r$id); expect_equal(d$y, r$y); expect_equal(d$x, r$x)
  }
  # Datos largos: cada fila del caso recibe los valores.
  l <- comet_dataset(data.frame(id = c(1, 1, 2), t = c(1, 2, 1)))
  expect_equal(merge_variables(l, b, by = "id")$data$y, c("u", "u", "v"))
  key <- function(expr) tryCatch({ expr; "ninguno" }, comet_bad_restructure = function(e) e$key)
  expect_equal(key(merge_variables(b, l, by = "id")), "err_other_repeated")
  expect_equal(key(merge_variables(a, data.frame(q = 1:3))), "err_rows")
  expect_equal(merge_variables(a, data.frame(q = 1:4))$data$q, 1:4)
  expect_equal(key(merge_variables(a, data.frame(cod = 91:92, q = 1:2), by = "id", by_other = "cod")), "err_no_match")
  # Los identificadores vacíos no emparejan entre sí.
  a$data$id[4] <- NA; b2 <- b; b2$data$id[4] <- NA
  expect_equal(merge_variables(a, b2, by = "id")$data$y, c("w", "u", "v", NA))
})

test_that("se proponen los grupos de columnas por su nombre", {
  g <- guess_sets(c("ans_pre", "ans_post", "dep_pre", "dep_post"))
  expect_equal(g$sets, list(ans = c("ans_pre", "ans_post"), dep = c("dep_pre", "dep_post"))); expect_equal(g$levels, c("pre", "post"))
  expect_equal(guess_sets(c("x1", "x2", "x3"))$levels, c("1", "2", "3"))
  expect_null(guess_sets(c("pre", "post"))); expect_null(guess_sets(c("a_1", "a_2", "b_1")))
})
