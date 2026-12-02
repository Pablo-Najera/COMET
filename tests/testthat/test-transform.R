# Calcular, transformar y filtrar

mini <- function() {
  ds <- comet_dataset(data.frame(a = c(1, 2, 3, 4, 99), b = c(2, NA, 4, 5, 1), g = c(1, 2, 1, 2, 1),
                                 t = c("x", "y", "", "x", "y"), stringsAsFactors = FALSE))
  set_variable_info(ds, "a", missing = "99")
}

test_that("las f\u00f3rmulas solo aceptan variables y funciones permitidas", {
  ds <- mini()
  expect_error(check_formula("system('ls')", names(ds$vars)), class = "comet_bad_formula")
  expect_error(check_formula("a + zz", names(ds$vars)), class = "comet_bad_formula")
  expect_error(check_formula("a +", names(ds$vars)), class = "comet_bad_formula")
  expect_error(check_formula("base::mean(a)", names(ds$vars)), class = "comet_bad_formula")
  expect_error(check_formula("a; b", names(ds$vars)), class = "comet_bad_formula")
  expect_error(check_formula("get('a')", names(ds$vars)), class = "comet_bad_formula")
  expect_equal(check_formula("row_mean(a, b, min = 2) * 2", names(ds$vars))$vars, c("a", "b"))
})

test_that("se calculan variables con perdidos y funciones por filas", {
  ds <- mini()
  ds <- compute_variable(ds, "s", "a + b")
  expect_equal(ds$data$s, c(3, NA, 7, 9, NA))   # 99 es perdido
  ds <- compute_variable(ds, "m", "row_mean(a, b, min = 1)")
  expect_equal(ds$data$m, c(1.5, 2, 3.5, 4.5, 1))
  ds <- compute_variable(ds, "m2", "row_mean(a, b, min = 2)")
  expect_equal(ds$data$m2, c(1.5, NA, 3.5, 4.5, NA))
  expect_equal(compute_variable(ds, "n", "row_n(a, b)")$data$n, c(2, 1, 2, 2, 1))
  expect_equal(compute_variable(ds, "rs", "row_sum(a, b)")$data$rs, c(3, 2, 7, 9, 1))
  zz <- compute_variable(ds, "zz", "z(b)")$data$zz
  bb <- c(2, NA, 4, 5, 1)
  expect_equal(zz, (bb - mean(bb, na.rm = TRUE)) / sd(bb, na.rm = TRUE))
  expect_equal(compute_variable(ds, "c1", "ifelse(g == 1, 'uno', 'dos')")$data$c1, c("uno", "dos", "uno", "dos", "uno"))
  expect_equal(compute_variable(ds, "c1", "ifelse(g == 1, 'uno', 'dos')")$vars$c1$measure, "nominal")
  # Texto vacío = perdido; división por cero = perdido.
  expect_equal(compute_variable(ds, "e", "is.na(t)")$data$e, c(0, 0, 1, 0, 0))
  expect_equal(compute_variable(ds, "d", "1 / (g - 1)")$data$d, c(NA, 1, NA, 1, NA))
  expect_equal(compute_variable(ds, "k", "5")$data$k, rep(5, 5))
  expect_error(compute_variable(ds, "a", "b + 1"), class = "comet_bad_name")
  expect_error(compute_variable(ds, "x", "c(1, 2)"), class = "comet_bad_formula")
})

test_that("las variables calculadas son vivas y no se editan", {
  ds <- mini()
  ds <- compute_variable(ds, "s", "a + b")
  ds <- compute_variable(ds, "s2", "s * 2")
  expect_error(set_cell(ds, 1, "s", "5"), class = "comet_derived_variable")
  ds <- update_derived(set_cell(ds, 1, "b", "10"))
  expect_equal(ds$data$s[1], 11)
  expect_equal(ds$data$s2[1], 22)
  # Redefinir y evitar ciclos.
  ds <- compute_variable(ds, "s", "a - b")
  expect_equal(ds$data$s2[1], -18)
  expect_error(compute_variable(ds, "s", "s2 + 1"), class = "comet_bad_formula")
  # Al renombrar una variable, la fórmula la sigue.
  ds <- rename_variable(ds, "a", "alfa")
  expect_match(ds$vars$s$derive$formula, "alfa")
  ds <- update_derived(ds)
  expect_equal(ds$data$s[1], -9)
  # Al eliminarla, la calculada queda sin valores y con el error.
  ds <- update_derived(remove_variables(ds, "b"))
  expect_true(all(is.na(ds$data$s)))
  expect_false(is.null(ds$vars$s$derive$error))
  # Valores fijos.
  ds <- freeze_variable(ds, "s2")
  expect_null(ds$vars$s2$derive)
})

test_that("recodificar: valores, rangos, perdidos y el resto", {
  ds <- comet_dataset(data.frame(edad = c(15, 17, 18, 30, 65, NA, -9)))
  ds <- set_variable_info(ds, "edad", missing = "-9")
  r <- recode_variable(ds, "edad", c("lo:17" = "1", "18:64" = "2", "65:hi" = "3", "missing" = "9"), name = "grupo")
  expect_equal(r$data$grupo, c(1, 1, 2, 2, 3, 9, 9))
  expect_false(is.null(r$vars$grupo$derive))
  r <- recode_variable(ds, "edad", c("17" = "0"), otherwise = "copy", name = "e2")
  expect_equal(r$data$e2, c(15, 0, 18, 30, 65, NA, NA))
  r <- recode_variable(ds, "edad", c("17" = "menor"), otherwise = "NA", name = "e3")
  expect_equal(r$data$e3, c(NA, "menor", NA, NA, NA, NA, NA))
  # En la misma variable (una vez): queda anotado para la sintaxis.
  r <- recode_variable(ds, "edad", c("lo:17" = "1", "18:hi" = "2"))
  expect_equal(r$data$edad, c(1, 1, 2, 2, 2, NA, NA))
  expect_null(r$vars$edad$derive)
  expect_match(transform_code(r), "recode_variable", all = FALSE)
  # Variables de texto.
  t <- comet_dataset(data.frame(s = c("H", "M", "M", "X"), stringsAsFactors = FALSE))
  expect_equal(recode_variable(t, "s", c(H = "0", M = "1"), otherwise = "NA", name = "s01")$data$s01, c(0, 1, 1, NA))
})

test_that("invertir \u00edtems con el rango de la escala", {
  ds <- example_dataset()
  r <- reverse_items(ds, c("ans1", "ans2"), min = 1, max = 5)
  expect_equal(r$data$ans1_inv, 6 - ds$data$ans1)
  expect_equal(r$vars$ans1_inv$derive$type, "reverse")
  expect_equal(match("ans1_inv", names(r$vars)), match("ans1", names(r$vars)) + 1)
  r2 <- reverse_items(ds, "ans1", min = 1, max = 5, replace = TRUE)
  expect_equal(r2$data$ans1, 6 - ds$data$ans1)
  expect_error(reverse_items(ds, "ans1", min = 5, max = 1), class = "comet_bad_formula")
  # Sin etiquetas, el rango observado.
  d <- comet_dataset(data.frame(x = c(2, 3, 4)))
  expect_equal(reverse_items(d, "x")$data$x_inv, c(4, 3, 2))
})

test_that("agrupar en intervalos por puntos de corte y por cuantiles", {
  ds <- comet_dataset(data.frame(x = c(1, 5, 10, 11, 20, 21, NA)))
  r <- cut_variable(ds, "x", "xg", breaks = c(10, 20))
  expect_equal(r$data$xg, c(1, 1, 1, 2, 2, 3, NA))
  expect_equal(r$vars$xg$measure, "ordinal")
  expect_equal(r$vars$xg$values$label, c("\u2264 10", "> 10 y \u2264 20", "> 20"))
  q <- cut_variable(ds, "x", "xq", groups = 2)
  med <- stats::quantile(ds$data$x, 0.5, type = 6, na.rm = TRUE)
  expect_equal(q$data$xq, ifelse(is.na(ds$data$x), NA, ifelse(ds$data$x <= med, 1, 2)))
})

test_that("el filtro limita los casos de los an\u00e1lisis", {
  ds <- example_dataset()
  expect_error(set_filter(ds, "ans1 + 1"), class = "comet_bad_formula")
  f <- set_filter(ds, "ans1 >= 3")
  keep <- !is.na(ds$data$ans1) & ds$data$ans1 >= 3
  expect_equal(filter_rows(f), keep)
  o <- default_options(get_analysis("descriptives")); o$vars <- "ans2"
  r <- run_analysis("descriptives", f, o)
  ref <- run_analysis("descriptives", comet_dataset(ds$data[keep, , drop = FALSE]), o)
  expect_equal(r$items[[1]]$type, "note")
  expect_match(r$items[[1]]$text, paste0(sum(keep), " de ", nrow(ds$data)))
  expect_equal(r$items[-1], ref$items)
  # Desactivado, no se aplica; NULL lo quita.
  off <- set_filter(ds, "ans1 >= 3", active = FALSE)
  expect_true(all(filter_rows(off)))
  expect_null(set_filter(f, NULL)$filter)
  # Al renombrar, la condición sigue a la variable.
  expect_match(rename_variable(f, "ans1", "a1")$filter$condition, "a1 >= 3")
})

test_that("con filtro, las variables guardadas tienen un valor por caso", {
  ds <- set_filter(example_dataset(), "ans1 >= 3")
  keep <- filter_rows(ds)
  o <- default_options(get_analysis("descriptives")); o$vars <- "ans2"
  a <- get_analysis("descriptives")
  out <- run_analysis("descriptives", ds, o)
  expect_true(is.null(out$save) || all(vapply(out$save, function(s) length(s$values) == nrow(ds$data), TRUE)))
})

test_that("la sintaxis reproduce las transformaciones", {
  ds <- example_dataset()
  ds <- compute_variable(ds, "ansiedad", "row_mean(ans1, ans2, ans3, ans4, ans5, ans6, min = 4)")
  ds <- reverse_items(ds, "apo1", min = 1, max = 5)
  ds <- cut_variable(ds, "ansiedad", "ans_g", groups = 3)
  ds <- recode_variable(ds, "pro1", c("1:2" = "0", "3:5" = "1"), name = "pro1_b")
  ds <- set_filter(ds, "ansiedad > 2")
  code <- transform_code(ds)
  datos <- example_dataset()
  for (line in code) eval(parse(text = line))
  for (v in c("ansiedad", "apo1_inv", "ans_g", "pro1_b")) expect_equal(datos$data[[v]], ds$data[[v]], info = v)
  expect_equal(filter_rows(datos), filter_rows(ds))
})

test_that("varias variables de origen con un sufijo común", {
  ds <- example_dataset()
  r <- recode_variable(ds, c("pro1", "pro2"), c("1:2" = "0", "3:hi" = "1"), suffix = "_r")
  expect_equal(r$data$pro1_r, ifelse(ds$data$pro1 <= 2, 0, 1))
  expect_equal(r$data$pro2_r, ifelse(ds$data$pro2 <= 2, 0, 1))
  expect_equal(match("pro2_r", names(r$vars)), match("pro2", names(r$vars)) + 1)
  # Los nombres que ya existen se avisan antes de crear nada.
  e <- tryCatch(recode_variable(r, c("pro1", "pro3"), c("1" = "0"), suffix = "_r"), error = function(e) e)
  expect_s3_class(e, "comet_bad_name")
  expect_equal(e$data$names, "pro1_r")
  expect_error(recode_variable(ds, c("pro1", "pro2"), c("1" = "0"), name = "x"), class = "comet_bad_formula")
  # En las mismas variables.
  same <- recode_variable(ds, c("pro1", "pro2"), c("1:2" = "0", "3:hi" = "1"))
  expect_equal(same$data$pro2, ifelse(ds$data$pro2 <= 2, 0, 1))
  # Intervalos: cuantiles de cada variable por separado.
  g <- cut_variable(ds, c("ans1", "apo1"), groups = 2, suffix = "_g")
  for (v in c("ans1", "apo1")) {
    med <- stats::quantile(ds$data[[v]], 0.5, type = 6, na.rm = TRUE)
    expect_equal(g$data[[paste0(v, "_g")]], ifelse(is.na(ds$data[[v]]), NA, ifelse(ds$data[[v]] <= med, 1, 2)))
  }
  expect_error(reverse_items(r, "pro1", suffix = "_r"), class = "comet_bad_name")
})

test_that("filtro por filas: AND, OR y NOT de arriba abajo", {
  ds <- example_dataset()
  rows <- list(list(var = "ans1", op = ">=", value = "3"),
               list(conn = "and", var = "ans2", op = "<", value = "4"),
               list(conn = "or", var = "apo1", op = "in", value = "1, 5"),
               list(conn = "not", var = "pro1", op = "na"))
  cond <- filter_condition(ds, rows)
  expect_equal(cond, "((ans1 >= 3 & ans2 < 4) | apo1 %in% c(1, 5)) & !(is.na(pro1))")
  d <- ds$data
  ref <- ((d$ans1 >= 3 & d$ans2 < 4) | d$apo1 %in% c(1, 5)) & !is.na(d$pro1)
  expect_equal(filter_rows(set_filter(ds, rows = rows)), !is.na(ref) & ref)
  # OR seguido de AND: se agrupa lo anterior.
  expect_equal(filter_condition(ds, list(list(var = "ans1", op = "==", value = "1"),
                                         list(conn = "or", var = "ans1", op = "==", value = "2"),
                                         list(conn = "and", var = "ans2", op = "not_na"))),
               "(ans1 == 1 | ans1 == 2) & !is.na(ans2)")
  # Etiquetas de valores y textos.
  t <- comet_dataset(data.frame(sexo = c(1, 2, 1), nombre = c("Ana", "Luis", "O'Neil"), stringsAsFactors = FALSE))
  t <- set_variable_info(t, "sexo", values = data.frame(value = c("1", "2"), label = c("Mujer", "Hombre")))
  expect_equal(filter_condition(t, list(list(var = "sexo", op = "==", value = "mujer"))), "sexo == 1")
  expect_equal(filter_rows(set_filter(t, rows = list(list(var = "nombre", op = "==", value = "O'Neil")))), c(FALSE, FALSE, TRUE))
  expect_error(filter_condition(t, list(list(var = "sexo", op = "==", value = "otro"))), class = "comet_bad_formula")
  expect_error(filter_condition(t, list(list(var = "sexo", op = ">", value = ""))), class = "comet_bad_formula")
  # Se guardan las filas y siguen a la variable al renombrarla.
  f <- set_filter(ds, rows = rows[1:2])
  expect_length(f$filter$rows, 2)
  expect_equal(rename_variable(f, "ans1", "a1")$filter$rows[[1]]$var, "a1")
})
