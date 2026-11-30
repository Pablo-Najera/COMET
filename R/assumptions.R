# Tabla común de supuestos ------------------------------------------------------------
#
# Todos los contrastes de supuestos de un análisis en una sola tabla. La
# primera columna indica el supuesto y la prueba.

# Una fila de la tabla. 'df' se pasa ya como texto ("1, 115") o NA.
assumption_row <- function(check, variable, stat, p, df = NA_character_, group = NA_character_) {
  data.frame(check = check, variable = variable, group = group, stat = stat, df = df, p = p,
             stringsAsFactors = FALSE)
}

assumption_table <- function(rows, lang, notes = NULL) {
  T <- function(es, en) if (lang == "es") es else en
  tab <- do.call(rbind, rows)
  # El supuesto y la variable solo se escriben cuando cambian.
  rep_check <- c(FALSE, tab$check[-1] == tab$check[-nrow(tab)])
  rep_var <- rep_check & c(FALSE, tab$variable[-1] == tab$variable[-nrow(tab)])
  tab$check[rep_check] <- ""
  tab$variable[rep_var] <- ""
  cols <- list(res_col("check", T("Supuesto (prueba)", "Assumption (test)"), "text"),
               res_col("variable", T("Variable", "Variable"), "text"))
  if (any(!is.na(tab$group))) cols <- c(cols, list(res_col("group", T("Grupo", "Group"), "text")))
  cols <- c(cols, list(res_col("stat", T("Estad\u00edstico", "Statistic")),
                       res_col("df", T("*gl*", "*df*"), "text"), res_col("p", "*p*", "p")))
  if (all(is.na(tab$df))) cols <- Filter(function(cl) cl$name != "df", cols)
  result_table(tab, cols, title = T("Comprobaci\u00f3n de supuestos", "Assumption checks"),
               notes = c(notes, T(
                 "En cada contraste, la hip\u00f3tesis nula es que el supuesto se cumple; un valor *p* peque\u00f1o indica que puede no cumplirse.",
                 "For each test, the null hypothesis is that the assumption holds; a small *p* value indicates that it may be violated.")))
}

# Shapiro-Wilk protegido (necesita entre 3 y 5000 valores y varianza no nula).
shapiro_safe <- function(x) {
  if (length(x) >= 3 && length(x) <= 5000 && stats::var(x) > 0) {
    out <- stats::shapiro.test(x)
    c(W = unname(out$statistic), p = out$p.value)
  } else c(W = NA_real_, p = NA_real_)
}
