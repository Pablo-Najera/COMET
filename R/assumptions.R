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
  full_check <- tab$check
  # El supuesto y la variable solo se escriben cuando cambian.
  rep_check <- c(FALSE, tab$check[-1] == tab$check[-nrow(tab)])
  rep_var <- rep_check & c(FALSE, tab$variable[-1] == tab$variable[-nrow(tab)])
  tab$check[rep_check] <- ""
  tab$variable[rep_var] <- ""
  cols <- list(res_col("check", T("Supuesto (prueba)", "Assumption (test)"), "text"),
               res_col("variable", T("Variable", "Variable"), "text"))
  if (any(!is.na(tab$group))) cols <- c(cols, list(res_col("group", T("Grupo", "Group"), "text")))
  # *W* de Shapiro-Wilk y de Mauchly: no pueden pasar de 1.
  cols <- c(cols, list(res_col("stat", T("Estad\u00edstico", "Statistic"), nolead = grepl("*W*", full_check, fixed = TRUE)),
                       res_col("df", T("*gl*", "*df*"), "text"), res_col("p", "*p*", "p")))
  if (all(is.na(tab$df))) cols <- Filter(function(cl) cl$name != "df", cols)
  result_table(tab, cols, title = T("Comprobaci\u00f3n de supuestos", "Assumption checks"),
               notes = c(notes, T(
                 paste("En cada contraste, la hip\u00f3tesis nula es que el supuesto se cumple; un valor *p* peque\u00f1o indica que puede no cumplirse.",
                       "Son orientativos: la prueba que se informa no debe elegirse seg\u00fan su resultado, porque eso altera las tasas de error",
                       "(Zimmerman, 2004; Rochon et al., 2012); las alternativas robustas se pueden informar siempre."),
                 paste("For each test, the null hypothesis is that the assumption holds; a small *p* value indicates that it may be violated.",
                       "They are only a guide: the test that is reported should not be chosen from their result, because that distorts the error rates",
                       "(Zimmerman, 2004; Rochon et al., 2012); the robust alternatives can always be reported."))))
}

# Shapiro-Wilk protegido (necesita al menos 3 valores y varianza no nula).
shapiro_safe <- function(x) {
  if (length(x) >= 3 && stats::var(x) > 0) {
    out <- comet_shapiro(x)
    c(W = out$W, p = out$p)
  } else c(W = NA_real_, p = NA_real_)
}

# Prueba de Shapiro-Wilk con el algoritmo de Royston (1992, 1995; AS R94), el
# mismo que usa `stats::shapiro.test()`, pero sin su límite de 5000 casos: los
# coeficientes y la aproximación normal de W se calculan igual para cualquier
# n. La aproximación de Royston se comprobó hasta n = 5000; por encima, el valor
# p es una extrapolación (los análisis lo indican en una nota).
shapiro_state <- new.env(parent = emptyenv())
shapiro_state$large <- FALSE
comet_shapiro <- function(x) {
  x <- sort(x[!is.na(x)])
  n <- length(x)
  if (n < 3) stop("Shapiro-Wilk necesita al menos 3 valores")
  # run_analysis() añade una nota si algún contraste tuvo más de 5000 casos.
  if (n > 5000) shapiro_state$large <- TRUE
  poly <- function(cc, z) { r <- 0; for (k in rev(seq_along(cc))) r <- r * z + cc[k]; r }
  nn2 <- n %/% 2
  a <- numeric(nn2)
  if (n == 3) {
    a[1] <- sqrt(0.5)
  } else {
    m <- stats::qnorm((seq_len(nn2) - 0.375) / (n + 0.25))
    summ2 <- 2 * sum(m^2)
    ssumm2 <- sqrt(summ2)
    rsn <- 1 / sqrt(n)
    a1 <- poly(c(0, 0.221157, -0.147981, -2.07119, 4.434685, -2.706056), rsn) - m[1] / ssumm2
    if (n > 5) {
      i1 <- 3
      a2 <- -m[2] / ssumm2 + poly(c(0, 0.042981, -0.293762, -1.752461, 5.682633, -3.582633), rsn)
      fac <- sqrt((summ2 - 2 * m[1]^2 - 2 * m[2]^2) / (1 - 2 * a1^2 - 2 * a2^2))
      a[2] <- a2
    } else {
      i1 <- 2
      fac <- sqrt((summ2 - 2 * m[1]^2) / (1 - 2 * a1^2))
    }
    a[1] <- a1
    if (i1 <= nn2) a[i1:nn2] <- -m[i1:nn2] / fac
  }
  # W = (Σ a_i (x_(n+1-i) − x_(i)))² / Σ (x − media)²
  w1 <- sum(a * (x[n + 1 - seq_len(nn2)] - x[seq_len(nn2)]))
  ssq <- sum((x - mean(x))^2)
  if (ssq <= 0) stop("Shapiro-Wilk necesita varianza no nula")
  w <- min(1, w1^2 / ssq)
  if (n == 3) {
    pw <- 6 / pi * (asin(sqrt(w)) - asin(sqrt(0.75)))
    return(list(W = w, p = max(pw, 0), n = n))
  }
  w1 <- log(1 - w)
  xx <- log(n)
  if (n <= 11) {
    gamma <- poly(c(-2.273, 0.459), n)
    if (w1 >= gamma) return(list(W = w, p = 1e-99, n = n))
    y <- -log(gamma - w1)
    m <- poly(c(0.544, -0.39978, 0.025054, -6.714e-4), n)
    s <- exp(poly(c(1.3822, -0.77857, 0.062767, -0.0020322), n))
  } else {
    m <- poly(c(-1.5861, -0.31082, -0.083751, 0.0038915), xx)
    s <- exp(poly(c(-0.4803, -0.082676, 0.0030302), xx))
    y <- w1
  }
  list(W = w, p = stats::pnorm(y, m, s, lower.tail = FALSE), n = n)
}
