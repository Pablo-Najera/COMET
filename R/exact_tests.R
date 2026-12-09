# Valores p exactos y de permutación de las pruebas de rangos.
#
# Fórmulas y referencias:
# - Wilcoxon de rangos con signo y Mann-Whitney: distribución exacta de
#   permutación condicional a los empates (rangos promedio), calculada en C
#   (src/exact.c; Streitberg y Röhmel, 1986), como coin::wilcoxsign_test y
#   coin::wilcox_test con distribution = "exact" (Hothorn et al., 2006). Si
#   el cálculo exacto es demasiado costoso, Monte Carlo con las mismas
#   permutaciones.
# - p bilateral: P(|T − E(T)| ≥ |t − E(T)|), como coin.
# - Kruskal-Wallis, Friedman, Dunn y Durbin-Conover: Monte Carlo (etiquetas
#   de grupo permutadas; en Friedman y Durbin-Conover, rangos permutados
#   dentro de cada sujeto). p = (b + 1) / (B + 1) (Phipson y Smyth, 2010),
#   con IC 99 % de Clopper-Pearson.
# - Aproximación asintótica (opcional): la de stats (normal con corrección
#   por continuidad; χ²; normal en Dunn; t en Durbin-Conover).
# - McNemar mid-p (Fagerland, Lydersen y Laake, 2013) y Fisher mid-p
#   (Lancaster, 1961).

# Límites del cálculo exacto: operaciones y memoria (en números reales).
exact_limits <- list(ops = 2e9, mem = 1.5e7)

# Ejecuta expr con una semilla fija y restaura el estado aleatorio.
with_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  expr
}

# Rangos promedio como enteros (x 2, divididos por su máximo común divisor).
int_scores <- function(r) {
  a <- as.integer(round(2 * r))
  gcd <- function(x, y) if (y == 0) x else gcd(y, x %% y)
  g <- Reduce(gcd, a[a > 0], 0L)
  if (g > 1) a <- a %/% g
  list(a = a, scale = if (g > 0) g / 2 else 0.5)
}

# p a partir de una distribución discreta (valores v con probabilidades d).
p_from_dist <- function(v, d, t, alternative, mu = sum(v * d)) {
  eps <- 1e-7 * max(1, abs(t))
  p <- switch(alternative,
    two.sided = sum(d[abs(v - mu) >= abs(t - mu) - eps]),
    greater = sum(d[v >= t - eps]),
    less = sum(d[v <= t + eps]))
  min(1, max(0, p))
}

# p de Monte Carlo a partir de los estadísticos permutados.
p_from_perm <- function(perm, t, alternative, mu = NULL) {
  eps <- 1e-7 * max(1, abs(t))
  b <- switch(alternative,
    two.sided = sum(abs(perm - mu) >= abs(t - mu) - eps),
    greater = sum(perm >= t - eps),
    less = sum(perm <= t + eps))
  B <- length(perm)
  list(p = (b + 1) / (B + 1), ci = as.numeric(stats::binom.test(b, B, conf.level = 0.99)$conf.int))
}

# Wilcoxon de rangos con signo. d: diferencias respecto al valor de prueba.
# Devuelve el estadístico V (suma de los rangos positivos, como wilcox.test).
signrank_test <- function(d, alternative = "two.sided", B = 10000, seed = 1234) {
  asym <- suppressWarnings(stats::wilcox.test(d, alternative = alternative, exact = FALSE, correct = TRUE))
  d <- d[d != 0]
  n <- length(d)
  r <- rank(abs(d))
  V <- sum(r[d > 0])
  out <- list(stat = V, p_asym = asym$p.value, n = n)
  if (n == 0) return(c(out, list(p = 1, method = "exact", p_ci = c(NA, NA))))
  sc <- int_scores(r)
  total <- sum(as.numeric(sc$a))
  if (n * total <= exact_limits$ops && total <= exact_limits$mem) {
    dist <- .Call(comet_signrank_dist, sc$a)
    v <- seq(0, total) * sc$scale
    c(out, list(p = p_from_dist(v, dist, V, alternative, mu = sum(r) / 2), method = "exact", p_ci = c(NA, NA)))
  } else {
    perm <- with_seed(seed, .Call(comet_perm_signs, as.numeric(r), as.integer(B)))
    mc <- p_from_perm(perm, V, alternative, mu = sum(r) / 2)
    c(out, list(p = mc$p, method = "montecarlo", p_ci = mc$ci))
  }
}

# Mann-Whitney. Devuelve U del primer grupo (= W de wilcox.test).
ranksum_test <- function(x, y, alternative = "two.sided", B = 10000, seed = 1234) {
  asym <- suppressWarnings(stats::wilcox.test(x, y, alternative = alternative, exact = FALSE, correct = TRUE))
  n1 <- length(x); n2 <- length(y); N <- n1 + n2
  r <- rank(c(x, y))
  rx <- r[seq_len(n1)]
  U <- sum(rx) - n1 * (n1 + 1) / 2
  out <- list(stat = U, p_asym = asym$p.value)
  # Se trabaja con la suma de rangos del grupo menor.
  small_x <- n1 <= n2
  m <- if (small_x) n1 else n2
  t_obs <- if (small_x) sum(rx) else sum(r) - sum(rx)
  alt <- if (small_x) alternative else c(two.sided = "two.sided", greater = "less", less = "greater")[[alternative]]
  mu <- m * mean(r)
  sc <- int_scores(r)
  a0 <- sc$a - min(sc$a)
  S <- m * max(a0)
  if (as.numeric(N) * m * S <= exact_limits$ops && as.numeric(m + 1) * (S + 1) <= exact_limits$mem) {
    dist <- .Call(comet_ranksum_dist, as.integer(a0), as.integer(m))
    v <- (seq(0, S) + m * min(sc$a)) * sc$scale
    c(out, list(p = p_from_dist(v, dist, t_obs, alt, mu = mu), method = "exact", p_ci = c(NA, NA)))
  } else {
    perm <- with_seed(seed, .Call(comet_perm_ranksum, as.numeric(r), as.integer(m), as.integer(B)))
    mc <- p_from_perm(perm, t_obs, alt, mu = mu)
    c(out, list(p = mc$p, method = "montecarlo", p_ci = mc$ci))
  }
}

# Kruskal-Wallis y Dunn por Monte Carlo (mismas permutaciones).
kruskal_perm <- function(y, g, B = 10000, seed = 1234) {
  g <- droplevels(as.factor(g))
  lv <- levels(g); k <- length(lv)
  r <- rank(y); n <- as.numeric(table(g))
  obs <- as.numeric(tapply(r, g, sum))
  perm <- with_seed(seed, .Call(comet_perm_groupsums, as.numeric(r), as.integer(g) - 1L, as.integer(k), as.integer(B)))
  stat <- function(S) as.numeric(S^2 %*% (1 / n))
  kw <- p_from_perm(stat(perm), stat(matrix(obs, 1)), "greater")
  pw <- pairwise_matrix(lv)
  pairs <- lapply(seq_along(pw$i), function(q) {
    i <- pw$i[q]; j <- pw$j[q]
    d_obs <- obs[i] / n[i] - obs[j] / n[j]
    p_from_perm(perm[, i] / n[i] - perm[, j] / n[j], d_obs, "two.sided", mu = 0)
  })
  list(p = kw$p, p_ci = kw$ci, pair_p = vapply(pairs, `[[`, 0, "p"),
       pair_ci = t(vapply(pairs, `[[`, c(0, 0), "ci")), B = B)
}

# Friedman y Durbin-Conover por Monte Carlo (rangos permutados en cada fila).
friedman_perm <- function(Y, B = 10000, seed = 1234) {
  Y <- as.matrix(Y)
  b <- nrow(Y); k <- ncol(Y)
  R <- t(apply(Y, 1, rank))
  obs <- colSums(R)
  A <- sum(R^2)
  perm <- with_seed(seed, .Call(comet_perm_blocks, R, as.integer(B)))
  fr <- p_from_perm(rowSums(perm^2), sum(obs^2), "greater")
  se_of <- function(S2) sqrt(pmax(2 * (b * A - S2) / ((b - 1) * (k - 1)), 0))
  se_perm <- se_of(rowSums(perm^2)); se_obs <- se_of(sum(obs^2))
  pw <- pairwise_matrix(seq_len(k))
  pairs <- lapply(seq_along(pw$i), function(q) {
    i <- pw$i[q]; j <- pw$j[q]
    tp <- abs(perm[, i] - perm[, j]) / se_perm
    tp[!is.finite(tp)] <- Inf
    to <- abs(obs[i] - obs[j]) / se_obs
    if (!is.finite(to)) to <- if (obs[i] == obs[j]) 0 else Inf
    p_from_perm(tp, to, "greater")
  })
  list(p = fr$p, p_ci = fr$ci, pair_p = vapply(pairs, `[[`, 0, "p"),
       pair_ci = t(vapply(pairs, `[[`, c(0, 0), "ci")), B = B)
}

# McNemar mid-p (b y c: pares discordantes).
mcnemar_midp <- function(b, c) {
  n <- b + c
  if (n == 0) return(1)
  k <- min(b, c)
  min(1, 2 * (stats::pbinom(k, n, 0.5) - 0.5 * stats::dbinom(k, n, 0.5)))
}

# Fisher mid-p bilateral en tablas 2 x 2 (criterio de probabilidad, como fisher.test).
fisher_midp <- function(tab) {
  if (!all(dim(tab) == 2)) return(NA_real_)
  m <- sum(tab[, 1]); n <- sum(tab[, 2]); k <- sum(tab[1, ]); x <- tab[1, 1]
  lo <- max(0, k - n); hi <- min(k, m)
  d <- stats::dhyper(lo:hi, m, n, k)
  dx <- stats::dhyper(x, m, n, k)
  rel <- 1 + 1e-7
  min(1, sum(d[d < dx / rel]) + 0.5 * sum(d[d <= dx * rel & d >= dx / rel]))
}

# Opciones comunes: columna del p asintótico y Monte Carlo.
asymptotic_option <- function(help = NULL) {
  opt_checkbox("p_asymptotic", list(es = "Mostrar tambi\u00e9n el *p* asint\u00f3tico (aproximaci\u00f3n normal)",
                                    en = "Also show the asymptotic *p* (normal approximation)"), FALSE,
               help = list(es = paste("Por defecto, el *p* de las pruebas no param\u00e9tricas es exacto (o de Monte Carlo).",
                                      "Esta opci\u00f3n a\u00f1ade una columna con el *p* de la aproximaci\u00f3n asint\u00f3tica",
                                      "(normal o \u03c7\u00b2), el que dan por defecto otros programas."),
                           en = paste("By default, non-parametric *p* values are exact (or Monte Carlo).",
                                      "This option adds a column with the asymptotic (normal or \u03c7\u00b2) *p*,",
                                      "the one other programs give by default.")))
}

permutation_options <- function() list(
  opt_number("perm_n", list(es = "Permutaciones (Monte Carlo)", en = "Permutations (Monte Carlo)"), 10000,
             min = 1000, max = 1e6, step = 1000,
             help = list(es = paste("N\u00famero de permutaciones aleatorias para el *p* de Monte Carlo",
                                    "(Kruskal-Wallis, Friedman, post hoc no param\u00e9tricos y, con muestras muy grandes, Wilcoxon y Mann-Whitney)."),
                         en = paste("Number of random permutations for the Monte Carlo *p*",
                                    "(Kruskal-Wallis, Friedman, non-parametric post hoc tests and, with very large samples, Wilcoxon and Mann-Whitney)."))),
  opt_number("perm_seed", list(es = "Semilla de las permutaciones", en = "Permutation seed"), 1234, min = 1, max = 1e9, step = 1))

# Nota de los p de permutación.
exact_note <- function(T, B, mc = FALSE, asym = FALSE, rank_tests = TRUE) {
  Bt <- format(B, big.mark = T("\u00a0", ","), scientific = FALSE)
  c(if (rank_tests) T("*p* exacto de las pruebas de rangos: distribuci\u00f3n de permutaci\u00f3n condicional a los empates.",
                      "Exact *p* of rank tests: permutation distribution conditional on ties."),
    if (mc) T(sprintf("*p* de Monte Carlo con %s permutaciones: (*b* + 1) / (*B* + 1), con su IC 99 %%.", Bt),
              sprintf("Monte Carlo *p* with %s permutations: (*b* + 1) / (*B* + 1), with its 99%% CI.", Bt)),
    if (asym) T("*p* asint\u00f3tico: aproximaci\u00f3n normal con correcci\u00f3n por continuidad (o \u03c7\u00b2).",
                "Asymptotic *p*: normal approximation with continuity correction (or \u03c7\u00b2)."))
}

# IC de Wilson de una proporción (sin corrección por continuidad).
wilson_ci <- function(x, n, z) {
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(centre - half, centre + half)
}

# IC de Newcombe (1998, método 10) de la diferencia de proporciones p1 − p2.
newcombe_ci <- function(x1, n1, x2, n2, z) {
  p1 <- x1 / n1; p2 <- x2 / n2
  w1 <- wilson_ci(x1, n1, z); w2 <- wilson_ci(x2, n2, z)
  d <- p1 - p2
  c(d - sqrt((p1 - w1[1])^2 + (w2[2] - p2)^2), d + sqrt((w1[2] - p1)^2 + (p2 - w2[1])^2))
}
