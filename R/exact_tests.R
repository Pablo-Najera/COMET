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
# - Kruskal-Wallis, Friedman, Dunn y Durbin-Conover: exactos por enumeración
#   completa con muestras muy pequeñas; si no, Monte Carlo (etiquetas de grupo
#   permutadas; en Friedman y Durbin-Conover, rangos permutados dentro de cada
#   sujeto). p = (b + 1) / (B + 1) (Phipson y Smyth, 2010), con IC de
#   Clopper-Pearson (99 % por defecto).
# - Método elegible: automático (por defecto), exacto o Monte Carlo.
# - Aproximación asintótica (opcional): la de stats (normal con corrección
#   por continuidad; χ²; normal en Dunn; t en Durbin-Conover).
# - McNemar mid-p (Fagerland, Lydersen y Laake, 2013) y Fisher mid-p
#   (Lancaster, 1961).

# Límites del cálculo exacto: operaciones y memoria (en números reales). Con
# el método "exacto" elegido a mano se admite más coste (puede tardar).
exact_limits <- list(ops = 2e9, mem = 1.5e7, ops_forced = 2e11, mem_forced = 6e7,
                     enum = 1e5, enum_forced = 1e6)

# Control de las permutaciones a partir de las opciones del análisis.
perm_control <- function(options) {
  num <- function(x, d) if (is.null(x) || is.na(suppressWarnings(as.numeric(x)))) d else as.numeric(x)
  list(B = as.integer(num(options$perm_n, 10000)), seed = num(options$perm_seed, 1234),
       ci = num(options$mc_ci_level, 99) / 100,
       method = if (is.null(options$p_method)) "auto" else options$p_method,
       zero = if (is.null(options$zero_method)) "wilcoxon" else options$zero_method)
}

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

# ¿Se calcula exacto? method: auto, exact o montecarlo. feasible(forced) dice
# si el coste cabe en los límites normales (FALSE) o ampliados (TRUE).
use_exact <- function(pc, feasible) {
  switch(pc$method, montecarlo = FALSE, exact = feasible(TRUE), feasible(FALSE))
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

# p a partir de los estadísticos permutados: de Monte Carlo ((b + 1) / (B + 1),
# con IC de Clopper-Pearson) o exacto (enumeración completa: b / B).
p_from_perm <- function(perm, t, alternative, mu = NULL, exact = FALSE, ci = .99) {
  eps <- 1e-7 * max(1, abs(t))
  b <- switch(alternative,
    two.sided = sum(abs(perm - mu) >= abs(t - mu) - eps),
    greater = sum(perm >= t - eps),
    less = sum(perm <= t + eps))
  B <- length(perm)
  if (exact) return(list(p = b / B, ci = c(NA_real_, NA_real_)))
  list(p = (b + 1) / (B + 1), ci = as.numeric(stats::binom.test(b, B, conf.level = ci)$conf.int))
}

# p asintótico (normal con corrección por continuidad) de una suma de rangos.
normal_p <- function(t, mu, v, alternative) {
  z <- switch(alternative, two.sided = (abs(t - mu) - .5) / sqrt(v), greater = (t - mu - .5) / sqrt(v), less = (t - mu + .5) / sqrt(v))
  if (!is.finite(z)) return(NA_real_)
  switch(alternative, two.sided = min(1, 2 * stats::pnorm(-max(z, 0))), greater = stats::pnorm(-z), less = stats::pnorm(z))
}

# Wilcoxon de rangos con signo. d: diferencias respecto al valor de prueba.
# Devuelve el estadístico V (suma de los rangos positivos, como wilcox.test).
# Diferencias nulas: se eliminan (Wilcoxon, como R) o se ordenan con las demás
# y no cuentan después (Pratt, 1959).
signrank_test <- function(d, alternative = "two.sided", pc = perm_control(list())) {
  pratt <- identical(pc$zero, "pratt")
  r_all <- rank(abs(d))
  keep <- d != 0
  r <- if (pratt) r_all[keep] else rank(abs(d[keep]))
  d <- d[keep]
  n <- length(d)
  V <- sum(r[d > 0])
  mu <- sum(r) / 2
  p_asym <- if (!pratt) suppressWarnings(stats::wilcox.test(d, alternative = alternative, exact = FALSE, correct = TRUE))$p.value
            else normal_p(V, mu, sum(r^2) / 4, alternative)
  out <- list(stat = V, p_asym = p_asym, n = n)
  if (n == 0) return(c(out, list(p = 1, method = "exact", p_ci = c(NA, NA))))
  sc <- int_scores(r)
  total <- sum(as.numeric(sc$a))
  feasible <- function(forced) n * total <= (if (forced) exact_limits$ops_forced else exact_limits$ops) &&
    total <= (if (forced) exact_limits$mem_forced else exact_limits$mem)
  if (use_exact(pc, feasible)) {
    dist <- .Call(comet_signrank_dist, sc$a)
    v <- seq(0, total) * sc$scale
    c(out, list(p = p_from_dist(v, dist, V, alternative, mu = mu), method = "exact", p_ci = c(NA, NA)))
  } else {
    perm <- with_seed(pc$seed, .Call(comet_perm_signs, as.numeric(r), as.integer(pc$B)))
    mc <- p_from_perm(perm, V, alternative, mu = mu, ci = pc$ci)
    c(out, list(p = mc$p, method = "montecarlo", p_ci = mc$ci, fallback = pc$method == "exact"))
  }
}

# Mann-Whitney. Devuelve U del primer grupo (= W de wilcox.test).
ranksum_test <- function(x, y, alternative = "two.sided", pc = perm_control(list())) {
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
  S <- as.numeric(m) * max(a0)  # (con enteros se desborda con muestras grandes)
  feasible <- function(forced) as.numeric(N) * m * S <= (if (forced) exact_limits$ops_forced else exact_limits$ops) &&
    as.numeric(m + 1) * (S + 1) <= (if (forced) exact_limits$mem_forced else exact_limits$mem)
  if (use_exact(pc, feasible)) {
    dist <- .Call(comet_ranksum_dist, as.integer(a0), as.integer(m))
    v <- (seq(0, S) + m * min(sc$a)) * sc$scale
    c(out, list(p = p_from_dist(v, dist, t_obs, alt, mu = mu), method = "exact", p_ci = c(NA, NA)))
  } else {
    perm <- with_seed(pc$seed, .Call(comet_perm_ranksum, as.numeric(r), as.integer(m), as.integer(pc$B)))
    mc <- p_from_perm(perm, t_obs, alt, mu = mu, ci = pc$ci)
    c(out, list(p = mc$p, method = "montecarlo", p_ci = mc$ci, fallback = pc$method == "exact"))
  }
}

# Todas las asignaciones de N casos a grupos de tamaños n (una fila por
# asignación, con el grupo de cada caso). NULL si son más de `limit`.
enumerate_groups <- function(n, limit) {
  N <- sum(n); k <- length(n)
  count <- exp(lfactorial(N) - sum(lfactorial(n)))
  if (count > limit) return(NULL)
  L <- matrix(0L, 1, N)
  for (g in seq_len(k - 1)) {
    rows <- lapply(seq_len(nrow(L)), function(i) {
      free <- which(L[i, ] == 0L)
      cb <- utils::combn(length(free), n[g])
      M <- matrix(L[i, ], ncol(cb), N, byrow = TRUE)
      M[cbind(rep(seq_len(ncol(cb)), each = n[g]), free[c(cb)])] <- g
      M
    })
    L <- do.call(rbind, rows)
  }
  L[L == 0L] <- k
  L
}

# Kruskal-Wallis y Dunn: exactos (enumeración completa, con muestras muy
# pequeñas) o por Monte Carlo (mismas permutaciones para todo).
kruskal_perm <- function(y, g, pc = perm_control(list())) {
  g <- droplevels(as.factor(g))
  lv <- levels(g); k <- length(lv)
  r <- rank(y); n <- as.numeric(table(g))
  obs <- as.numeric(tapply(r, g, sum))
  feasible <- function(forced) exp(lfactorial(sum(n)) - sum(lfactorial(n))) <= (if (forced) exact_limits$enum_forced else exact_limits$enum)
  exact <- use_exact(pc, feasible)
  perm <- if (exact) {
    L <- enumerate_groups(n, exact_limits$enum_forced)
    vapply(seq_len(k), function(j) as.numeric((L == j) %*% r), numeric(nrow(L)))
  } else with_seed(pc$seed, .Call(comet_perm_groupsums, as.numeric(r), as.integer(g) - 1L, as.integer(k), as.integer(pc$B)))
  perm <- matrix(perm, ncol = k)
  stat <- function(S) as.numeric(S^2 %*% (1 / n))
  kw <- p_from_perm(stat(perm), stat(matrix(obs, 1)), "greater", exact = exact, ci = pc$ci)
  pw <- pairwise_matrix(lv)
  pairs <- lapply(seq_along(pw$i), function(q) {
    i <- pw$i[q]; j <- pw$j[q]
    p_from_perm(perm[, i] / n[i] - perm[, j] / n[j], obs[i] / n[i] - obs[j] / n[j], "two.sided", mu = 0, exact = exact, ci = pc$ci)
  })
  list(p = kw$p, p_ci = kw$ci, pair_p = vapply(pairs, `[[`, 0, "p"),
       pair_ci = t(vapply(pairs, `[[`, c(0, 0), "ci")), B = nrow(perm), method = if (exact) "exact" else "montecarlo",
       fallback = !exact && pc$method == "exact")
}

# Friedman y Durbin-Conover: exactos (todas las ordenaciones de cada fila, con
# muy pocos sujetos) o por Monte Carlo (rangos permutados en cada fila).
friedman_perm <- function(Y, pc = perm_control(list())) {
  Y <- as.matrix(Y)
  b <- nrow(Y); k <- ncol(Y)
  R <- t(apply(Y, 1, rank))
  obs <- colSums(R)
  A <- sum(R^2)
  feasible <- function(forced) b * log(factorial(k)) <= log(if (forced) exact_limits$enum_forced else exact_limits$enum)
  exact <- use_exact(pc, feasible)
  perm <- if (exact) {
    P <- perms_of(k)
    idx <- as.matrix(expand.grid(rep(list(seq_len(nrow(P))), b)))
    Reduce(`+`, lapply(seq_len(b), function(i) {
      C <- matrix(R[i, P], nrow(P))
      C[idx[, i], , drop = FALSE]
    }))
  } else with_seed(pc$seed, .Call(comet_perm_blocks, R, as.integer(pc$B)))
  fr <- p_from_perm(rowSums(perm^2), sum(obs^2), "greater", exact = exact, ci = pc$ci)
  se_of <- function(S2) sqrt(pmax(2 * (b * A - S2) / ((b - 1) * (k - 1)), 0))
  se_perm <- se_of(rowSums(perm^2)); se_obs <- se_of(sum(obs^2))
  pw <- pairwise_matrix(seq_len(k))
  pairs <- lapply(seq_along(pw$i), function(q) {
    i <- pw$i[q]; j <- pw$j[q]
    tp <- abs(perm[, i] - perm[, j]) / se_perm
    tp[!is.finite(tp)] <- Inf
    to <- abs(obs[i] - obs[j]) / se_obs
    if (!is.finite(to)) to <- if (obs[i] == obs[j]) 0 else Inf
    p_from_perm(tp, to, "greater", exact = exact, ci = pc$ci)
  })
  list(p = fr$p, p_ci = fr$ci, pair_p = vapply(pairs, `[[`, 0, "p"),
       pair_ci = t(vapply(pairs, `[[`, c(0, 0), "ci")), B = nrow(perm), method = if (exact) "exact" else "montecarlo",
       fallback = !exact && pc$method == "exact")
}

# Todas las permutaciones de 1..k (una por fila).
perms_of <- function(k) {
  if (k == 1) return(matrix(1L, 1, 1))
  P <- perms_of(k - 1)
  do.call(rbind, lapply(seq_len(k), function(i) cbind(i, matrix(setdiff(seq_len(k), i)[P], nrow(P)))))
}

# McNemar mid-p (b y c: pares discordantes).
mcnemar_midp <- function(b, c) {
  n <- b + c
  if (n == 0) return(1)
  k <- min(b, c)
  min(1, 2 * (stats::pbinom(k, n, 0.5) - 0.5 * stats::dbinom(k, n, 0.5)))
}

# Fisher mid-p bilateral (criterio de probabilidad, como fisher.test): suma de
# las probabilidades de las tablas con los mismos márgenes menos probables que
# la observada más la mitad de las igual de probables. 2 x 2: hipergeométrica;
# mayores: enumeración completa si es viable; si no, Monte Carlo (r2dtable).
fisher_midp <- function(tab, pc = perm_control(list())) {
  tab <- unclass(as.matrix(tab))
  rel <- 1 + 1e-7
  if (all(dim(tab) == 2)) {
    m <- sum(tab[, 1]); n <- sum(tab[, 2]); k <- sum(tab[1, ]); x <- tab[1, 1]
    lo <- max(0, k - n); hi <- min(k, m)
    d <- stats::dhyper(lo:hi, m, n, k)
    dx <- stats::dhyper(x, m, n, k)
    return(list(p = min(1, sum(d[d < dx / rel]) + 0.5 * sum(d[d <= dx * rel & d >= dx / rel])), method = "exact", p_ci = c(NA, NA)))
  }
  rs <- rowSums(tab); cs <- colSums(tab); N <- sum(tab)
  const <- sum(lfactorial(rs)) + sum(lfactorial(cs)) - lfactorial(N)
  lp_obs <- const - sum(lfactorial(tab))
  tol <- log(rel)
  limit <- if (pc$method == "exact") exact_limits$enum_forced else exact_limits$enum
  less <- 0; equal <- 0; count <- 0
  abort <- FALSE
  # Recorre las columnas (salvo la última, que queda determinada).
  walk <- function(j, rem, acc) {
    if (abort) return(invisible())
    if (j == length(cs)) {
      count <<- count + 1
      if (count > limit) { abort <<- TRUE; return(invisible()) }
      lp <- const - acc - sum(lfactorial(rem))
      if (lp < lp_obs - tol) less <<- less + exp(lp) else if (lp <= lp_obs + tol) equal <<- equal + exp(lp)
      return(invisible())
    }
    fill <- function(i, left, col, acc2) {
      if (abort) return(invisible())
      if (i == length(rem)) {
        if (left <= rem[i]) { col[i] <- left; walk(j + 1, rem - col, acc2 + lfactorial(left)) }
        return(invisible())
      }
      upper <- min(rem[i], left)
      lower <- max(0, left - sum(rem[(i + 1):length(rem)]))
      if (lower > upper) return(invisible())
      for (v in lower:upper) { col[i] <- v; fill(i + 1, left - v, col, acc2 + lfactorial(v)) }
    }
    fill(1, cs[j], numeric(length(rem)), acc)
  }
  if (pc$method != "montecarlo") walk(1, rs, 0)
  if (pc$method != "montecarlo" && !abort) return(list(p = min(1, less + 0.5 * equal), method = "exact", p_ci = c(NA, NA)))
  sims <- with_seed(pc$seed, stats::r2dtable(pc$B, rs, cs))
  lps <- vapply(sims, function(t) const - sum(lfactorial(t)), 0)
  b <- sum(lps < lp_obs - tol) + 0.5 * sum(abs(lps - lp_obs) <= tol)
  list(p = min(1, (b + 1) / (pc$B + 1)), method = "montecarlo",
       p_ci = as.numeric(stats::binom.test(round(b), pc$B, conf.level = pc$ci)$conf.int), fallback = pc$method == "exact")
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

permutation_options <- function(exact_choice = TRUE) c(
  if (exact_choice) list(opt_choice("p_method", list(es = "C\u00e1lculo del *p* de las pruebas de permutaci\u00f3n", en = "Permutation test *p* computation"),
    list(auto = list(es = "Autom\u00e1tico (exacto si es viable; si no, Monte Carlo)", en = "Automatic (exact if feasible; otherwise Monte Carlo)"),
         exact = list(es = "Exacto (puede tardar mucho)", en = "Exact (may take a long time)"),
         montecarlo = list(es = "Monte Carlo", en = "Monte Carlo")),
    help = list(es = paste("El exacto recorre todas las permutaciones (o su distribuci\u00f3n completa); con muestras grandes puede tardar",
                           "mucho o no ser viable, y entonces se usa Monte Carlo con un aviso. Monte Carlo estima ese mismo *p*",
                           "con permutaciones aleatorias."),
                en = paste("The exact computation goes through all permutations (or their full distribution); with large samples it may take",
                           "a long time or not be feasible, and Monte Carlo is then used with a warning. Monte Carlo estimates the same *p*",
                           "with random permutations.")))),
  list(
  opt_number("perm_n", list(es = "Permutaciones (Monte Carlo)", en = "Permutations (Monte Carlo)"), 10000,
             min = 1000, max = 1e6, step = 1000,
             help = list(es = "N\u00famero de permutaciones aleatorias para el *p* de Monte Carlo.",
                         en = "Number of random permutations for the Monte Carlo *p*.")),
  opt_number("perm_seed", list(es = "Semilla de las permutaciones", en = "Permutation seed"), 1234, min = 1, max = 1e9, step = 1),
  opt_number("mc_ci_level", list(es = "Nivel del IC del *p* de Monte Carlo (%)", en = "Confidence level of the Monte Carlo *p* CI (%)"), 99,
             min = 50, max = 99.9, step = 0.5,
             help = list(es = paste("El IC del *p* de Monte Carlo no es un IC de un efecto: indica la precisi\u00f3n de la simulaci\u00f3n",
                                    "(cu\u00e1nto podr\u00eda variar el *p* con otras permutaciones)."),
                         en = paste("The CI of the Monte Carlo *p* is not a CI of an effect: it shows the precision of the simulation",
                                    "(how much the *p* could vary with other permutations).")))))

# Notas de los p de permutación, según los métodos usados.
exact_note <- function(T, pc, methods = character(0), asym = FALSE, asym_text = NULL, fallback = FALSE) {
  Bt <- format(pc$B, big.mark = T("\u00a0", ","), scientific = FALSE)
  lv <- format_number(pc$ci * 100, if ((pc$ci * 100) %% 1 == 0) 0 else 1, T("es", "en"))
  c(if ("exact" %in% methods) T("*p* exacto: distribuci\u00f3n de permutaci\u00f3n completa, condicional a los empates.",
                                "Exact *p*: full permutation distribution, conditional on ties."),
    if ("montecarlo" %in% methods) T(sprintf("*p* de Monte Carlo: %s permutaciones (semilla %s), (*b* + 1) / (*B* + 1), con su IC %s %%.", Bt, pc$seed, lv),
                                     sprintf("Monte Carlo *p*: %s permutations (seed %s), (*b* + 1) / (*B* + 1), with its %s%% CI.", Bt, pc$seed, lv)),
    if (fallback) T("El c\u00e1lculo exacto no era viable con este tama\u00f1o muestral; se ha usado Monte Carlo.",
                    "The exact computation was not feasible with this sample size; Monte Carlo was used."),
    if (asym) asym_text %||% T("*p* asint\u00f3tico: aproximaci\u00f3n normal con correcci\u00f3n por continuidad (o \u03c7\u00b2).",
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
