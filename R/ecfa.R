# ECFA: del AFE al AFC ----------------------------------------------------------------------
#
# Se estima un AFE y se decide qué cargas son relevantes; el resto se fija en 0
# y se estima el AFC. Dos reglas:
#
# - Significación: la carga es relevante si su p es menor que alfa (nominal)
#   o que alfa / (J K) (Bonferroni). Cada ítem conserva siempre su carga
#   mayor.
# - R² (Nájera, Abad y Sorrel): con la matriz de estructura S = Lambda Phi, la
#   varianza del ítem j explicada por los factores del vector q m es
#   R²_jm = s_j(m) Phi_(m)^-1 s_j(m)'; PVAF_jm = R²_jm / h²_j. Para cada
#   número de factores se toma el vector q con mayor R² (candidato); son
#   apropiados los candidatos con PVAF >= phi, y se elige el más sencillo.
#   phi se fija o se elige por BIC entre los modelos que resultan de una
#   rejilla de valores.

# Vectores q candidatos de cada ítem: para cada número de factores, el de
# mayor R². Devuelve una lista por ítem con los factores y el PVAF de cada
# candidato.
ecfa_candidates <- function(L, Phi) {
  k <- ncol(L)
  S <- L %*% Phi
  h2 <- rowSums(S * L)
  subsets <- unlist(lapply(seq_len(k), function(s) utils::combn(k, s, simplify = FALSE)), recursive = FALSE)
  lapply(seq_len(nrow(L)), function(j) {
    r2 <- vapply(subsets, function(m) {
      sj <- S[j, m]
      as.numeric(sj %*% solve(Phi[m, m, drop = FALSE], sj))
    }, 0)
    size <- lengths(subsets)
    best <- vapply(seq_len(k), function(s) which(size == s)[which.max(r2[size == s])], 0L)
    pv <- r2[best] / h2[j]
    pv[!is.finite(pv)] <- 1
    list(factors = subsets[best], pvaf = pv)
  })
}

# Matriz q (ítems x factores, lógica) con la regla de R² y un phi.
ecfa_q_r2 <- function(cands, k, phi) {
  Q <- matrix(FALSE, length(cands), k)
  for (j in seq_along(cands)) {
    ok <- which(cands[[j]]$pvaf >= phi - 1e-12)
    m <- cands[[j]]$factors[[if (length(ok)) min(ok) else k]]
    Q[j, m] <- TRUE
  }
  Q
}

# Matriz q con la regla de significación.
ecfa_q_sig <- function(L, P, alpha, bonferroni = FALSE) {
  a <- if (bonferroni) alpha / length(L) else alpha
  Q <- !is.na(P) & P < a
  Q[cbind(seq_len(nrow(L)), max.col(abs(L), ties.method = "first"))] <- TRUE
  Q
}

# Sintaxis del AFC de una matriz q: en cada factor, primero los ítems que
# tienen en él su carga mayor (de mayor a menor), luego las cargas cruzadas.
ecfa_groups <- function(Q, L) {
  primary <- max.col(abs(L), ties.method = "first")
  lapply(seq_len(ncol(Q)), function(f) {
    ix <- which(Q[, f])
    ix[order(primary[ix] != f, -abs(L[ix, f]))]
  })
}

# AFEC con división de la muestra -----------------------------------------------------------
#
# En cada réplica, la muestra se divide al azar: el AFE (y la elección de las
# cargas relevantes, con la misma regla) se hace en una parte y el AFC, en la
# otra. Así, el ajuste del AFC no es optimista. Se repite al menos 100 veces
# (Pablo, 17-12) para ver la estabilidad de las cargas y de la estructura.
#
# Los factores de cada réplica se alinean con los de la muestra completa
# (permutación y signo que maximizan la suma de las congruencias de Tucker), y
# después se aplica la regla, de modo que la estructura queda en el orden de la
# muestra completa.

# Permutación y signos que alinean las columnas de L con las de Lref.
ecfa_align <- function(L, Lref) {
  k <- ncol(L)
  C <- crossprod(L, Lref) / sqrt(outer(colSums(L^2), colSums(Lref^2)))
  C[!is.finite(C)] <- 0
  perm_all <- function(v) if (length(v) <= 1) list(v) else
    do.call(c, lapply(seq_along(v), function(i) lapply(perm_all(v[-i]), function(p) c(v[i], p))))
  if (k <= 7) {
    perms <- perm_all(seq_len(k))
    sc <- vapply(perms, function(p) sum(abs(C[cbind(p, seq_len(k))])), 0)
    perm <- perms[[which.max(sc)]]
  } else {
    perm <- integer(k); A <- abs(C)
    for (s in seq_len(k)) {
      w <- which(A == max(A), arr.ind = TRUE)[1, ]
      perm[w[2]] <- w[1]; A[w[1], ] <- -1; A[, w[2]] <- -1
    }
  }
  sgn <- sign(C[cbind(perm, seq_len(k))]); sgn[sgn == 0] <- 1
  list(perm = perm, sign = sgn, congruence = abs(C[cbind(perm, seq_len(k))]))
}

# Réplicas. `efa_on(dat)` estima el AFE en unos datos y devuelve list(L, Phi,
# P) (cargas estandarizadas, correlaciones y p de las cargas) o NULL;
# `select_on(L, Phi, P, dat)` devuelve la matriz q elegida con la regla (puede
# estimar AFC en esos datos, para el BIC) o NULL; `cfa_on(Q, L, dat)` estima el
# AFC y devuelve list(L, fm) o NULL.
ecfa_split_run <- function(n, reps, prop, seed, Lref, Qref, efa_on, select_on, cfa_on, progress = NULL) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  nA <- max(2, round(prop * n))
  splits <- lapply(seq_len(reps), function(r) sample.int(n, nA))
  k <- ncol(Lref); p <- nrow(Lref)
  efa_L <- array(NA_real_, c(p, k, reps)); cfa_L <- array(NA_real_, c(p, k, reps))
  retained <- array(NA, c(p, k, reps)); same <- rep(NA, reps)
  fits <- matrix(NA_real_, reps, 6, dimnames = list(NULL, c("chisq", "df", "cfi", "tli", "rmsea", "srmr")))
  fail <- c(efa = 0L, rule = 0L, cfa = 0L)
  for (r in seq_len(reps)) {
    if (!is.null(progress)) progress(r, reps)
    A <- splits[[r]]
    e <- efa_on(A)
    if (is.null(e)) { fail["efa"] <- fail["efa"] + 1L; next }
    al <- ecfa_align(e$L, Lref)
    L <- sweep(e$L[, al$perm, drop = FALSE], 2, al$sign, "*")
    Phi <- e$Phi[al$perm, al$perm, drop = FALSE] * outer(al$sign, al$sign)
    P <- if (!is.null(e$P)) e$P[, al$perm, drop = FALSE] else NULL
    efa_L[, , r] <- L
    Q <- select_on(L, Phi, P, A)
    if (is.null(Q)) { fail["rule"] <- fail["rule"] + 1L; next }
    retained[, , r] <- Q
    same[r] <- identical(unname(Q), unname(Qref))
    cf <- cfa_on(Q, L, setdiff(seq_len(n), A))
    if (is.null(cf)) { fail["cfa"] <- fail["cfa"] + 1L; next }
    cfa_L[, , r] <- cf$L
    fm <- cf$fm
    get <- function(nm) { v <- fm[nm]; v <- v[!is.na(v)]; if (length(v)) unname(v[1]) else NA_real_ }
    fits[r, ] <- c(get(c("chisq.scaled", "chisq")), get(c("df.scaled", "df")), get(c("cfi.robust", "cfi.scaled", "cfi")),
                   get(c("tli.robust", "tli.scaled", "tli")), get(c("rmsea.robust", "rmsea.scaled", "rmsea")), get(c("srmr")))
  }
  list(reps = reps, nA = nA, nB = n - nA, efa_L = efa_L, cfa_L = cfa_L, retained = retained, same = same,
       fits = fits, fail = fail, ok = sum(!is.na(fits[, "df"])))
}

# Gráfico de las cargas en las réplicas: un panel con el AFE (en una parte de
# la muestra) y otro con el AFC (en la otra); cada carga, con las réplicas
# (puntos, opcional), su mediana y su intervalo del 95 %, y la estimación con
# la muestra completa (punto negro).
ecfa_split_plot <- function(sp, Lefa_full, Lcfa_full, items, factor_names, points, lang) {
  T <- function(es, en) if (lang == "es") es else en
  p <- length(items); k <- length(factor_names)
  primary <- max.col(abs(Lefa_full), ties.method = "first")
  ord <- order(primary, -abs(Lefa_full[cbind(seq_len(p), primary)]))
  step_lab <- c(T("AFE (primera parte)", "EFA (first part)"), T("AFC (segunda parte)", "CFA (second part)"))
  long <- function(arr, step) {
    reps <- dim(arr)[3]
    data.frame(item = rep(rep(items, k), reps), factor = rep(rep(factor_names, each = p), reps),
               value = as.vector(arr), step = step, stringsAsFactors = FALSE)
  }
  d <- rbind(long(sp$efa_L, step_lab[1]), long(sp$cfa_L, step_lab[2]))
  d <- d[!is.na(d$value), ]
  full <- rbind(data.frame(item = rep(items, k), factor = rep(factor_names, each = p), value = as.vector(Lefa_full), step = step_lab[1]),
                data.frame(item = rep(items, k), factor = rep(factor_names, each = p), value = as.vector(Lcfa_full), step = step_lab[2]))
  agg <- stats::aggregate(value ~ item + factor + step, d, function(v) c(med = stats::median(v), lo = stats::quantile(v, .025, names = FALSE),
                                                                        hi = stats::quantile(v, .975, names = FALSE)))
  agg <- cbind(agg[1:3], as.data.frame(agg$value))
  lv <- items[ord]
  for (nm in c("d", "full", "agg")) {
    x <- get(nm); x$item <- factor(x$item, levels = lv); x$factor <- factor(x$factor, levels = factor_names)
    x$step <- factor(x$step, levels = step_lab); assign(nm, x)
  }
  dodge <- ggplot2::position_dodge(width = .55)
  pl <- ggplot2::ggplot(d, ggplot2::aes(x = .data$item, y = .data$value, colour = .data$factor)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey75", linetype = "dashed", linewidth = .3)
  if (isTRUE(points))
    pl <- pl + ggplot2::geom_point(position = ggplot2::position_jitterdodge(jitter.width = .18, dodge.width = .55, seed = 1),
                                   size = .7, alpha = .35, stroke = 0)
  pl <- pl +
    ggplot2::geom_linerange(data = agg, ggplot2::aes(x = .data$item, ymin = .data$lo, ymax = .data$hi, colour = .data$factor),
                            inherit.aes = FALSE, position = dodge, linewidth = .7) +
    ggplot2::geom_point(data = agg, ggplot2::aes(x = .data$item, y = .data$med, colour = .data$factor),
                        inherit.aes = FALSE, position = dodge, size = 2.4, shape = 21, fill = "white", stroke = .9) +
    ggplot2::geom_point(data = full, ggplot2::aes(group = .data$factor), position = dodge, colour = "black", size = 1.6) +
    ggplot2::facet_wrap(~step, ncol = 1) +
    ggplot2::scale_y_continuous(labels = axis_labels(lang)) +
    ggplot2::labs(x = T("\u00cdtem", "Item"), y = T("Carga estandarizada", "Standardized loading"), colour = T("Factor", "Factor")) +
    theme_apa() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = if (p > 12) 45 else 0, hjust = if (p > 12) 1 else .5))
  result_plot(pl, title = T("AFEC con divisi\u00f3n de la muestra: cargas en las r\u00e9plicas", "ECFA with sample splitting: loadings across replications"),
              width = max(6, min(10, .45 * p + 2)), height = 6,
              note = T(paste0("Punto blanco y l\u00ednea: mediana e intervalo del 95 % de las ", sp$ok, " r\u00e9plicas",
                              if (isTRUE(points)) "; puntos peque\u00f1os: cada r\u00e9plica" else "",
                              ". Punto negro: estimaci\u00f3n con la muestra completa. En el AFC, 0 = carga fijada en 0."),
                       paste0("White dot and line: median and 95% interval of the ", sp$ok, " replications",
                              if (isTRUE(points)) "; small dots: each replication" else "",
                              ". Black dot: estimate with the whole sample. In the CFA, 0 = loading fixed at 0.")))
}
