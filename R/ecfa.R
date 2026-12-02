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
