/*
 * Distribuciones exactas y de permutacion para las pruebas de rangos.
 *
 * - comet_signrank_dist: distribucion exacta de la suma de las puntuaciones
 *   positivas (Wilcoxon de rangos con signo) con puntuaciones enteras
 *   cualesquiera (rangos promedio x 2 si hay empates); cada signo es + o -
 *   con probabilidad 1/2.
 * - comet_ranksum_dist: distribucion exacta de la suma de m puntuaciones
 *   enteras tomadas sin reposicion de N (Mann-Whitney, condicional a los
 *   empates; Streitberg y Rohmel, 1986).
 * - comet_perm_signs, comet_perm_ranksum: Monte Carlo de las dos anteriores.
 * - comet_perm_groupsums: sumas de rangos por grupo con las etiquetas de grupo
 *   permutadas (Kruskal-Wallis, Dunn).
 * - comet_perm_blocks: sumas por columna con los rangos permutados dentro de
 *   cada fila (Friedman, Durbin-Conover).
 * Las permutaciones usan el generador de R (respetan set.seed).
 */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Random.h>
#include <string.h>

SEXP comet_signrank_dist(SEXP a_) {
  int n = LENGTH(a_), *a = INTEGER(a_);
  long total = 0;
  for (int i = 0; i < n; i++) total += a[i];
  SEXP out = PROTECT(allocVector(REALSXP, total + 1));
  double *d = REAL(out);
  for (long s = 0; s <= total; s++) d[s] = 0.0;
  d[0] = 1.0;
  long top = 0;
  for (int i = 0; i < n; i++) {
    int ai = a[i];
    top += ai;
    for (long s = top; s >= 0; s--) {
      double add = (s >= ai) ? d[s - ai] : 0.0;
      d[s] = 0.5 * (d[s] + add);
    }
  }
  UNPROTECT(1);
  return out;
}

/* Puntuaciones enteras >= 0. Devuelve la probabilidad de cada suma 0..m*max. */
SEXP comet_ranksum_dist(SEXP a_, SEXP m_) {
  int N = LENGTH(a_), m = asInteger(m_), *a = INTEGER(a_);
  int amax = 0;
  for (int i = 0; i < N; i++) if (a[i] > amax) amax = a[i];
  long S = (long) m * amax;
  long w = S + 1;
  double *c = (double *) R_alloc((size_t) (m + 1) * w, sizeof(double));
  memset(c, 0, sizeof(double) * (size_t) (m + 1) * w);
  c[0] = 1.0;
  /* c[k][s]: probabilidad (escalada) de elegir k de los i primeros con suma s.
     Se reescala en cada paso por i / (i - k) para evitar desbordamientos:
     se guardan proporciones de C(i, k) en lugar de recuentos. */
  for (int i = 0; i < N; i++) {
    int ai = a[i];
    int kmax = (i + 1 < m) ? i + 1 : m;
    for (int k = kmax; k >= 1; k--) {
      double *ck = c + (long) k * w, *cp = c + (long) (k - 1) * w;
      long smax = (long) k * amax;
      /* Nuevo C(i+1,k) = C(i,k) + C(i,k-1); en proporciones:
         p_new(k) = p(k) * (i+1-k)/(i+1) + p(k-1) shifted * k/(i+1). */
      double wk = (double) (i + 1 - k) / (double) (i + 1), wp = (double) k / (double) (i + 1);
      for (long s = smax; s >= 0; s--) {
        double prev = (s >= ai) ? cp[s - ai] : 0.0;
        ck[s] = ck[s] * wk + prev * wp;
      }
    }
  }
  SEXP out = PROTECT(allocVector(REALSXP, w));
  memcpy(REAL(out), c + (long) m * w, sizeof(double) * w);
  UNPROTECT(1);
  return out;
}

SEXP comet_perm_signs(SEXP a_, SEXP B_) {
  int n = LENGTH(a_), B = asInteger(B_);
  double *a = REAL(a_);
  SEXP out = PROTECT(allocVector(REALSXP, B));
  double *o = REAL(out);
  GetRNGstate();
  for (int b = 0; b < B; b++) {
    double s = 0.0;
    for (int i = 0; i < n; i++) if (unif_rand() < 0.5) s += a[i];
    o[b] = s;
  }
  PutRNGstate();
  UNPROTECT(1);
  return out;
}

static void shuffle_int(int *x, int n) {
  for (int i = n - 1; i > 0; i--) {
    int j = (int) (unif_rand() * (i + 1));
    if (j > i) j = i;
    int t = x[i]; x[i] = x[j]; x[j] = t;
  }
}

SEXP comet_perm_ranksum(SEXP a_, SEXP m_, SEXP B_) {
  int N = LENGTH(a_), m = asInteger(m_), B = asInteger(B_);
  double *a = REAL(a_);
  int *idx = (int *) R_alloc(N, sizeof(int));
  for (int i = 0; i < N; i++) idx[i] = i;
  SEXP out = PROTECT(allocVector(REALSXP, B));
  double *o = REAL(out);
  GetRNGstate();
  for (int b = 0; b < B; b++) {
    double s = 0.0;
    /* Fisher-Yates parcial: los m primeros forman una muestra sin reposicion. */
    for (int i = 0; i < m; i++) {
      int j = i + (int) (unif_rand() * (N - i));
      if (j >= N) j = N - 1;
      int t = idx[i]; idx[i] = idx[j]; idx[j] = t;
      s += a[idx[i]];
    }
    o[b] = s;
  }
  PutRNGstate();
  UNPROTECT(1);
  return out;
}

/* r: rangos (N); g: grupos 0..k-1. Devuelve una matriz B x k de sumas de rangos. */
SEXP comet_perm_groupsums(SEXP r_, SEXP g_, SEXP k_, SEXP B_) {
  int N = LENGTH(r_), k = asInteger(k_), B = asInteger(B_);
  double *r = REAL(r_);
  int *g = (int *) R_alloc(N, sizeof(int));
  memcpy(g, INTEGER(g_), sizeof(int) * N);
  SEXP out = PROTECT(allocMatrix(REALSXP, B, k));
  double *o = REAL(out);
  double *sums = (double *) R_alloc(k, sizeof(double));
  GetRNGstate();
  for (int b = 0; b < B; b++) {
    shuffle_int(g, N);
    for (int j = 0; j < k; j++) sums[j] = 0.0;
    for (int i = 0; i < N; i++) sums[g[i]] += r[i];
    for (int j = 0; j < k; j++) o[b + (long) j * B] = sums[j];
  }
  PutRNGstate();
  UNPROTECT(1);
  return out;
}

/* R: matriz n x k de rangos dentro de cada fila. Devuelve B x k de sumas por columna
   con cada fila permutada al azar. */
SEXP comet_perm_blocks(SEXP R_, SEXP B_) {
  int n = nrows(R_), k = ncols(R_), B = asInteger(B_);
  double *R = REAL(R_);
  int *p = (int *) R_alloc(k, sizeof(int));
  SEXP out = PROTECT(allocMatrix(REALSXP, B, k));
  double *o = REAL(out);
  double *sums = (double *) R_alloc(k, sizeof(double));
  GetRNGstate();
  for (int b = 0; b < B; b++) {
    for (int j = 0; j < k; j++) sums[j] = 0.0;
    for (int i = 0; i < n; i++) {
      for (int j = 0; j < k; j++) p[j] = j;
      shuffle_int(p, k);
      for (int j = 0; j < k; j++) sums[p[j]] += R[i + (long) j * n];
    }
    for (int j = 0; j < k; j++) o[b + (long) j * B] = sums[j];
  }
  PutRNGstate();
  UNPROTECT(1);
  return out;
}
