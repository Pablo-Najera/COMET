/*
 * Tau-b de Kendall en O(n log n) (Knight, 1966), con empates: se ordenan los
 * casos por x (y, dentro de los empates en x, por y) y se cuentan las
 * inversiones de y con una ordenacion por mezcla. Da lo mismo que
 * cor(method = "kendall"), que es O(n^2): con miles de casos y miles de
 * permutaciones (p de Monte Carlo), aquella no terminaba.
 */
#include <R.h>
#include <Rinternals.h>
#include <stdlib.h>
#include <math.h>

static const double *gx, *gy;

static int cmp_xy(const void *a, const void *b) {
  int i = *(const int *) a, j = *(const int *) b;
  if (gx[i] < gx[j]) return -1;
  if (gx[i] > gx[j]) return 1;
  if (gy[i] < gy[j]) return -1;
  if (gy[i] > gy[j]) return 1;
  return 0;
}

/* Ordena v[lo, hi) por mezcla y devuelve el numero de inversiones (pares con
   v[i] > v[j], i < j; los iguales no cuentan). */
static double merge_count(double *v, double *tmp, int lo, int hi) {
  if (hi - lo < 2) return 0.0;
  int mid = lo + (hi - lo) / 2;
  double inv = merge_count(v, tmp, lo, mid) + merge_count(v, tmp, mid, hi);
  int i = lo, j = mid, k = lo;
  while (i < mid && j < hi) {
    if (v[j] < v[i]) { tmp[k++] = v[j++]; inv += (double) (mid - i); }
    else tmp[k++] = v[i++];
  }
  while (i < mid) tmp[k++] = v[i++];
  while (j < hi) tmp[k++] = v[j++];
  for (k = lo; k < hi; k++) v[k] = tmp[k];
  return inv;
}

static double tie_pairs_sorted(const double *v, int n) {
  double t = 0.0;
  int run = 1;
  for (int i = 1; i <= n; i++) {
    if (i < n && v[i] == v[i - 1]) run++;
    else { t += (double) run * (run - 1) / 2.0; run = 1; }
  }
  return t;
}

SEXP comet_kendall_tau(SEXP x_, SEXP y_) {
  int n = LENGTH(x_);
  gx = REAL(x_); gy = REAL(y_);
  int *idx = (int *) R_alloc(n, sizeof(int));
  double *ys = (double *) R_alloc(n, sizeof(double));
  double *xs = (double *) R_alloc(n, sizeof(double));
  double *tmp = (double *) R_alloc(n, sizeof(double));
  for (int i = 0; i < n; i++) idx[i] = i;
  qsort(idx, n, sizeof(int), cmp_xy);
  for (int i = 0; i < n; i++) { xs[i] = gx[idx[i]]; ys[i] = gy[idx[i]]; }
  /* Empates en x (n1) y en x e y a la vez (n3). */
  double n1 = tie_pairs_sorted(xs, n), n3 = 0.0;
  int run = 1;
  for (int i = 1; i <= n; i++) {
    if (i < n && xs[i] == xs[i - 1] && ys[i] == ys[i - 1]) run++;
    else { n3 += (double) run * (run - 1) / 2.0; run = 1; }
  }
  double swaps = merge_count(ys, tmp, 0, n);
  double n2 = tie_pairs_sorted(ys, n);
  double n0 = (double) n * (n - 1) / 2.0;
  double den = sqrt((n0 - n1) * (n0 - n2));
  return ScalarReal(den > 0 ? (n0 - n1 - n2 + n3 - 2.0 * swaps) / den : NA_REAL);
}
