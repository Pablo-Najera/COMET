/* Lazo gráfico (Friedman, Hastie y Tibshirani, 2008), sin penalizar la
   diagonal, con arranque en caliente (W y B de la solución anterior). */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

static double soft(double x, double t) {
  if (x > t) return x - t;
  if (x < -t) return x + t;
  return 0.0;
}

SEXP comet_glasso(SEXP S_, SEXP rho_, SEXP W_, SEXP B_, SEXP thr_, SEXP maxit_) {
  int p = Rf_nrows(S_);
  double rho = REAL(rho_)[0], thr = REAL(thr_)[0];
  int maxit = INTEGER(maxit_)[0];
  const double *S = REAL(S_);
  SEXP W2 = PROTECT(Rf_duplicate(W_));
  SEXP B2 = PROTECT(Rf_duplicate(B_));
  SEXP Th = PROTECT(Rf_allocMatrix(REALSXP, p, p));
  double *W = REAL(W2), *B = REAL(B2), *T = REAL(Th);
  int q = p - 1;
  double *b = (double *) R_alloc(q, sizeof(double));
  double *w12 = (double *) R_alloc(q, sizeof(double));
  int *idx = (int *) R_alloc(q, sizeof(int));
  double meanabs = 0.0;
  for (int i = 0; i < p; i++) for (int j = i + 1; j < p; j++) meanabs += fabs(S[i + j * p]);
  meanabs /= (p * (p - 1) / 2.0);
  double dw = thr * meanabs;
  for (int it = 0; it < maxit; it++) {
    double change = 0.0;
    for (int j = 0; j < p; j++) {
      int m = 0;
      for (int i = 0; i < p; i++) if (i != j) idx[m++] = i;
      for (int i = 0; i < q; i++) b[i] = B[i + j * q];
      for (int inner = 0; inner < 1000; inner++) {
        double dlx = 0.0;
        for (int i = 0; i < q; i++) {
          int ii = idx[i];
          double r = S[ii + j * p];
          for (int k = 0; k < q; k++) if (k != i) r -= W[ii + idx[k] * p] * b[k];
          double nb = soft(r, rho) / W[ii + ii * p];
          double d = fabs(nb - b[i]);
          if (d > dlx) dlx = d;
          b[i] = nb;
        }
        if (dlx < 1e-6) break;
      }
      for (int i = 0; i < q; i++) {
        double s = 0.0;
        for (int k = 0; k < q; k++) s += W[idx[i] + idx[k] * p] * b[k];
        w12[i] = s;
      }
      for (int i = 0; i < q; i++) {
        change += fabs(w12[i] - W[idx[i] + j * p]);
        W[idx[i] + j * p] = w12[i];
        W[j + idx[i] * p] = w12[i];
        B[i + j * q] = b[i];
      }
    }
    if (change / (p * (p - 1.0)) < dw) break;
  }
  memset(T, 0, sizeof(double) * p * p);
  for (int j = 0; j < p; j++) {
    int m = 0;
    for (int i = 0; i < p; i++) if (i != j) idx[m++] = i;
    double s = 0.0;
    for (int i = 0; i < q; i++) s += W[idx[i] + j * p] * B[i + j * q];
    double tjj = 1.0 / (W[j + j * p] - s);
    T[j + j * p] = tjj;
    for (int i = 0; i < q; i++) T[idx[i] + j * p] = -B[i + j * q] * tjj;
  }
  for (int i = 0; i < p; i++) for (int j = i + 1; j < p; j++) {
    double a = (T[i + j * p] + T[j + i * p]) / 2.0;
    T[i + j * p] = a; T[j + i * p] = a;
  }
  SEXP out = PROTECT(Rf_allocVector(VECSXP, 3));
  SET_VECTOR_ELT(out, 0, Th);
  SET_VECTOR_ELT(out, 1, W2);
  SET_VECTOR_ELT(out, 2, B2);
  UNPROTECT(4);
  return out;
}

static const R_CallMethodDef CallEntries[] = {
  {"comet_glasso", (DL_FUNC) &comet_glasso, 6},
  {NULL, NULL, 0}
};

void R_init_comet(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
