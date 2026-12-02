/* Descenso por coordenadas para el subproblema cuadrático penalizado del
   análisis factorial regularizado (R/regularized.R):

     min_x  g'(x - theta) + 1/2 (x - theta)' H (x - theta) + sum_i pen_i P(|x_i|)

   con P el lazo (type = 1; con ridge > 0, la red elástica lambda |x| + ridge x^2 / 2)
   o MCP (type = 2, parámetro gamma) y límites
   inferiores lb (p. ej., varianzas de error positivas). Es el paso de tipo
   Newton (con la información de Fisher) de Friedman et al. (2010) y Huang
   (2020, lslx). */
#include <R.h>
#include <Rinternals.h>
#include <math.h>

static double soft_t(double x, double t) {
  if (x > t) return x - t;
  if (x < -t) return x + t;
  return 0.0;
}

/* Penalización de un valor. */
static double pen_value(double x, double lambda, double gamma, int type) {
  double a = fabs(x);
  if (type == 1) return lambda * a;
  if (a <= gamma * lambda) return lambda * a - a * a / (2.0 * gamma);
  return gamma * lambda * lambda / 2.0;
}

/* Mínimo de a/2 (x - z)^2 + P(|x|). */
static double prox_1d(double z, double a, double lambda, double gamma, int type) {
  if (type == 1) return soft_t(z, lambda / a);
  if (fabs(z) > gamma * lambda) {
    /* Fuera de la zona penalizada solo si también lo es el óptimo interior. */
    double xin = (a > 1.0 / gamma) ? soft_t(a * z, lambda) / (a - 1.0 / gamma) : 0.0;
    if (a > 1.0 / gamma && fabs(xin) <= gamma * lambda) {
      double f_in = a / 2.0 * (xin - z) * (xin - z) + pen_value(xin, lambda, gamma, type);
      double f_out = pen_value(z, lambda, gamma, type);
      return f_in < f_out ? xin : z;
    }
    return z;
  }
  if (a > 1.0 / gamma) return soft_t(a * z, lambda) / (a - 1.0 / gamma);
  /* Curvatura insuficiente: el mínimo está en 0 o en el extremo de la zona. */
  double c1 = 0.0, c2 = (z >= 0 ? 1.0 : -1.0) * gamma * lambda;
  double f1 = a / 2.0 * z * z, f2 = a / 2.0 * (c2 - z) * (c2 - z) + pen_value(c2, lambda, gamma, type);
  return f1 <= f2 ? c1 : c2;
}

SEXP comet_cd_quad(SEXP H_, SEXP g_, SEXP theta_, SEXP x0_, SEXP pen_, SEXP lambda_, SEXP gamma_, SEXP type_,
                   SEXP lb_, SEXP maxit_, SEXP tol_, SEXP ridge_) {
  int q = Rf_length(g_);
  const double *H = REAL(H_), *g = REAL(g_), *theta = REAL(theta_), *lb = REAL(lb_);
  const int *pen = INTEGER(pen_);
  double lambda = REAL(lambda_)[0], gamma = REAL(gamma_)[0], tol = REAL(tol_)[0], ridge = REAL(ridge_)[0];
  int type = INTEGER(type_)[0], maxit = INTEGER(maxit_)[0];
  SEXP out = PROTECT(Rf_duplicate(x0_));
  double *x = REAL(out);
  double *r = (double *) R_alloc(q, sizeof(double));
  /* r = H (x - theta) */
  for (int i = 0; i < q; i++) r[i] = 0.0;
  for (int j = 0; j < q; j++) {
    double dj = x[j] - theta[j];
    if (dj != 0.0) for (int i = 0; i < q; i++) r[i] += H[i + j * q] * dj;
  }
  for (int it = 0; it < maxit; it++) {
    double maxd = 0.0;
    for (int i = 0; i < q; i++) {
      double a = H[i + i * q];
      if (a <= 0) continue;
      double b = g[i] + r[i] - a * (x[i] - theta[i]);
      double z = theta[i] - b / a;
      double xn;
      if (!pen[i]) xn = z;
      else if (type == 1 && ridge > 0) xn = soft_t(a * z, lambda) / (a + ridge);   /* red elástica */
      else xn = prox_1d(z, a, lambda, gamma, type);
      if (xn < lb[i]) xn = lb[i];
      double delta = xn - x[i];
      if (delta != 0.0) {
        for (int k = 0; k < q; k++) r[k] += H[k + i * q] * delta;
        x[i] = xn;
        if (fabs(delta) > maxd) maxd = fabs(delta);
      }
    }
    if (maxd < tol) break;
  }
  UNPROTECT(1);
  return out;
}
