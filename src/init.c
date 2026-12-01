/* Registro de las funciones en C de COMET. */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

SEXP comet_glasso(SEXP S_, SEXP rho_, SEXP W_, SEXP B_, SEXP thr_, SEXP maxit_);
SEXP comet_cd_quad(SEXP H_, SEXP g_, SEXP theta_, SEXP x0_, SEXP pen_, SEXP lambda_, SEXP gamma_, SEXP type_,
                   SEXP lb_, SEXP maxit_, SEXP tol_, SEXP ridge_);

static const R_CallMethodDef CallEntries[] = {
  {"comet_glasso", (DL_FUNC) &comet_glasso, 6},
  {"comet_cd_quad", (DL_FUNC) &comet_cd_quad, 12},
  {NULL, NULL, 0}
};

void R_init_comet(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
