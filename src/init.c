/* Registro de las funciones en C de COMET. */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

SEXP comet_glasso(SEXP S_, SEXP rho_, SEXP W_, SEXP B_, SEXP thr_, SEXP maxit_);
SEXP comet_cd_quad(SEXP H_, SEXP g_, SEXP theta_, SEXP x0_, SEXP pen_, SEXP lambda_, SEXP gamma_, SEXP type_,
                   SEXP lb_, SEXP maxit_, SEXP tol_, SEXP ridge_);
SEXP comet_signrank_dist(SEXP a_);
SEXP comet_ranksum_dist(SEXP a_, SEXP m_);
SEXP comet_perm_signs(SEXP a_, SEXP B_);
SEXP comet_perm_ranksum(SEXP a_, SEXP m_, SEXP B_);
SEXP comet_perm_groupsums(SEXP r_, SEXP g_, SEXP k_, SEXP B_);
SEXP comet_perm_blocks(SEXP R_, SEXP B_);
SEXP comet_kendall_tau(SEXP x_, SEXP y_);

static const R_CallMethodDef CallEntries[] = {
  {"comet_glasso", (DL_FUNC) &comet_glasso, 6},
  {"comet_cd_quad", (DL_FUNC) &comet_cd_quad, 12},
  {"comet_signrank_dist", (DL_FUNC) &comet_signrank_dist, 1},
  {"comet_ranksum_dist", (DL_FUNC) &comet_ranksum_dist, 2},
  {"comet_perm_signs", (DL_FUNC) &comet_perm_signs, 2},
  {"comet_perm_ranksum", (DL_FUNC) &comet_perm_ranksum, 3},
  {"comet_perm_groupsums", (DL_FUNC) &comet_perm_groupsums, 4},
  {"comet_perm_blocks", (DL_FUNC) &comet_perm_blocks, 2},
  {"comet_kendall_tau", (DL_FUNC) &comet_kendall_tau, 2},
  {NULL, NULL, 0}
};

void R_init_comet(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
