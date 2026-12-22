#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include "biocmask.h"

/*
 * C callables exported by rlang. These are resolved once in
 * `biocmask_init()`, which is called from `.onLoad()`. rlang is an import of
 * biocmask, so its DLL is guaranteed to be loaded by then.
 */
static SEXP (*rlang_new_data_mask)(SEXP bottom, SEXP top) = NULL;
static SEXP (*rlang_eval_tidy)(SEXP expr, SEXP data, SEXP env) = NULL;

/* Symbols are never garbage collected, so no need to preserve them. */
static SEXP sym_ctx_env = NULL;
static SEXP sym_group_id = NULL;

SEXP biocmask_init(void) {
  sym_ctx_env = Rf_install(".ctx_env");
  sym_group_id = Rf_install("biocmask:::ctx:::group_id");

  rlang_new_data_mask = (SEXP (*)(SEXP, SEXP))
    R_GetCCallable("rlang", "rlang_new_data_mask_3.0.0");
  rlang_eval_tidy = (SEXP (*)(SEXP, SEXP, SEXP))
    R_GetCCallable("rlang", "rlang_eval_tidy");

  return R_NilValue;
}

/*
 * C translation of:
 *
 * biocmask_manager_eval <- function(quo, env, n_groups, mask, private) {
 *   chop_out <- vector("list", n_groups)
 *   ctx_env <- private$.ctx_env
 *   for (i in seq_len(n_groups)) {
 *     ctx_env[["biocmask:::ctx:::group_id"]] <- i
 *     data <- new_data_mask(bottom, top)
 *     result <- eval_tidy(quo, data = data, env = env)
 *     if (!is.null(result)) chop_out[[i]] <- result
 *   }
 *   chop_out
 * }
 *
 * `quo` is assumed to already have any "biocmask:::transform" applied.
 */
SEXP biocmask_eval_manager(SEXP quo, SEXP env, SEXP n_groups_, SEXP priv,
                        SEXP top, SEXP bottom) {
  if (rlang_eval_tidy == NULL || rlang_new_data_mask == NULL) {
    biocmask_init();
  }

  int n_groups = Rf_asInteger(n_groups_);
  if (n_groups == NA_INTEGER || n_groups < 0) {
    Rf_error("`n_groups` must be a single non-negative integer.");
  }

  SEXP out = PROTECT(Rf_allocVector(VECSXP, n_groups));

  SEXP ctx_env = R_getVar(sym_ctx_env, priv, FALSE);
  if (TYPEOF(ctx_env) != ENVSXP) {
    Rf_error("`.ctx_env` must be an environment.");
  }

  SEXP group_id = PROTECT(R_getVar(sym_group_id, ctx_env, FALSE));
  if (TYPEOF(group_id) != INTSXP || XLENGTH(group_id) < 1) {
    Rf_error("biocmask:::ctx:::group_id should be an integer");
  }
  /*
   * The group id is updated in place below. If the bound vector is shared
   * (e.g. the `1L` literal in the body of `init_current_group_info()`, which
   * every mask binds) mutating it would leak the group id into every other
   * mask, so take ownership of a fresh copy first.
   */
  if (MAYBE_SHARED(group_id)) {
    group_id = Rf_duplicate(group_id);
    UNPROTECT(1);
    PROTECT(group_id);
    Rf_defineVar(sym_group_id, group_id, ctx_env);
  }

  int *pi = INTEGER(group_id);
  for (int i = 0; i < n_groups; ++i) {
    /*
     * Update the group id in place to avoid allocating per group. The mask
     * defines a `cur_group_id()` method in which it calls
     * ``duplicate(`biocmask:::ctx:::group_id`)``.
     */
    *pi = i + 1;

    SEXP data_mask = PROTECT(rlang_new_data_mask(bottom, top));
    SEXP result = PROTECT(rlang_eval_tidy(quo, data_mask, env));
    if (result != R_NilValue) {
      SET_VECTOR_ELT(out, i, result);
    }
    UNPROTECT(2);
  }

  UNPROTECT(2);
  return out;
}
