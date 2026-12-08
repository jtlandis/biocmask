#ifndef BIOCMASK_H
#define BIOCMASK_H

#include <Rinternals.h>

SEXP biocmask_init(void);
SEXP biocmask_eval_manager(SEXP quo, SEXP env, SEXP n_groups, SEXP priv,
                        SEXP top, SEXP bottom);

#endif
