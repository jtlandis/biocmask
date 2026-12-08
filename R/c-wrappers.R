init_biocmask_internals <- function() {
  message("initing internals")
  .Call(init_biocmask_internals_, PACKAGE = "biocmask")
}

biocmask_eval_manager <- function(quo, env, n_groups, priv, top, bottom) {
  .Call(
    biocmask_eval_manager_,
    quo,
    env,
    n_groups,
    priv,
    top,
    bottom,
    PACKAGE = "biocmask"
  )
}
