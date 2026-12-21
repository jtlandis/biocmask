eval_ctx <- function(expr, .ctx, .asis = FALSE, env = NULL, manager = NULL) {
  env <- env %||% peek_ctx("biocmask:::caller_env")
  biocmanager <- manager %||% peek_ctx("biocmask:::manager")
  if (is.null(env) || is.null(biocmanager)) {
    rlang::abort("must have an `env` and a `manager`")
  }
  curr_ctx <- biocmanager$ctx
  mask <- biocmanager$ctx_mask
  expr <- rlang::enexpr(expr)
  if (curr_ctx == .ctx) {
    return(mask$eval(expr, env = env))
  }
  ctx_view <- biocmanager$views[[.ctx]]
  if (is.null(ctx_view)) {
    rlang::abort(sprintf(
      "context `%s` does not viewable from `%s`",
      .ctx,
      curr_ctx
    ))
  }
  bot_env <- if (.asis) {
    ctx_view$asis_access
  } else {
    ctx_view$reshape_access
  }
  mask <- rlang::new_data_mask(bot_env, ctx_view$top_env)
  rlang::eval_tidy(expr, data = mask, env = env)
}

#' @export
ctx <- function(expr, .ctx, asis = FALSE) {
  env <- peek_ctx("biocmask:::caller_env")
  biocmanager <- peek_ctx("biocmask:::manager")
  if (is.null(env) || is.null(biocmanager)) {
    rlang::abort("ctx() must be called within a data mask context")
  }
  eval_ctx(
    !!rlang::enquo(expr),
    .ctx = .ctx,
    .asis = asis,
    env = env,
    manager = biocmanager
  )
}
