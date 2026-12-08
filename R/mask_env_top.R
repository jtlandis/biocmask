#' @include vctrs-S4-chop.R
#' @include vctrs-S4-unchop.R
#' @include vctrs-S4-rep.R

# `skip!` <- structure(list(), class = "skip")
# skip <- function() {
#   `skip!`
# }
# print.skip <- function(x, ...) cat("<skip>\n")
# is_skip <- function(x) inherits(x, "skip")

ctx_env <- new.env(parent = emptyenv())

peek_ctx <- function(name) {
  ctx_env[[name]]
}

poke_ctx <- function(name, value) {
  old <- ctx_env[[name]]
  ctx_env[[name]] <- value
  invisible(old)
}

poke_ctx_local <- function(name, value) {
  old <- ctx_env[[name]]
  ctx_env[[name]] <- value
  quo <- expr(ctx_env[[!!name]] <- !!old)
  do.call(
    on.exit,
    list(quo, add = TRUE),
    envir = parent.frame()
  )
  invisible(old)
}
pmap <- function(.l, .f, ...) {
  do.call(
    mapply,
    c(list(FUN = .f, MoreArgs = list2(...), SIMPLIFY = FALSE), .l)
  )
}

map2 <- function(.x, .y, .f, ...) {
  mapply(.f, .x, .y, MoreArgs = list2(...), SIMPLIFY = FALSE)
}

map <- function(.x, .f, ...) {
  lapply(X = .x, FUN = .f, ...)
}

map_int <- function(.x, .f, ...) {
  vapply(X = .x, FUN = .f, FUN.VALUE = 1L, ...)
}

peek_avail_mctx <- function() {
  manager <- peek_ctx("biocmask:::manager")
  names(manager$masks)
}

# this is the top of all our rlang data masks (inherited from base).
# it contains all expected functions for transforming values  in multi-tiered
# data masks.
# If future extensions need access to additional functions, they should consider
# creating their own top_env, or open a PR to add it here.

#' @title Create a new top-level environment for data masking.
#' @name new_bioc_top_env
#' @description
#' Creates a new environment that inherits from the specified parent
#' environment. This environment is automatically installed with various
#' `bioc_*` functions that may be useful for the user.
#'
#' @param ... Additional arguments to pass to `new_environment()`.
#' @param parent The parent environment to inherit from.
#' @export
new_bioc_top_env <- function(..., parent = empty_env()) {
  new_environment(
    data = rlang::list2(
      abort = rlang::abort,
      vec_chop = bioc_chop,
      chop_assays_outer = chop_assays_outer,
      enforce_2d_size = enforce_2d_size,
      # vec_chop_assays = vec_chop_assays,
      # vec_chop_assays_row = vec_chop_assays_row,
      # vec_chop_assays_col = vec_chop_assays_col,
      vec_rep = bioc_rep,
      vec_rep_each = bioc_rep_each,
      vec_c = vec_c,
      list_unchop = bioc_unchop,
      splice = splice,
      # skip = skip,
      poke_ctx = poke_ctx,
      poke_ctx_local = poke_ctx_local,
      peek_ctx = peek_ctx,
      .subset = .subset,
      .subset2 = .subset2,
      `[` = `[`,
      `[[` = `[[`,
      `[<-` = `[<-`,
      `[[<-` = `[[<-`,
      `{` = `{`,
      `(` = `(`,
      list = list,
      .current_group_id = 0L,
      .mask_manager = NULL,
      ...
    ),
    parent = parent.frame()
  )
}
