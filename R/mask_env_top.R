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

#' @title Function lookup within biocmask data masks
#' @name biocmask-scoping
#' @description
#' Code that runs inside a biocmask data mask may not be able to find
#' functions by name. This page explains why, how biocmask deals with it and
#' the options available to developers extending biocmask.
#'
#' ## The problem
#'
#' A mask is a chain of environments (active bindings, chops, lazy data,
#' foreign data, group information) ending at a *top* environment, created by
#' [new_bioc_top_env()], whose parent is the empty environment. Names are
#' looked up through this chain.
#'
#' While [rlang::eval_tidy()] evaluates a *user* expression, it sets the
#' parent of the top environment to the expression's environment, so user
#' code sees its own scope. rlang does not restore the parent afterwards, and
#' [biocmask_manager_evaluate()] resets it on exit so that masks don't keep
#' the caller's environments alive.
#'
#' Much of the code within a mask is not user code and is evaluated lazily:
#' the chops of each binding, the per-group active bindings, the caches of
#' views between contexts, and the code of view specs. It may first run
#' before any evaluation, after evaluation has finished, or from another
#' context whose mask is not the one being evaluated. Its top environment
#' then has an empty parent, and any function called by name fails with
#' "could not find function". This includes R's syntax, which is also called
#' by name: `{`, `(`, `if`, `function`, `<-`, `[` and `$`.
#'
#' ## biocmask's approach
#'
#' Code biocmask evaluates lazily never relies on the mask chain to find
#' functions. Each lazy binding is a single call whose function is *inlined*:
#' the call holds the function object itself rather than its name, while its
#' arguments are data symbols that are found in the mask as usual, e.g.
#'
#' ```r
#' rlang::call2(.subset2, quote(x), quote(`biocmask:::ctx:::group_id`))
#' ```
#'
#' Logic needing more than one call lives in an ordinary package function,
#' which finds what it needs through normal lexical scoping, and only that
#' function is inlined. User code is unaffected: it is only ever evaluated by
#' [rlang::eval_tidy()].
#'
#' ## Options for developers
#'
#' Code you add to a mask (view specs, see [new_view_spec()]; chop functions
#' of mask subclasses; lazy group information) faces the same problem. In
#' order of preference:
#'
#' 1. **Inline functions.** Build calls with [rlang::call2()] (e.g.
#'    `call2(my_fn, quote(.x))`) or inject them with `!!`
#'    (`rlang::expr((!!my_fn)(.x))`, `rlang::inject(~ (!!my_fn)(.x))`).
#'    Keep the inlined code to a single call of a function you own, as syntax
#'    such as `if` and `{` would need inlining too. Only inline *functions*,
#'    never data: an inlined object is kept alive for as long as the code is,
#'    including by R's byte-code compiler when the code is the body of a
#'    closure, and it never reflects later changes to the data.
#' 2. **Provide functions in the top environment** via
#'    `new_bioc_top_env(...)`. Every name it binds is visible to *user* code,
#'    taking priority over the user's own definitions, and syntax used by
#'    your code (`{`, `if`, ...) must be bound as well. Prefer names that
#'    users won't type, such as `` `mypkg:::helper` ``.
#' 3. **Give the top environment a non-empty parent**, e.g.
#'    `new_bioc_top_env(parent = baseenv())`. This is not reliable: every
#'    evaluation replaces the parent with a user's environment, and
#'    [biocmask_manager_evaluate()] restores it to its initial value only on
#'    exit.
NULL

#' @title Create a new top-level environment for data masking.
#' @name new_bioc_top_env
#' @description
#' Creates the top environment of a biocmask data mask. While a user
#' expression is evaluated, `rlang::eval_tidy()` sets the parent of this
#' environment to the expression's environment, so user code sees its own
#' scope (and anything bound here via `...`).
#'
#' Bindings added via `...` are visible to user code and take priority over
#' the user's own definitions of the same name, so choose names that won't
#' collide (e.g. prefixed names such as `` `mypkg:::helper` ``).
#'
#' @param ... Additional bindings for the top environment.
#' @param parent The initial parent environment. `rlang::eval_tidy()`
#' replaces it on every evaluation and does not restore it, and
#' [biocmask_manager_evaluate()] restores it on exit. Nothing biocmask
#' evaluates outside of user code depends on it, so the default,
#' `empty_env()`, is usually what you want.
#' @seealso ?`biocmask-scoping` on why code evaluated lazily within a mask
#' can't rely on this environment to find functions.
#' @export
new_bioc_top_env <- function(..., parent = empty_env()) {
  new_environment(
    data = rlang::list2(
      # abort = rlang::abort,
      # vec_chop = bioc_chop,
      # layout_chop = layout_chop,
      # # chop_assays_outer = chop_assays_outer,
      # # enforce_2d_size = enforce_2d_size,
      # vec_rep = bioc_rep,
      # vec_rep_each = bioc_rep_each,
      # vec_c = vec_c,
      # list_unchop = bioc_unchop,
      # splice = splice,
      # # skip = skip,
      # poke_ctx = poke_ctx,
      # poke_ctx_local = poke_ctx_local,
      # peek_ctx = peek_ctx,
      # .subset = .subset,
      # .subset2 = .subset2,
      # `[` = `[`,
      # `[[` = `[[`,
      # `[<-` = `[<-`,
      # `[[<-` = `[[<-`,
      # `{` = `{`,
      # `(` = `(`,
      # list = list,
      # .current_group_id = 0L,
      # .mask_manager = NULL,
      ...
    ),
    parent = parent
  )
}
