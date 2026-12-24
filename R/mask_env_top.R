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
#' then has an empty parent, and any function called by name that the mask
#' itself doesn't bind fails with "could not find function". R's syntax is
#' also called by name: `{`, `(`, `if`, `function`, `<-`, `[` and `$`.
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
#' [rlang::eval_tidy()]. This keeps biocmask's internals independent of the
#' top environment, which mask subclasses may replace.
#'
#' Code written by *developers*, view specs in particular, is easier to read
#' and write with plain function names. For that, the top environment binds a
#' standard set of functions.
#'
#' ## The standard top environment
#'
#' [new_bioc_top_env()] binds a fixed set of functions so that code evaluated
#' lazily can call them by name. The set is deliberately small:
#'
#' * **R syntax**: `{`, `(`, `if`, `for`, `while`, `repeat`, `break`,
#'   `next`, `function`, `return`, assignment (`<-`, `<<-`, `=`),
#'   extraction and replacement (`[`, `[[`, `$`, `@` and their `<-` forms),
#'   `~`, and the arithmetic, comparison and logical operators.
#' * **`::` and `:::`**, so that anything else is available as `pkg::fn()`,
#'   e.g. `base::length()` or `vctrs::vec_rep()`.
#' * **`.subset()` and `.subset2()`**, to read chops and group information
#'   without dispatch.
#' * **biocmask's vector API**: [bioc_size()], `bioc_size_common()`,
#'   [bioc_slice()], [bioc_assign()], `bioc_chop()`, [bioc_unchop()],
#'   [bioc_c()], [bioc_rep()], [bioc_rep_each()], [bioc_recycle()],
#'   `bioc_cast()`, [bioc_ptype()], [bioc_ptype2()], `bioc_ptype_common()`
#'   and [bioc_init()]. Use these instead of their `vctrs::vec_*()`
#'   counterparts, as they also support Bioconductor vectors.
#'
#' These bindings are visible to user code too and are found before any of
#' the user's own objects of the same name, functions or not. Hence the set
#' only holds names a user is unlikely to bind (syntax, operators, dotted and
#' `bioc_` prefixed names), and from base R only primitives. Common names such
#' as `c`, `length` or `names` would hide a user's variable of that name, and
#' closures such as `lapply` or `match` would hide the S4 generics of
#' BiocGenerics. Primitives dispatch S3 and S4 methods internally, so binding
#' them changes nothing for user code.
#'
#' ## Options for developers
#'
#' Code you add to a mask (view specs, see [new_view_spec()]; chop functions
#' of mask subclasses; lazy group information) faces the same problem. In
#' order of preference:
#'
#' 1. **Use the standard set**, calling anything else with `pkg::fn()`, e.g.
#'    `mapper = ~ base::match(.x, .row_ind)`.
#' 2. **Inline functions** that are not exported from a package, such as
#'    closures. Build calls with [rlang::call2()] (e.g.
#'    `call2(my_fn, quote(.x))`) or inject them with `!!`
#'    (`rlang::expr((!!my_fn)(.x))`, `rlang::inject(~ (!!my_fn)(.x))`).
#'    Only inline *functions*, never data: an inlined object is kept alive
#'    for as long as the code is, including by R's byte-code compiler when
#'    the code is the body of a closure, and it never reflects later changes
#'    to the data.
#' 3. **Provide more functions in the top environment** via
#'    `new_bioc_top_env(...)`. The caveats of the standard set apply: prefer
#'    names that users won't type, such as `` `mypkg:::helper` ``. Binding a
#'    common name for convenience, e.g. `new_bioc_top_env(c = base::c)`, is
#'    possible, but hides any user variable named `c` during evaluation.
#' 4. **Give the top environment a non-empty parent**, e.g.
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
#' scope.
#'
#' The environment binds a standard set of functions (R's syntax, `::`,
#' `.subset()`, `.subset2()` and biocmask's `bioc_*()` vector API, see
#' ?`biocmask-scoping`), so that code evaluated lazily within the mask can
#' use them regardless of the parent.
#'
#' Bindings added via `...` are visible to user code and take priority over
#' the user's own definitions of the same name, so choose names that won't
#' collide (e.g. prefixed names such as `` `mypkg:::helper` ``). They replace
#' standard bindings of the same name.
#'
#' @param ... Additional bindings for the top environment.
#' @param parent The initial parent environment. `rlang::eval_tidy()`
#' replaces it on every evaluation and does not restore it, and
#' [biocmask_manager_evaluate()] restores it on exit. Nothing biocmask
#' evaluates outside of user code depends on it, so the default,
#' `empty_env()`, is usually what you want.
#' @seealso ?`biocmask-scoping` on why code evaluated lazily within a mask
#' can't rely on this environment's parent to find functions.
#' @examples
#' top <- new_bioc_top_env()
#' # syntax and the bioc_* API are found even with an empty parent
#' eval(quote(if (TRUE) bioc_size(1:3)), top)
#' # anything else through `::`
#' eval(quote(base::nchar("abc")), top)
#' # opt in to more names, knowing they hide users' objects of that name
#' top2 <- new_bioc_top_env(c = base::c)
#' eval(quote(c(1, 2)), top2)
#' @export
new_bioc_top_env <- function(..., parent = empty_env()) {
  env <- new_environment(bioc_top_env_defaults(), parent = parent)
  env_bind(env, ...)
  env
}

# Primitives only: an identical binding of a primitive changes nothing for
# user code, while closures (e.g. `lapply`, `match`) would hide the S4
# generics of BiocGenerics. Names users bind themselves (`c`, `length`) are
# left out as they would hide the user's variables.
bioc_top_env_base <- c(
  # syntax
  "{", "(", "if", "for", "while", "repeat", "break", "next",
  "function", "return", "<-", "<<-", "=", "~",
  "[", "[[", "$", "@", "[<-", "[[<-", "$<-", "@<-",
  "::", ":::", ".subset", ".subset2",
  # operators
  ":", "+", "-", "*", "/", "^", "%%", "%/%",
  "==", "!=", "<", ">", "<=", ">=",
  "!", "&", "&&", "|", "||"
)

bioc_top_env_defaults <- function() {
  c(
    mget(bioc_top_env_base, envir = baseenv()),
    list(
      bioc_size = bioc_size,
      bioc_size_common = bioc_size_common,
      bioc_slice = bioc_slice,
      bioc_assign = bioc_assign,
      bioc_chop = bioc_chop,
      bioc_unchop = bioc_unchop,
      bioc_c = bioc_c,
      bioc_rep = bioc_rep,
      bioc_rep_each = bioc_rep_each,
      bioc_recycle = bioc_recycle,
      bioc_cast = bioc_cast,
      bioc_ptype = bioc_ptype,
      bioc_ptype2 = bioc_ptype2,
      bioc_ptype_common = bioc_ptype_common,
      bioc_init = bioc_init
    )
  )
}
