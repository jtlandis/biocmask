#' @title Specifying views
#' @param ctx character name of the source context
#' @param from character name of context we are viewing `ctx` from
#' @param ... additional bindings from the `from` context that should be
#' made available to the new `view`.
#' @param mapper a mapping of `from`'s index to the corresponding chop index
#' (or indices) in `ctx`. use the `.mapper` variable to retrieve the indices
#' for `ctx`. the mapper function is bound to the `from`'s bottom environment.
#' @param asis an expression on how `ctx` should be viewed from the `from`
#' context. The `asis` expression is lazily evaluated in `ctx`'s chop
#' environment, but bound to an environment that is a child of `from`'s bottom
#' enviornment. note: `.x` will be replaced dynamically with the correct name.
#' Only symbols found within the `ctx`'s mask will be evaluated, thus the
#' developer is responsible for how dynamic these bindings are.
#' @param reshape an expression on how to change `asis` to fit the `from` context
#' @details
#' View code is evaluated lazily within the masks' environments, possibly
#' before or after any evaluation of user code, when the top environment of a
#' mask may have an empty parent. Function names are then found only if the
#' top environment binds them. The default top environment,
#' [new_bioc_top_env()], binds R's syntax, `::`, `.subset()`, `.subset2()`
#' and biocmask's `bioc_*()` vector API, so view code can use these by name
#' and call anything else as `pkg::fn()`, e.g.
#'
#' ```r
#' new_view_spec(
#'   "rows", "assays",
#'   .row_ind = base::attr(.indices, "biocmask:::row_chop_ind"),
#'   .ncols = base::lengths(base::attr(.indices, "biocmask:::col_chop_ind")),
#'   mapper = ~ base::match(.x, .row_ind),
#'   reshape = ~ bioc_rep(.x, times = .ncols[[.i]])
#' )
#' ```
#'
#' Functions that are not exported from a package, such as closures, must
#' be inlined instead: with `!!` in `...` (`.n = (!!my_fn)(.indices)`), and
#' with [rlang::inject()] in formulas
#' (`asis = rlang::inject(~ (!!my_asis)(.x, .is_grouped))`).
#'
#' Data names (`.x`, `.i`, `.ctx`, `.from`, the names in `...` and the mask's
#' group information such as `.indices`) are found in the masks as usual. See
#' ?`biocmask-scoping` for the motivation and the alternatives.
#' @export
new_view_spec <- function(
  ctx,
  from,
  ...,
  mapper = ~.x,
  # lazy binding of new chops by from groups
  #
  asis = ~ .subset2(.x, 1L),
  reshape = ~.x
) {
  structure(
    list(
      ctx = ctx,
      from = from,
      installs = rlang::enexprs(..., .named = TRUE),
      mapper = mapper,
      asis = asis,
      reshape = reshape
    ),
    class = "view_spec"
  )
}

#' @export
print.view_spec <- function(x) {
  cat("View spec - `", x$ctx, "` from `", x$from, "`\n", sep = "")
}

# m_assays <- bm$masks[["assays"]]
# m_rows <- bm$masks[["rows"]]
# m_cols <- bm$masks[["cols"]]

# .view <- new_view_spec(
#  "rows",
#  "assays",
#  mapper = ~{
#    # browser()
#    .subset2(attr(.indices, "biocmask:::row_chop_ind"), .x)
#  },
#  asis = ~{
#    browser()
#    chops <- .subset2(.x, .mapper)
#    chops
#  }
# )

link_view <- function(bm, .view) {
  masks <- bm$masks
  # envs of target mask
  view_envs <- masks[[.view$ctx]]$environments
  # envs of current mask
  from_envs <- masks[[.view$from]]$environments
  view_top_env <- view_envs[[length(view_envs)]]
  ctx_chops <- view_envs@env_data_chop
  # env_view is branch from the viewable ctx_chops
  env_view <- env(ctx_chops)
  # env_from is a branch from where we are at the top level
  env_from <- env(from_envs@env_mask_bind)
  # provide access to the view context group info
  env_bind(
    env_from,
    .ctx = as_data_pronoun(view_envs@env_current_group_info)
  )
  env_bind(
    env_view,
    .from = as_data_pronoun(from_envs@env_current_group_info)
  )
  env_bind_lazy(
    env_from,
    !!!lapply(.view$installs, new_quosure, env = env_from)
  )

  env_view$.map_fn <- new_function(
    pairlist2(.x = ),
    f_rhs(.view$mapper),
    env = env_view
  )

  # Everything below is forced lazily, possibly outside of any evaluation, so
  # each binding is a single call to an inlined function whose arguments are
  # data symbols (see ?`biocmask-scoping`).
  #
  # `.__cache_map__.` evaluates `.map_fn` for every group of `from`.
  # NEED TO RETHINK THIS BLOCK!!!
  #   attemting to make unique indices may be too complicated for
  #   our usecase. consider removing "uniqueness" and just create
  #   "easier" to reason about indicies lists.
  from_n_groups <- call2(`[[`, quote(.from), "biocmask:::ctx:::n_groups")
  from_group_id <- call2(`[[`, quote(.from), "biocmask:::ctx:::group_id")
  env_bind_lazy(
    env_view,
    .__cache_map__. = !!new_quosure(
      call2(view_cache_map, from_n_groups, quote(.map_fn)),
      env_view
    ),
    # if from context will always map to a small set of indices, this
    # ensures we don't store a very redundant list
    .__uniq_indx__. = !!new_quosure(
      call2(match, quote(.__cache_map__.), quote(.__uniq_map__.)),
      env_view
    ),
    # cache the upper size of the list
    .__n_uniq__. = !!new_quosure(
      call2(max, quote(.__uniq_indx__.)),
      env_view
    ),
    # smaller list, the range of `.__uniq_map__.`
    .__uniq_map__. = !!new_quosure(
      call2(unique, quote(.__cache_map__.)),
      env_view
    ),
    .__from_n_groups__. = !!new_quosure(
      call2(bioc_size, quote(.indices)),
      env_from
    ),
    .__rev_map__. = !!new_quosure(
      call2(view_rev_map, quote(.__n_uniq__.), quote(.__cache_map__.)),
      env_view
    )
  )
  if (length(.view$installs)) {
    env_bind_lazy(
      env_view,
      !!!names(.view$installs) |>
        rlang::set_names() |>
        syms() |>
        lapply(new_quosure, env = env_from)
    )
  }

  env_bind_active(
    env_view,
    # .mapper will tell us which index of .__uniq_map__.
    # we are in given any `biocmask:::ctx:::group_id` value.
    # helpful to access the correct chops handled by this function
    .mapper = new_function(
      pairlist(),
      # all contexts are dictated by some global "group_id"
      # to translate to the new view context we map
      # `biocmask:::ctx:::group_id` -> .__uniq_indx__.
      # .__uniq_indx__. -> .__uniq_map__.
      call2(.subset2, quote(.__uniq_indx__.), from_group_id),
      env_view
    )
  )

  # the spec's `asis` and `reshape` expressions become functions, enclosed
  # where the (former) lambdas were evaluated
  asis_view <- new.env(parent = env_view)
  chops_view <- env(env_view)
  asis_fn <- new_function(
    pairlist2(.x = ),
    f_rhs(.view$asis),
    env = chops_view
  )
  reshape_fn <- new_function(
    pairlist2(.x = , .i = ),
    f_rhs(.view$reshape),
    env = asis_view
  )

  # new binding per name in the target context ("view")
  # caches the subsets of whatever binding of `name`.
  # Technically a chop of chops...
  new_chops_lazy_bind <- lazy_binder(
    bind_env = chops_view,
    eval_env = env_view,
    make_call = \(name) call2(view_chops, name, quote(.__uniq_map__.))
  )
  asis_lazy_bind <- lazy_binder(
    bind_env = asis_view,
    eval_env = chops_view,
    make_call = \(name) call2(lapply, name, asis_fn)
  )
  asis_access_view <- new.env(parent = env_view)
  # only called ONCE per new symbol. ensures the
  # below lazy bind is accessed
  asis_access_bind <- active_binder(
    bind_env = asis_access_view,
    fn_env = asis_view,
    make_body = \(name) call2(.subset2, name, quote(.mapper))
  )

  reshape_view <- new.env(parent = asis_access_view)
  # reshape should be same length as `biocmask:::ctx:::n_group`. We don't use
  # the asis_access_view because that will return the exact value for the
  # current group; this expression evaluates for all groups at once to cache.
  reshape_lazy_bind <- lazy_binder(
    bind_env = reshape_view,
    eval_env = asis_view,
    make_call = \(name) {
      call2(
        view_reshape,
        name,
        quote(.__uniq_indx__.),
        from_n_groups,
        reshape_fn
      )
    }
  )
  reshape_access_view <- new.env(parent = reshape_view)
  reshape_access_bind <- active_binder(
    bind_env = reshape_access_view,
    fn_env = reshape_view,
    make_body = \(name) call2(.subset2, name, from_group_id)
  )

  out <- new_environment(
    list(
      # provides the active function
      # that searches for the same symbol but in the
      # lazy environment
      on_new_bind = list(
        asis = asis_access_bind,
        reshape = reshape_access_bind
      ),
      on_bind = list(
        chop = new_chops_lazy_bind,
        asis = asis_lazy_bind,
        reshape = reshape_lazy_bind
      ),
      top_env = view_top_env,
      .lazy_views = list(
        chop = chops_view,
        asis = asis_view,
        reshape = reshape_view
      ),
      asis_access = asis_access_view,
      reshape_access = reshape_access_view
    ),
    parent = baseenv()
  )
  out$bind_new <- new_function(
    alist(name = ),
    expr({
      lapply(on_bind, \(fn, nm) fn(nm), nm = name)
      lapply(on_new_bind, \(fn, nm) fn(nm), nm = name)
      invisible(NULL)
    }),
    env = out
  )
  out$rebind <- new_function(
    alist(name = ),
    expr({
      # if they old bindings were never forced then we
      # may unbinding first to ensure that the "on_bind"
      # functions dont force lazy evaulation of previous structure
      lapply(.lazy_views, rlang::env_unbind, nms = name)
      lapply(on_bind, \(fn, nm) fn(nm), nm = name)
      invisible(NULL)
    }),
    env = out
  )
  out$bind <- structure(
    new_function(
      alist(name = ),
      expr({
        query <- .subset2(.lazy_views, 1L)
        # || rlang::env_binding_are_lazy(.subset2(.views, 1L), nms = name)
        if (rlang::env_has(query, nms = name)) {
          # if env has this binding, we can assume "on_new_bind" has already been placed.
          rebind(name)
        } else {
          bind_new(name)
        }
      }),
      env = out
    ),
    class = c("view_bind", "function")
  )

  class(out) <- "View"
  attr(out, "ctx") <- .view$ctx
  attr(out, "from") <- .view$from
  out
}

#' @export
print.View <- function(x) {
  cat("View - `", attr(x, "ctx"), "` from `", attr(x, "from"), "`\n", sep = "")
}

# Binders -----------------------------------------------------------------
#
# A view reacts to each name bound in its context through binder functions:
# `function(name)` binding `name` in `bind_env`. `make_call` / `make_body`
# receive `name` as a symbol and must return a call whose functions are
# inlined (see ?`biocmask-scoping`).

# lazily bind `name` to `make_call(name)` evaluated in `eval_env`
lazy_binder <- function(bind_env, eval_env, make_call) {
  force(bind_env)
  force(eval_env)
  force(make_call)
  function(name) {
    quo <- new_quosure(make_call(sym(name)), eval_env)
    env_bind_lazy(bind_env, !!name := !!quo)
  }
}

# actively bind `name` to a function with body `make_body(name)`, enclosed
# by `fn_env`
active_binder <- function(bind_env, fn_env, make_body) {
  force(bind_env)
  force(fn_env)
  force(make_body)
  function(name) {
    fn <- new_function(pairlist(), make_body(sym(name)), env = fn_env)
    env_bind_active(bind_env, !!name := fn)
  }
}

# View helpers ------------------------------------------------------------
#
# The logic of each lazy view binding. Called as inlined function objects
# with data symbols as arguments, so they run however the masks' top
# environments are parented.

# the `ctx` chop index (or indices) of each `from` group
view_cache_map <- function(n_groups, map_fn) {
  lapply(seq_len(n_groups), map_fn)
}

# for each unique mapping, the matching chops of a `ctx` binding
view_chops <- function(chop, uniq_map) {
  lapply(uniq_map, \(.x) .subset(chop, .x))
}

# the inverse of the cache map: which unique mapping each `from` group uses
view_rev_map <- function(n_uniq, cache_map) {
  vctrs::list_unchop(as.list(seq_len(n_uniq)), indices = cache_map)
}

# reshape the `asis` chops of a binding to the `from` groups
view_reshape <- function(asis, uniq_indx, n_groups, reshape_fn) {
  mapply(
    FUN = reshape_fn,
    .x = asis[uniq_indx],
    .i = seq_len(n_groups),
    SIMPLIFY = FALSE
  )
}

# example of viewing "rows" from the "assays" context
#' bm <- biocmask:::new_biocmask_manager(group_by(se_simple, rows(direction)))
#' V <- link_view(bm,
#'           new_view_spec(
#'             "rows", "assays",
#'             # installs from `from`
#'             .__from_n_groups__. = base::length(.indices),
#'             .row_ind = base::attr(.indices, "biocmask:::row_chop_ind"),
#'             .ncols = base::lengths(base::attr(.indices, "biocmask:::col_chop_ind")),
#'             .new_map = base::match(.row_ind, .row_ind),
#'             # required args
#'             mapper = ~ .new_map[.x],
#'             # should only expect a single chop in this context
#'             # default is fine
#'             asis = ~ .subset2(.x, 1L),
#'             reshape = ~ bioc_rep(.x, times = .ncols[[.i]])
#'           ))
#' V$bind_new("length")
#'

# inline_fns <- function(expr, env = parent.frame()) {
#   node_force_fn(node = expr, env = env)
# }
#
# node_force_fn <- function(node, env = parent.frame()) {
#   node <- duplicate(node)
#   node_walk_force_fn(node, env = env)
#   node
# }
#
# node_walk_force_fn <- function(node, env = parent.frame()) {
#   while (!is_null(node)) {
#     car <- node_car(node)
#     switch(
#       typeof(car),
#       language = {
#         node_walk_force_fn(car, env)
#       },
#       symbol = {
#         val <- get0(car, envir = env)
#         if (is.function(val)) {
#           node_poke_car(node, val)
#         }
#       }
#       # pairlist = {
#       #   node_walk_force_fn(node_car(node), env)
#       # },
#       # symbol = return()
#     )
#     node <- node_cdr(node)
#   }
# }
