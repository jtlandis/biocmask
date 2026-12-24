#' @title New Biocmask
#' @name new_biocmask_manager
#' @description
#' Create a biocmask_manager for an object, enabling multi-mask evaluation
#' contexts. This is generally not expected to be made manually by users, but a
#' tool for developers to construct implementations for functions with
#' non-standard evaluation behavior, such as in the dplyr package.
#' @param obj Dispatch Object
#' @param ... Not used
#' @return a biocmask_manager R6 class object
#' @seealso [biocmask::BiocmaskManager]
#' @details
#'
#' biocmask does not export methods for new_biocmask_manager() generic
#' as it is expected to be implemented by packages for specific classes.
#' The plyxp package implements the biocmask_manager for SummarizedExperiment
#' objects. If your object does not need multi-mask evaluation, consider the
#' simpler [new_biocmask] generic, whose default behavior works for any object
#' that coerceable to a list with [base::as.list].
#'
#' @examples
#'
#' # multi-mask for DFrame and metadata
#' df <- biocmask::df_simple
#' S4Vectors::metadata(df) <- list(tag = "hello world", value = 42)
#'
#' bm <- biocmask_manager$new(
#'  df,
#' .masks = list(
#'  default = new_biocmask(df),
#'  metadata = new_biocmask(S4Vectors::metadata(df))
#'  )
#' )
#'
#' quos <- biocmask_quos(
#'  log_signal = log(signal),
#'  metadata(info = "INFO"),
#'  # must specify how to interpret contexts
#'  .ctx = c("default", "metadata")
#' )
#' bm$ctx
#' bm$eval(quos[[1]])
#' bm$ctx <- "metadata"
#' bm$eval(quos[[2]])
#'
#' bm$results()
#'
#' # to link contexts together, the mapping must be constructed manually
#' # with new_view_spec
#'
#' # metadata is always the same regardless of which
#' # group of the data we are in. Thus this a simple spec
#' view_meta_from_df <- new_view_spec(
#'   ctx = "metadata",
#'   from = "default",
#'   # a mapping of the group indices in the "from" context
#'   # to the groups of the "ctx" context
#'   .mapper = ~1L, # all groups of df map to same chop
#' )
#'
#' view_df_from_meta <- new_view_spec(
#'   ctx = "default",
#'   from = "metadata",
#'   # n_groups and is_grouped are considered "installed"
#'   # variables within the spec. They are lazily evaluated
#'   # and allow for caching data that may be helpful within
#'   # the .mapper, asis, and reshape arguments.
#'   n_groups = .ctx[["biocmask:::ctx:::n_groups"]],
#'   is_grouped = .ctx[[".is_grouped"]],
#'   # conceptually, the metadata is unstructured and
#'   # shouldn't have any groups. Thus in trying to view any
#'   # data, it should see "all" groups.
#'   .mapper = ~base::seq_len(n_groups),
#'   # if `ctx` is grouped, unchop `.x`. `.x` is a list of chops
#'   # from the indices specified by .mapper
#'   asis = ~ if (is_grouped) {
#'     bioc_unchop(.x, indices = .ctx[[".indices"]])
#'   } else {
#'     .subset2(.x, 1L)
#'   }
#' )
#'
#' bm$link_ctx(view_df_from_meta, "data")
#' bm$link_ctx(view_meta_from_df)
#'
#' # now pronouns are available for use.
#'
#' quos <- biocmask_quos(
#'   from_meta = .metadata$value,
#'   metadata(from_data = .data$condition),
#'   .ctx = c("default", "metadata")
#' )
#' bm$ctx <- "default"
#' bm$eval(quo[[1]])
#'
#' bm$ctx <- "metadata"
#' bm$eval(quos[[2]])
#' bm$results()
#'
#'
#' \dontrun {
#'  # full example from plyxp package
#'  manager <- new_biocmask_manager(plyxp::se_simple)
#'  manager$ctx
#'  q <- biocmask_quos(
#'    counts_1 = counts + 1,
#'    cols(is_drug = condition == "drug"),
#'    .ctx = c("assays", "rows", "cols")
#'  )
#'  manager$eval(q[[1]])
#'  manager$results()
#'  # evaluating second quo without switching contexts will error
#'  manager$eval(q[[2]]) |> try()
#'  manager$ctx <- "cols"
#'  manager$ctx
#'  manager$eval(q[[2]])
#'  manager$results()
#' }
#'
#'
#' @export
new_biocmask_manager <- S7::new_generic(
  "new_biocmask_manager",
  "obj",
  function(obj, ...) S7::S7_dispatch()
)

#' @include biocmask-quos.R
get_biocmask_quo_ctx <- function(quo, index, env = rlang::caller_env()) {
  ctx <- biocmask_quo_ctx(quo)
  if (is.null(ctx)) {
    cli::cli_abort(
      c(
        "quosure is missing 'biocmask:::ctx' attribute.",
        i = "error occured on index {i}",
        i = "Was the quosure created without using `biocmask::biocmask_quos()`?"
      ),
      problem_quo = quo,
      call = env,
      internal = TRUE
    )
  }
  ctx
}

#' helpful wrapper to evaluate quosures in a biocmask_manager object
#' @param mask_manager A biocmask_manager object
#' @param quos A list of quosures to evaluate
#' @param ctxs A character vector of contexts for each quosure
#' @param env The environment in which to evaluate the quosures
#' @param bind if `TRUE` (default), results are bound into their context's
#' mask. If `FALSE`, results are not bound and are returned instead.
#' @return `mask_manager` invisibly when `bind = TRUE`. Otherwise a named list,
#' one element per context evaluated, of IndexGrouping objects holding the
#' unbound chops (see [bioc_resolve()] and [chops_to_loc()]).
#' @export
biocmask_manager_evaluate <- function(
  mask_manager,
  quos,
  # nams,
  env = rlang::caller_env(),
  bind = TRUE
) {
  .call <- caller_call()
  poke_ctx_local("biocmask:::manager", mask_manager)
  poke_ctx_local("biocmask:::caller_env", env)
  n_quo <- length(quos)
  ctxs <- map2(
    quos,
    seq_along(quos),
    get_biocmask_quo_ctx,
    env = env
  )
  # `eval_tidy()` re-parents a mask's top environment to the environment of
  # each quosure it evaluates and never restores it. Restore the parents on
  # exit so masks don't keep the caller's environments alive. Code biocmask
  # evaluates lazily never depends on these parents, as it inlines the
  # functions it calls (see ?`biocmask-scoping`).
  old_parents <- get_mm_topenv_parents(mask_manager)
  on.exit(set_mm_topenv_parent(mask_manager, old_parents), add = TRUE)
  unbound <- list()
  try_fetch(
    {
      for (i in seq_len(n_quo)) {
        quo <- quos[[i]]
        # nm <- nams[i]
        ctx <- ctxs[[i]]
        mask_manager$ctx <- ctx
        out <- mask_manager$eval(quo, env = env, bind = bind)
        if (!bind) {
          unbound[[ctx]] <- c(
            unbound[[ctx]],
            S4Vectors::mcols(out, use.names = FALSE)@listData
          )
        }
      }
    },
    error = function(cnd) {
      current_ctx <- mask_manager$ctx
      current_gid <- mask_manager$group_id
      cli::cli_abort(
        message = sprintf(
          "an error occured in group %i of `%s` context",
          current_gid,
          current_ctx
        ),
        parent = cnd,
        call = .call,
        class = "biocmask_eval_error"
      )
    }
  )
  if (bind) {
    return(invisible(mask_manager))
  }
  masks <- mask_manager$masks
  Map(
    function(chops, ctx) masks[[ctx]]$new_chops(chops),
    unbound,
    names(unbound)
  )
}

priv_impl <- function(r6, field) {
  .subset2(.subset2(.subset2(r6, ".__enclos_env__"), "private"), field)
}

get_mm_topenv_parents <- function(mm) {
  lapply(mm$masks, \(mask) parent.env(priv_impl(mask, ".top_env")))
}

set_mm_topenv_parent <- function(mm, parents) {
  avail_ctxs <- names(mm$masks)
  map2(avail_ctxs, parents, \(ctx, parent) {
    set_mask_topenv_parent(mm$masks[[ctx]], parent)
  })
}

set_mask_topenv_parent <- function(mask, parent) {
  top_env <- priv_impl(mask, ".top_env")
  old <- parent.env(top_env)
  parent.env(top_env) <- parent
  old
}

#' Get a biocmask R6 object
#'
#' Method to construct a biocmask R6 object. It is the caller's
#' responsibility to ensure the proper contexts are stored within
#' the environment heirarchy.
#'
#' @param .data the data to be masked
#' @param indices `NULL` for ungrouped data, otherwise an `IndexGrouping`
#' whose `@layout` describes the groups and whose `mcols()` are the group keys.
#' See `as_index_grouping()`.
#' @param bottom,top `bottom` and `top` are expected to be the environments for
#' this datamask. The biocmask R6 object will construct a new bottom
#' environment from "bottom" internally for [rlang::new_data_mask]. `top` is
#' required to be the parent of bottom and top should be an environment that
#' you own. The rlang package's tidy evaluation engine will modify the parent
#' of `top`. See [rlang::new_data_mask] for more details.
#' @param ... unused
#' @param parallel_names `NULL` (default) or a character vector naming
#' elements of `.data` that are attributes *parallel* to the data rather than
#' columns, for example the row names of a `DataFrame` added under a name
#' such as `".features"`. Parallel names are bound, chopped by group and may
#' be rebound like any other name, but they are excluded from the mask's
#' `$ptype` and `$added` fields. As a result:
#'
#' * tidyselect helpers within `across()` never select them;
#' * [biocmask_modify()] and friends never write them back as columns.
#'
#' Rebound parallel names are reported by the mask's `$parallel_added` field,
#' leaving the caller to decide how to apply them (e.g. as new row names).
#' When the data has no names, bind the parallel name to `NULL`.
#'
#' @return some R6 object inheriting from biocmask
#' @examples
#' df <- data.frame(x = 1:3, row.names = c("a", "b", "c"))
#' mask <- new_biocmask(
#'   c(list(.names = rownames(df)), as.list(df)),
#'   parallel_names = ".names"
#' )
#' mask$names
#' names(mask$ptype)
#' @export
new_biocmask <- S7::new_generic(
  "new_biocmask",
  ".data",
  function(
    .data,
    indices = NULL,
    bottom = new_bioc_top_env(),
    top = bottom,
    ...,
    parallel_names = NULL
  ) {
    S7::S7_dispatch()
  }
)

S7::method(new_biocmask, S7::class_any) <- function(
  .data,
  indices = NULL,
  bottom = new_bioc_top_env(),
  top = bottom,
  ...,
  parallel_names = NULL
) {
  .data <- as.list(.data)
  biocmask$new(
    .data = .data,
    .indices = indices,
    .env_bot = bottom,
    .env_top = top,
    .parallel_names = parallel_names
  )
}
