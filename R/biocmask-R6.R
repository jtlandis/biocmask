#' @export
.AtNames.biocmask_envs <- function(x, pattern = "") {
  options <- setdiff(names(attributes(x)), c("class", "names"))
  if (identical(pattern, "")) {
    options
  } else {
    grep(pattern, options, value = TRUE)
  }
}

#' @export
`@.biocmask_envs` <- function(obj, name) {
  attr(obj, name, exact = TRUE)
}

#' @export
`@<-.biocmask_envs` <- function(obj, name, value) {
  attr(obj, name) <- value
  invisible(obj)
}

#' @title New Mask Binding Function
#' @description
#' Utility function to make new bindings on the fly.
#' @param .expr an expression that will be evaluated and bound in `.env_expr`.
#' It is recommened to use `base::quote()` so that `.expr` can contain diffusion
#' operators such as `!!`
#' @param .env_expr the environment that `.expr` is evaluated in, such as a quosure
#' @param .env_bind where the expression will be bound
#' @param type the type of binding function to implement, "standard",
#'  "lazy", or "active"
#' @return a function taking a single argument `name` and performs a binding
#' determined by `type`.
#' @keywords internal
#' @examples
#'
#' # example code
#'
#' env <- new_environment(
#'   list(
#'     .iris = iris,
#'     .nrow = 10
#'   ),
#'   baseenv()
#' )
#' binding_func <- add_bind(
#'   .expr = quote(lapply(seq_len(.nrow),
#'     function(i, x) x[i],
#'     x = .iris[[!!name]]
#'   )),
#'   .expr_env = env,
#'   type = "lazy"
#' )
#' binding_func("Sepal.Width")
#' env$Sepal.Width
#' @noRd
add_bind <- function(
  .expr,
  .env_expr,
  .env_bind = .env_expr,
  type = c("standard", "lazy", "active")
) {
  # type <- match.arg(type, c("standard", "lazy", "active"))
  name_unquo <- quote(!!name)
  quosure_unquo <- quote(!!quosure)
  # removed inlining of .env_expr and .env_bind due to https://github.com/r-lib/coro/issues/36
  # Note, if the user's expression (.expr) inlines data, then this **can** cause a
  # memory leak if the output function gets JIT compiled
  fn <- switch(
    type,
    standard = new_function(
      args = alist(name = ),
      body = expr({
        name_sym <- as.name(name)
        this <- base::sys.function()
        expr_env <- attr(this, "biocmask:::expr_env")
        quosure <- new_quosure(expr(!!.expr), env = expr_env)
        binding_env <- attr(this, "biocmask:::binding_env")
        result <- rlang::eval_tidy(quosure)
        env_bind(binding_env, !!name_unquo := result)
      })
    ),
    lazy = new_function(
      args = alist(name = ),
      body = expr({
        name_sym <- as.name(name)
        this <- base::sys.function()
        expr_env <- attr(this, "biocmask:::expr_env")
        quosure <- new_quosure(expr(!!.expr), env = expr_env)
        binding_env <- attr(this, "biocmask:::binding_env")
        env_bind_lazy(binding_env, !!name_unquo := !!quosure_unquo)
      })
    ),
    active = new_function(
      args = alist(name = ),
      body = expr({
        name_sym <- as.name(name)
        this <- base::sys.function()
        expr_env <- attr(this, "biocmask:::expr_env")
        actv_fun <- new_function(
          pairlist(),
          inject(quote(!!.expr)),
          env = expr_env
        )
        # active_fun <- eval_tidy(quosure, data = as_data_mask(base::baseenv()))
        binding_env <- attr(this, "biocmask:::binding_env")
        env_bind_active(binding_env, !!name_unquo := actv_fun)
      })
    ),
    stop(sprintf("unsupported `type` argument: %s", type))
  )
  attr(fn, "biocmask:::expr_env") <- .env_expr
  attr(fn, "biocmask:::binding_env") <- .env_bind
  fn
}

## due to challenges in passing BiocCheck, no longer documenting non-exported
## objects

get_biocmask_ctxs <- function(bot, top) {
  env <- bot
  ctxs <- character()
  while (!identical(env, top)) {
    ctx <- env[["biocmask:::ctx"]]
    if (!is.null(ctx)) {
      ctxs <- c(ctxs, ctx)
    }
    env <- parent.env(env)
  }
  ctxs
}

#' @title `biocmask` Data Mask Object
#' @name biocmask
#' @description
#' An R6 Object that tracks bindings of a list-like object.
#' This includes DFrame objects. There are several inherited
#' environments that the data is stored within.
#'
#' Environments:
#'
#' .top_env -> ... -> .bot_env --> curr_group_ctx --> foreign --> lazy --> chops --> active_mask
#'
#' * .bot_env    : environment provided at initialization, parent of all internal masks.
#' * curr_group  : contains bindings for this mask's group information.
#' * foreign     : space to put foreign bindings, i.e. object unrelated to `.data`
#'                 provided at initialization. This space is currently used to
#'                 place the pronouns into related contexts.
#' * lazy        : A strict lazy binding to the data within `.data`. This binding
#'                 is made only at initialization. Debatable if this is even required.
#' * chops       : lazy data but chopped into list by `.indices`. New bindings
#'                 for this BiocDataMask context are expected to be in a
#'                 "chopped" format and are assigned here.
#' * active_mask : An active binding to chops in which the proper list index is
#'                 used depending on the current group context. The current group
#'                 context is at this moment determined by the .bot_env NOT
#'                 the curr_group. I have plans to remove the curr_group
#'                 environment.
#'
#' @return an R6 object of class `biocmask`
#' @examples
#' # note: this R6 class is not exported at this moment
#'
#' mask <- getNamespace("biocmask")$biocmask$new(iris,
#'   .env_bot = rlang::env(`biocmask:::ctx:::group_id` = 1L)
#' )
#' mask$eval(quote(Sepal.Width))
#'
#' @export
biocmask <- R6::R6Class(
  "biocmask",
  cloneable = FALSE,
  public = list(
    #' @description
    #' Create a biocmask from `.data`. `.data` is chopped by
    #' `.indices`, and environments are built from `.env`
    #'
    #' @param .data a named list like object to create a mask
    #' @param .indices `NULL` for ungrouped data, otherwise an
    #' `IndexGrouping`. Its `@layout` slot is the layout used to chop
    #' `.data` (see ?`biocmask-layout`) and its `mcols()` are the group keys,
    #' one row per group.
    #' @param .env_bot an environment that the resulting mask will be built
    #' from.
    #' @param .env_top an environment that `.env_bot` inherits from
    #' @param .parallel_names `NULL` or a character vector naming elements of
    #' `.data` that are attributes parallel to the data (e.g. row names)
    #' rather than columns. They are bound and chopped like any other
    #' element, but are excluded from `$ptype` and `$added`, so they are
    #' never selected by `across()` nor written back as columns. See
    #' [new_biocmask()].
    initialize = function(
      .data,
      .indices = NULL,
      .env_bot = new_bioc_top_env(),
      .env_top = .env_bot,
      .parallel_names = NULL
    ) {
      private$.bot_env <- .env_bot
      private$.top_env <- .env_top
      private$.data <- .data
      private$process_indices(.indices)
      private$init_current_group_info()

      private$.names <- setNames(nm = names(.data))
      private$.parallel_names <- check_parallel_names(
        .parallel_names,
        names(.data)
      )
      private$.ptype <- lapply(.data, bioc_slice, i = 0L)
      private$.ptype[private$.parallel_names] <- NULL
      private$.env_size <- length(private$.names) + 20L

      private$init_foreign_data()

      private$init_data_lazy()

      private$init_data_chop()

      # get current chop
      private$init_mask_bind()

      private$init_environments()
      invisible(self)
    },
    #' @description
    #' appends a callback function that is executed after a value is bound
    #' to this mask. Mainly used to inform other masks of new values
    #'
    #' @param .fun a function created from `add_bind()`
    on_bind = function(.fun) {
      private$.on_bind <- append(private$.on_bind, .fun)
      invisible(self)
    },
    #' @description
    #' binds value to an name within the chops environment.
    #'
    #' @param name a character scalar
    #' @param value results from `$eval` in the form of chops
    bind = function(name, value) {
      needs_unbind <- private$.bind_self(name, value)
      # needs_unbind <- private$push(name)
      binding_funcs <- private$.on_bind
      if (needs_unbind) {
        for (i in seq_along(binding_funcs)) {
          func <- binding_funcs[[i]]
          if (!inherits(func, "view_bind")) {
            unreachable("old plyxp functionality...")
            env_unbind(attr(func, "biocmask:::binding_env"), name)
          }
          func(name)
        }
      } else {
        for (func in binding_funcs) {
          func(name)
        }
      }
      invisible(value)
    },
    #' @param name name of binding to retrieve chopped
    get_chop = function(name) {
      private$env_data_chop[[name]]
    },
    #' @param names a character vector of names to retrieve
    #' @returns an IndexGrouping where data is in S4Vectors::mcols
    get_chops = function(names) {
      chop_env <- private$env_data_chop
      names <- rlang::set_names(names)
      self$new_chops(lapply(names, \(name) chop_env[[name]]))
    },
    #' @description
    #' wraps a named list of chops (each a list with one element per group)
    #' in an IndexGrouping carrying this mask's group indices. Ungrouped masks
    #' report a single group covering every row.
    #' @param chops a named list of chops
    #' @returns an IndexGrouping where data is in S4Vectors::mcols
    new_chops = function(chops) {
      ctx_env <- private$env_current_group_info
      indices <- ctx_env[[".indices"]] %||% private$default_layout()
      new(
        "IndexGrouping",
        layout = indices,
        elementMetadata = new_DF(
          .data = chops,
          nrows = ctx_env[["biocmask:::ctx:::n_groups"]]
        )
      )
    },
    #' @param name name of binding to retrieve and unchop
    unchop = function(name) {
      data <- self$get_chop(name)
      private$unchop_impl(data, name)
    },
    #' @description
    #' finds all newly added values and returns an unchopped result
    #' @return named list of evaluated expression, unchopped
    results = function() {
      added <- private$.added
      names(added) <- added
      lapply(added, self$unchop)
    },
    #' @description
    #' retrieve data by name, unchopping newly added results and returning
    #' original data as is. Names not in the mask are dropped.
    #' @param names a character vector of names to retrieve
    #' @return a named list
    pull = function(names) {
      valid <- names %in% self$names
      names <- names[valid]
      names(names) <- names
      out <- vector("list", length(names))
      names(out) <- names
      get_as_is <- !names %in% c(self$added, private$.parallel_added)
      out[get_as_is] <- lapply(
        names[get_as_is],
        \(name, .data) .data[[name]],
        .data = private$.data
      )
      out[!get_as_is] <- lapply(
        names[!get_as_is],
        self$unchop
      )
      out
    },
    #' @description
    #' evaluates a quoted expression within a new datamask
    #' @param quo a quosure to evaluate
    #' @param env an environment to search after mask
    eval = function(quo, env = caller_env()) {
      mask <- self$new_data_mask(private$env_mask_bind)
      trans <- attr(quo, "biocmask:::transform")
      if (!is.null(trans)) {
        exp <- quo_get_expr(quo)
        quo <- quo_set_expr(
          quo,
          expr((!!exp) |> (!!trans)())
        )
        if (identical(emptyenv(), quo_get_env(quo))) {
          quo <- quo_set_env(quo, env)
        }
      }
      eval_tidy(quo, data = mask, env = env)
    },
    #' @description create a new rlang data mask
    #' @param bottom some environment that is built from the biocmask heirarchy
    new_data_mask = function(bottom) {
      new_data_mask(bottom, top = private$.top_env)
    }
  ),
  active = list(
    #' @field environments the hierarchy of environments for this mask
    environments = function() {
      private$.environments
    },
    #' @field names the associated names of data in mask
    names = function() {
      private$.names
    },
    #' @field ptype get zero-length slices of underlying data
    ptype = function() {
      private$.ptype
    },
    #' @field group_keys a DataFrame of group keys, one row per group.
    #' Ungrouped masks have a single group and zero key columns.
    group_keys = function() {
      private$.group_keys
    },
    #' @field added newly added names to the mask. Rebound parallel names
    #' are not included, see `$parallel_added`.
    added = function() {
      private$.added
    },
    #' @field parallel_names names of `.data` treated as parallel attributes
    #' rather than columns (see [new_biocmask()])
    parallel_names = function() {
      private$.parallel_names
    },
    #' @field parallel_added parallel names that were rebound in the mask
    parallel_added = function() {
      private$.parallel_added
    },
    #' @field used reports if a binding was used in the mask
    used = function() {
      !rlang::env_binding_are_lazy(
        private$env_data_lazy
      )
    }
  ),
  private = list(
    # validates `.indices` and splits it into the layout (`.indices`) and the
    # group keys (`.group_keys`)
    process_indices = function(.indices, call = rlang::caller_env()) {
      if (is.null(.indices)) {
        private$.indices <- NULL
        private$.group_keys <- S4Vectors::make_zero_col_DFrame(1L)
        return(invisible(self))
      }
      if (!methods::is(.indices, "IndexGrouping")) {
        cli::cli_abort(
          c(
            "{.arg .indices} must be NULL or an {.cls IndexGrouping}, not {.obj_type_friendly {(.indices)}}.",
            i = "Use {.fn IndexGrouping} or {.fn as_index_grouping} to create one."
          ),
          call = call
        )
      }
      private$.indices <- .indices@layout
      private$.group_keys <- S4Vectors::mcols(.indices, use.names = FALSE)
      invisible(self)
    },
    init_current_group_info = function() {
      l <- length(private$.data)
      .indices <- private$.indices
      .is_grouped <- !is.null(.indices)

      env <- new_environment(
        list(
          .indices = .indices,
          .is_grouped = .is_grouped,
          `biocmask:::group:::keys` = private$.group_keys,
          `biocmask:::ctx:::group_id` = 1L,
          `biocmask:::ctx:::n_groups` = if (!.is_grouped) {
            1L
          } else {
            bioc_size(.indices)
          },
          `biocmask:::group:::size` = if (.is_grouped) {
            layout_group_sizes(.indices)
          } else if (l) {
            bioc_size(private$.data[[1]])
          } else {
            0L
          }
        ),
        private$.bot_env
      )
      rlang::env_bind_active(
        env,
        `biocmask:::ctx:::n` = rlang::new_function(
          pairlist(),
          quote(.subset2(
            `biocmask:::group:::size`,
            `biocmask:::ctx:::group_id`
          )),
          env
        )
      )
      env$n <- new_function(
        pairlist(),
        quote(`biocmask:::ctx:::n`),
        env
      )
      env$cur_group_id <- new_function(
        pairlist(),
        quote(rlang::duplicate(`biocmask:::ctx:::group_id`)),
        env
      )
      private$env_current_group_info <- env
    },
    init_foreign_data = function() {
      private$env_foreign_data <- new.env(
        parent = private$env_current_group_info
      )
    },
    init_data_lazy = function() {
      .data <- private$.data
      # normal data ... do we need it to be lazy??
      private$env_data_lazy <- new.env(
        parent = private$env_foreign_data,
        size = private$.env_size
      )
      env_bind_lazy(
        private$env_data_lazy,
        !!!lapply(private$.names, function(x) quo(.data[[!!x]]))
      )
    },
    init_data_chop = function() {
      # chops
      private$env_data_chop <- new.env(
        parent = private$env_data_lazy,
        size = private$.env_size
      )
      private$handle_chops(private$.indices)
      env_bind_lazy(
        private$env_data_chop,
        !!!lapply(private$.names, as.name) |>
          lapply(private$chop_data) |>
          lapply(new_quosure, env = private$env_data_lazy)
      )
    },
    init_mask_bind = function() {
      private$env_mask_bind <- new.env(
        parent = private$env_data_chop,
        size = private$.env_size
      )
      env_bind_active(
        private$env_mask_bind,
        !!!lapply(
          private$.names,
          function(name, env) {
            name <- sym(name)
            new_function(
              args = pairlist(),
              body = expr(.subset2(!!name, `biocmask:::ctx:::group_id`)),
              env = env
            )
          },
          env = private$env_data_chop
        )
      )
    },
    init_environments = function() {
      out <- c(
        list(private$env_mask_bind),
        env_parents(private$env_mask_bind, private$.bot_env)
      )
      class(out) <- c("biocmask_envs", "rlang_envs")
      attr(out, "env_mask_bind") <- private$env_mask_bind
      attr(out, "env_data_chop") <- private$env_data_chop
      attr(out, "env_data_lazy") <- private$env_data_lazy
      attr(out, "env_foreign_data") <- private$env_foreign_data
      attr(out, "env_current_group_info") <- private$env_current_group_info
      private$.environments <- out
      invisible(NULL)
    },
    handle_chops = function(indices) {
      private$.indices <- indices
      fun <- private$get_chop_fun()
      test_output <- fun(quote(test))
      stopifnot(is_expression(test_output))
      # environment(fun) <- private$env_data_lazy
      private$chop_data <- fun
      invisible(self)
    },
    # extending function
    get_chop_fun = function() {
      if (is.null(private$.indices)) {
        function(name) {
          # name <- enexpr(name)
          expr(list(!!name))
        }
      } else {
        function(name) {
          # name <- enexpr(name)
          expr(layout_chop(.indices, !!name))
        }
      }
    },
    # layout used for ungrouped masks (see ?`biocmask-layout`). Subclasses
    # whose data isn't 1D (e.g. plyxp's assays) should override this.
    default_layout = function() {
      list(seq_len(private$env_current_group_info[["biocmask:::group:::size"]]))
    },
    unchop_impl = function(data, name = NULL) {
      if (is.null(data)) {
        return(NULL)
      }
      if (is.null(private$.indices)) {
        .subset2(data, 1L)
      } else {
        layout_unchop(
          private$.indices,
          data,
          ptype = private$.ptype[[name]]
        )
      }
    },
    # function to chop data
    chop_data = NULL,
    # @param name scalar character vector
    # @param value vector in the form of chops
    .bind_self = function(name, value) {
      private$env_data_chop[[name]] <- value
      name_sym <- sym(name)
      fun <- new_function(
        args = pairlist(),
        body = expr(.subset2(!!name_sym, `biocmask:::ctx:::group_id`)),
        env = private$env_data_chop
      )
      env_bind_active(
        private$env_mask_bind,
        !!name := fun
      )

      needs_unbind <- name %in% private$.names
      private$.names[name] <- name
      if (name %in% private$.parallel_names) {
        # parallel names are attributes, not columns: never selectable nor
        # returned as a new column
        private$.parallel_added[name] <- name
      } else {
        private$.added[name] <- name
        private$.ptype[[name]] <- bioc_slice(value[[1]], 0L)
      }
      invisible(needs_unbind)
    },
    .mask = NULL,
    .on_bind = list(),
    # data input
    .data = NULL,
    # layout of the groups, i.e. `@layout` of the IndexGrouping passed in.
    # NULL when ungrouped
    .indices = NULL,
    # group keys, i.e. `mcols()` of the IndexGrouping passed in
    .group_keys = NULL,
    # type of grouping, "none", "group"
    .grouped = NULL,
    .environments = NULL,
    # names of `.data`
    .names = NULL,
    # size 0 vectors of `.data`
    .ptype = NULL,
    # newly added names
    .added = character(),
    # names of `.data` that are parallel attributes (e.g. rownames), and
    # those that were rebound
    .parallel_names = character(),
    .parallel_added = character(),
    # initial size of environments
    # number of elements of `.data` + 20L
    .env_size = NULL,
    .bot_env = NULL,
    .top_env = NULL, # should at least inherit from `baseenv()`
    #' holds grouping information
    #' for this object
    env_current_group_info = NULL,
    #' foreign bindings
    env_foreign_data = NULL,
    env_data_lazy = NULL,
    env_data_chop = NULL,
    env_mask_bind = NULL
  )
)

check_parallel_names <- function(
  parallel_names,
  data_names,
  call = rlang::caller_env()
) {
  if (is.null(parallel_names)) {
    return(character())
  }
  if (!is.character(parallel_names) || anyNA(parallel_names)) {
    cli::cli_abort(
      "{.arg parallel_names} must be `NULL` or a character vector.",
      call = call
    )
  }
  missing <- setdiff(parallel_names, data_names)
  if (length(missing)) {
    cli::cli_abort(
      c(
        "{.arg parallel_names} must name elements of {.arg .data}.",
        x = "Can't find {.val {missing}}."
      ),
      call = call
    )
  }
  unique(parallel_names)
}
