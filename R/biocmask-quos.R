### unused
# ctx_quo <- function(expr, env, ctx) {
#   quo <- new_quosure(expr = expr, env = env)
#   attr(quo, "biocmask:::ctx") <- ctx
#   quo
# }

# enforced named never branches to case where
# no names are not provided because we always force
# named quosures in `biocmask_quos()` through dots_list.
# consider dropping
enforce_named <- function(exprs) {
  to_update <- FALSE
  nms <- names(exprs) %||%
    {
      to_update <- TRUE
      vapply(exprs, rlang::as_label, "")
    }
  char_len <- nzchar(nms)
  if (any(to_rename <- char_len == 0)) {
    nms[to_rename] <- vapply(exprs[to_rename], rlang::as_label, "")
    to_update <- TRUE
  }
  if (to_update) {
    names(exprs) <- nms
  }
  exprs
}

as_trans_fn <- function(fn) {
  if (is_call(fn)) {
    if (identical(fn[[1]], quote(`function`))) {
      return(fn)
    }
  }
  if (is_function(fn)) {
    return(fn)
  }
  NULL
}

#' @title biocmask quosures
#' @description
#' a consistent way to handle `...` for dplyr extensions.
#' This returns a list of quosures where each quosure
#' contains an attribute `biocmask:::ctx` indicating which
#' mask context it should be evaluate in.
#' @param ... rlang dots, supports splicing an quoting
#' @param .named should resulting expressions be named?
#' @param .ctx A character string of availablecontexts. The first
#' element is considered to be the default context, whereas the
#' rest are considered optional.
#' @param .trans A list of functions to eventually apply to
#' the expressions depending on their context. The names of the list
#' elements should match the contexts names provided by `.ctx`. These
#' functions will be quoted and in-lined into the expressions and thus
#' cannot rely on the environments the functions are constructed.
#' These functions are quoted.
#' @param .exclude_empty Logical value. If TRUE, any empty expressions
#' are removed from the resulting list.
#' @return a quosure with attribute `biocmask::ctx`.
#' @examples
#'
#' quos <- biocmask_quos(
#'   foo = bar,
#'   ctx2(foo = bar),
#'   ctx3(foo = bar),
#'   .ctx_default = "ctx1",
#'   .ctx_opt = c("ctx2", "ctx3")
#' )
#' attr(quos[[1]], "biocmask:::ctx")
#' attr(quos[[2]], "biocmask:::ctx")
#' attr(quos[[3]], "biocmask:::ctx")
#'
#' @export
biocmask_quos <- function(
  ...,
  .named = TRUE,
  .ctx = NULL,
  .trans = list(),
  .exclude_empty = TRUE
) {
  #
  dots <- enquos(...) |>
    as.list()
  construct_biocmask_quos(
    dots,
    .named = .named,
    .ctx = .ctx,
    .trans = .trans,
    .exclude_empty = .exclude_empty
  )
}

#' @rdname biocmask_quos
#' @export
biocmask_enquos <- function(
  ...,
  .named = TRUE,
  .ctx = NULL,
  .trans = list(),
  .exclude_empty = TRUE
) {
  # frame <- parent.frame()
  # expr <- quote(enquos(...))
  quosures <- enquos(...)
  construct_biocmask_quos(
    dots = as.list(quosures),
    .named = .named,
    .ctx = .ctx,
    .trans = .trans,
    .exclude_empty = .exclude_empty
  )
}

construct_biocmask_quos <- function(
  dots = list(),
  .named = TRUE,
  .ctx = NULL,
  .trans = list(),
  .exclude_empty = TRUE
) {
  if (is.null(.ctx)) {
    rlang::abort("`.ctx` must be specified!")
  }
  if (!is.list(.trans)) {
    rlang::abort("`.trans` must be a list!")
  }
  .trans <- lapply(.trans, as_trans_fn)
  .ctx_default <- .ctx[1] %||% rlang::abort("`.ctx` have at least 1 element!")
  .ctx_opt <- .ctx[-1]
  has_opt_ctx <- length(.ctx_opt) > 0
  # ctx_opt <- c("cols", "rows")
  nms <- rlang::names2(dots)
  is_nms <- nms != ""
  for (i in seq_along(dots)) {
    quo <- dots[[i]]
    if (.exclude_empty && quo_is_missing(quo)) {
      # skip missing quosures
      next
    }
    if (is_biocmask_quo(quo)) {
      quo_ctx <- biocmask_quo_ctx(quo)
      if (!quo_ctx %in% .ctx) {
        rlang::abort(
          c(
            sprintf("biocmask_quo with '%s' context is not usable.", quo_ctx),
            i = sprintf(
              "available contexts are: %s",
              paste(.ctx, collapse = ", ")
            )
          )
        )
      }
      next
    }
    .env <- quo_get_env(quo)
    .expr <- quo_get_expr(quo)
    is_missing <- is_missing(.expr)
    if (has_opt_ctx && !is_missing && is_call(.expr, .ctx_opt)) {
      ctx <- as_label(.expr[[1]])
      ctx_exprs <- as.list(.expr[-1])
      # recapture the inner arguments allowing for dynamic
      # dots and using `"{foo}" := bar` notation
      ctx_exprs <- rlang::inject(rlang::exprs(!!!ctx_exprs), env = .env)
      ctx_nms <- rlang::names2(ctx_exprs)
      ctx_is_named <- ctx_nms != ""
      ctx_quos <- pmap(
        list(ctx_exprs, name = ctx_nms, is_named = ctx_is_named),
        raw_biocmask_quosure,
        env = .env,
        ctx = ctx,
        trans = .trans[[ctx]]
      )
      if (.exclude_empty) {
        # remove empty arguments from calls
        ctx_quos <- exclude_empty_quos(ctx_quos)
      } else if (is_empty(ctx_quos)) {
        # if we want to retain empty, and this context is empty...
        if (length(ctx_nms) == 0) {
          ctx_nms <- ""
          ctx_is_named <- FALSE
        }
        ctx_quos <- list(
          raw_biocmask_quosure(
            expr = expr(),
            envir = base::emptyenv(),
            ctx = ctx,
            trans = .trans[[ctx]],
            name = ctx_nms,
            is_named = ctx_is_named
          )
        )
      }

      dots[[i]] <- splice(ctx_quos)
      next
    }

    dots[[i]] <- raw_biocmask_quosure(
      if (is_missing) expr() else .expr,
      envir = .env,
      ctx = .ctx_default,
      is_named = is_nms[i],
      name = nms[i],
      trans = .trans[[.ctx_default]]
    )
  }
  out <- do.call(dots_list, c(dots, list(.named = .named)))
  if (.exclude_empty) {
    out <- exclude_empty_quos(out)
  }
  if (.named) {
    # in case the prior expansion
    # of rows(...) and cols(...) need
    # a named argument
    out <- enforce_named(out)
  }
  out
}

is_empty_quo <- function(q) {
  is.null(q) || rlang::quo_is_missing(q)
}

exclude_empty_quos <- function(quos) {
  Filter(Negate(is_empty_quo), quos)
}

raw_biocmask_quosure <- function(expr, envir, ctx, trans = NULL, ...) {
  new_biocmask_quosure(new_quosure(expr, envir), ctx = ctx, trans = trans, ...)
}

new_biocmask_quosure <- function(quo, ctx, trans = NULL, ...) {
  attr(quo, "biocmask:::ctx") <- ctx
  attr(quo, "biocmask:::transform") <- trans
  attr(quo, "biocmask:::data") <- list2(...)
  quo
}

#' @rdname biocmask_quos
#' @export
biocmask_quo <- function(quo, ctx, trans = NULL, ...) {
  quosure <- enquo(quo)
  new_biocmask_quosure(quosure, ctx = ctx, trans = trans, ...)
}

#' @rdname biocmask_quos
#' @export
biocmask_enquo <- function(quo, ctx, trans = NULL, ...) {
  frame <- parent.frame()
  expr <- substitute(enquo(quo))
  quosure <- eval(expr, frame)
  new_biocmask_quosure(quosure, ctx = ctx, trans = trans, ...)
}

#' @title Access the attributes of a biocmask quosure
#' @name biocmask-quo-accessors
#' @description
#' Quosures created by [biocmask_quos()] and friends carry their evaluation
#' context, an optional transform applied to their result, and a list of
#' extra data (such as whether they were named). These helpers read and
#' modify those attributes, so that packages extending biocmask need not
#' rely on the attribute names themselves.
#'
#' * `biocmask_quo_ctx()`: the evaluation context, a character scalar.
#' * `biocmask_quo_trans()`: the transform function, or `NULL`.
#' * `biocmask_quo_data()`: a list of extra data. Assigning a list updates the
#'   named elements; assigning `NULL` removes the data.
#' * `is_biocmask_quo()`: `TRUE` if `quo` carries a context.
#' * `biocmask_requo()`: a new quosure of `expr` (captured from the calling
#'   environment) that inherits the attributes of `quo`.
#' * `biocmask_quos_ctxs()`: a character vector of the contexts of `quos`.
#'
#' @param quo a biocmask quosure
#' @param quos a list of biocmask quosures
#' @param value replacement value
#' @param expr an expression to quote
#' @return See Description. Replacement forms return the modified quosure.
#' @examples
#' q <- biocmask_quo(x + 1, ctx = "default")
#' biocmask_quo_ctx(q)
#' biocmask_quo_ctx(q) <- "other"
#' biocmask_quo_ctx(q)
#' q2 <- biocmask_requo(q, x * 2)
#' biocmask_quo_ctx(q2)
#' @export
biocmask_quo_ctx <- function(quo) {
  attr(quo, "biocmask:::ctx")
}

#' @rdname biocmask-quo-accessors
#' @export
`biocmask_quo_ctx<-` <- function(quo, value) {
  attr(quo, "biocmask:::ctx") <- value
  quo
}

#' @rdname biocmask-quo-accessors
#' @export
biocmask_quo_trans <- function(quo) {
  attr(quo, "biocmask:::transform")
}

#' @rdname biocmask-quo-accessors
#' @export
`biocmask_quo_trans<-` <- function(quo, value) {
  attr(quo, "biocmask:::transform") <- value
  quo
}

#' @rdname biocmask-quo-accessors
#' @export
biocmask_quo_data <- function(quo) {
  attr(quo, "biocmask:::data")
}

#' @rdname biocmask-quo-accessors
#' @export
`biocmask_quo_data<-` <- function(quo, value) {
  if (is.null(value)) {
    attr(quo, "biocmask:::data") <- value
  } else {
    stopifnot(is.list(value))
    attr(quo, "biocmask:::data")[names(value)] <- value
  }
  quo
}


quos_is_named <- function(quos) {
  lapply(quos, attr, which = "biocmask:::data") |>
    vapply(`[[`, "is_named", FUN.VALUE = logical(1))
}

quos_enforce_named <- function(quos, names) {
  for (i in seq_along(quos)) {
    data <- attr(quos[[i]], "biocmask:::data")
    data$is_named <- TRUE
    data$name <- names[i]
    attr(quos[[i]], "biocmask:::data") <- data
  }
  quos
}

#' @rdname biocmask-quo-accessors
#' @export
is_biocmask_quo <- function(quo) {
  !is.null(attr(quo, "biocmask:::ctx"))
}

#' @rdname biocmask-quo-accessors
#' @export
biocmask_requo <- function(quo, expr) {
  new_quo <- enquo(expr)
  biocmask_quo_ctx(new_quo) <- biocmask_quo_ctx(quo)
  biocmask_quo_trans(new_quo) <- biocmask_quo_trans(quo)
  biocmask_quo_data(new_quo) <- biocmask_quo_data(quo)
  new_quo
}

accepts_cols <- function(...) {
  biocmask_enquos(..., .ctx = c("foo", "cols"))
}

.ctx <- function(expr) {
  expr <- enexpr(expr)
  mask <- peek_ctx("biocmask:::manager")
  mask$ctx_mask$eval(expr)
}

#' @rdname biocmask-quo-accessors
#' @export
biocmask_quos_ctxs <- function(quos) {
  vapply(quos, biocmask_quo_ctx, FUN.VALUE = "", USE.NAMES = FALSE)
}
