#' @include bioc-ptype.R
#' @include bioc-ptype2.R
#' @include bioc-init.r

#' @export
bioc_cast <- S7::new_generic(
  "bioc_cast",
  dispatch_args = c("from", "to"),
  function(from, to, ...) {
    S7_dispatch()
  }
)

S7::method(
  bioc_cast,
  signature = list(
    from = S7::class_any,
    to = NULL
  )
) <- function(from, to, ...) {
  NULL
}

S7::method(
  bioc_cast,
  signature = list(
    from = NULL,
    to = S7::class_any
  )
) <- function(from, to, ...) {
  bioc_ptype(to, ...)
}

S7::method(
  bioc_cast,
  signature = list(
    from = S7::class_any,
    to = S7::class_any
  )
) <- function(from, to, ...) {
  rlang::abort(
    sprintf(
      "cannot cast class <%s> into <%s>",
      paste0(class(from), collapse = "/"),
      paste0(class(to), collapse = "/")
    )
  )
}

S7::method(
  bioc_cast,
  signature = list(from = class_vec, to = class_vec)
) <- function(from, to, ...) {
  vctrs::vec_cast(
    x = from,
    to = to,
    ...,
    x_arg = "from",
    to_arg = "to",
    call = caller_env()
  )
}

S7::method(
  bioc_cast,
  signature = list(from = class_vec, to = class_vctrs_vec)
) <- function(from, to, ...) {
  vctrs::vec_cast(
    x = from,
    to = to,
    ...,
    x_arg = "from",
    to_arg = "to",
    call = caller_env()
  )
}


S7::method(
  bioc_cast,
  signature = list(from = class_vctrs_vec, to = class_vec)
) <- function(from, to, ...) {
  vctrs::vec_cast(
    x = from,
    to = to,
    ...,
    x_arg = "from",
    to_arg = "to",
    call = caller_env()
  )
}

S7::method(
  bioc_cast,
  signature = list(from = class_vctrs_vec, to = class_vctrs_vec)
) <- function(from, to, ...) {
  vctrs::vec_cast(
    x = from,
    to = to,
    ...,
    x_arg = "from",
    to_arg = "to",
    call = caller_env()
  )
}

S7::method(
  bioc_cast,
  signature = list(from = class_df, to = class_df)
) <- function(from, to, ...) {
  vctrs::vec_cast(
    x = from,
    to = to,
    ...,
    x_arg = "from",
    to_arg = "to",
    call = caller_env()
  )
}

# @param to a data.frame object
# @param from a list, data.frame, or DFrame object
pre_cast_df <- function(from, to, size = bioc_size(from)) {
  n <- ncol(to)
  from_nm <- colnames(from)
  to_nm <- colnames(to)
  if (!all(from_nm %in% to_nm)) {
    rlang::abort(
      c(
        "cannot lossy cast:",
        i = sprintf(
          "A <%s> with columns (%s) to a <%s> with columns (%s)",
          paste(class(from), collapse = "/"),
          paste(from_nm, collapse = ", "),
          paste(class(to), collapse = "/"),
          paste(to_nm, collapse = ", ")
        )
      )
    )
  }
  out <- vector("list", n)
  names(out) <- to_nm
  for (name in from_nm) {
    out[[name]] <- bioc_cast(from[[name]], to[[name]])
  }
  to_nm <- setdiff(to_nm, from_nm)
  for (name in to_nm) {
    out[[name]] <- bioc_init(to[[name]], size = size)
  }
  out
}

bioc_cast_DF <- function(from, to, ..., size = bioc_size(from)) {
  if (is.null(to)) {
    return(NULL)
  }
  out <- pre_cast_df(from, to, size = size)
  new_DF(out, nrows = size, rownames = rownames(from))
}

S7::method(
  bioc_cast,
  signature = list(from = class_DF, to = class_df)
) <- function(from, to, ...) {
  xsize <- from@nrows
  out <- pre_cast_df(from, to, size = xsize)
  attr(out, "row.names") <- c(NA_integer_, -xsize)
  class(out) <- class(to)
  out
}


S7::method(
  bioc_cast,
  signature = list(from = class_df | class_DF, to = class_DF)
) <- bioc_cast_DF

bioc_cast_mcols <- function(from, to) {
  S4Vectors::mcols(from) <- bioc_cast_DF(
    S4Vectors::mcols(from),
    S4Vectors::mcols(to),
    size = bioc_size(from)
  )
  from
}

S7::method(
  bioc_cast,
  signature = list(from = class_s4_vec, to = class_s4_vec)
) <- function(from, to, ...) {
  bioc_cast_mcols(methods::as(from, class(to)), to = to)
}

S7::method(
  bioc_cast,
  signature = list(from = class_vec, to = class_s4_vec)
) <- function(from, to, ...) {
  bioc_cast_mcols(methods::as(from, class(to)), to = to)
}

S7::method(
  bioc_cast,
  signature = list(from = class_s4_vec, to = class_vec)
) <- function(from, to, ...) {
  methods::as(from, class(to))
}

# attempt_ptype2 <- function(x, y) {
#   out <- c(x, y)
#   out[0]
# }

# S7::method(
#   bioc_ptype2,
#   signature = list(x = class_s4_vec, y = class_s4_vec),
#   def = function(x,
#                  y,
#                  ...) {
#     attempt_ptype2(x, y)
#   }
# )

# S7::method(
#   bioc_ptype2,
#   signature = list(x = class_vec, y = class_s4_vec),
#   def = function(x,
#                  y,
#                  ...) {
#     attempt_ptype2(x, y)
#   }
# )

# S7::method(
#   bioc_ptype2,
#   signature = list(x = class_s4_vec, y = class_vec),
#   def = function(x,
#                  y,
#                  ...) {
#     attempt_ptype2(x, y)
#   }
# )
