#' @include utils.R

#' @title Recycle a vector
#' @name bioc_group_id
#' @description
#' A alternative to [`vctrs::vec_group_id`][vctrs::vec_group_id] and
#' [`vctrs::vec_group_loc`][vctrs::vec_group_loc] as
#' an S4 generic function to allow `S4Vectors`.
#' @inheritParams vctrs::vec_group_id
#' @return either a tibble or DataFrame object
#' @examples
#'
#' data <- DataFrame(
#'   letter = sample(letters, 500, TRUE),
#'   LETTER = sample(letters, 500, TRUE)
#' )
#'
#' bioc_group_id(data)
#' bioc_group_loc(data)
#'
#' @export
bioc_group_id <- S7::new_generic(
  "bioc_group_id",
  dispatch_args = "x",
  function(x, ...) {
    S7_dispatch()
  }
)

S7::method(
  bioc_group_id,
  signature = class_vec
) <- function(x, ...) {
  vctrs::vec_group_id(x = x)
}


S7::method(
  bioc_group_id,
  signature = class_vctrs_vec
) <- function(x, ...) {
  vctrs::vec_group_id(x = x)
}


S7::method(
  bioc_group_id,
  signature = class_df
) <- function(x, ...) {
  vctrs::vec_group_id(x = x)
}


S7::method(
  bioc_group_id,
  signature = class_s4_vec
) <- function(x, ...) {
  out <- as(BiocGenerics::match(x, BiocGenerics::unique(x)), "integer")
  structure(out, n = max(out))
}


S7::method(
  bioc_group_id,
  signature = class_DF
) <- function(x, ...) {
  lapply(x@listData, bioc_group_id) |>
    as.data.frame() |>
    vctrs::vec_group_id()
}


## -----

#' @rdname bioc_group_id
#' @export
bioc_group_loc <- S7::new_generic(
  "bioc_group_loc",
  dispatch_args = "x",
  function(x, ...) {
    S7_dispatch()
  }
)


S7::method(
  bioc_group_loc,
  signature = class_vec
) <- function(x, ...) {
  vctrs::vec_group_loc(x = x)
}


S7::method(
  bioc_group_loc,
  signature = class_vctrs_vec
) <- function(x, ...) {
  vctrs::vec_group_loc(x = x)
}


S7::method(
  bioc_group_loc,
  signature = class_df
) <- function(x, ...) {
  vctrs::vec_group_loc(x = x)
}


S7::method(
  bioc_group_loc,
  signature = class_s4_vec
) <- function(x, ...) {
  # bioc_group_id is based on the object `x` and NOT
  # the mcols data. So for any arbitrary class `x` may
  # be, we do not consider the elementMetadata
  #
  # `Vector` extends Annotated, thus `mcols(x)` exists
  mcols(x) <- NULL
  id <- bioc_group_id(x)
  loc <- bioc_size(x) |>
    seq_len() |>
    split(f = id) |>
    unname()

  DataFrame(
    key = x |>
      bioc_slice(vapply(loc, `[`, 1L, 1L)) |>
      I(),
    loc = I(loc)
  )
}

df0 <- function(lst, nrows) {
  attr(lst, "row.names") <- c(NA_integer_, -nrows)
  class(lst) <- "data.frame"
  lst
}

df_bioc_group_id <- function(df) {
  lapply(df@listData, bioc_group_id) |>
    df0(nrows = df@nrows) |>
    vctrs::vec_group_id()
}

S7::method(
  bioc_group_loc,
  signature = class_DF
) <- function(x, ...) {
  out <- df_bioc_group_id(x)
  fct <- vctrs::new_factor(out, as.character(seq_len(attr(out, "n"))))
  out <- unname(.Internal(split(seq_len(nrow(x)), fct)))
  key <- bioc_slice(x, vapply(out, `[`, 1L, 1L))
  rownames(key) <- NULL
  DataFrame(
    key = I(key),
    loc = I(out)
  )
}


proxy_compress <- function(cmp) {
  ids <- rep(seq_len(bioc_size(cmp)), lengths(cmp))
  uids <- bioc_group_id(unlist(cmp))
  res <- split(uids, ids) |> vec_group_loc()
  res
}

S7::method(
  bioc_group_loc,
  class_CompressedList
) <- function(x, ...) {
  proxy <- proxy_compress(cmp = x)
  DataFrame(
    key = I(bioc_slice(x, vapply(proxy$loc, `[`, 1L, 1L))),
    loc = I(proxy$loc)
  )
}

S7::method(
  bioc_group_id,
  class_CompressedList
) <- function(x, ...) {
  proxy <- proxy_compress(cmp = x)
  loc <- proxy$loc
  ints <- structure(integer(length(x)), n = length(loc))
  for (i in seq_along(loc)) {
    ints[loc[[i]]] <- i
  }
  ints
}

# # create groups
# # @export
# create_groups <- function(.data, .rename = ".indices") {
#   # browser()
#   # check if length > 0
#   if (is_empty(.data)) {
#     return(NULL)
#   }
#   # check first index has length > 0
#   # assumes all others have similar length (probably not always true)
#   if (length(.data[[1]]) == 0) {
#     .data <- tibble::as_tibble(.data)
#     .data[[.rename]] <- list()
#     .data[[sprintf("%s_group_id", .rename)]] <- integer()
#     return(.data)
#   }
#   grouped <- bioc_group_loc(.data)
#   .data <- c(
#     as.list(grouped$key),
#     setNames(list(grouped$loc), .rename),
#     setNames(
#       list(seq_len(length(grouped$loc))),
#       sprintf("%s_group_id", .rename)
#     )
#   )
#   # .data <- as(grouped$key, "DataFrame")
#   # .data[[.rename]] <- grouped$loc
#   # .data[[sprintf("%s_group_id", .rename)]] <- seq_len(length(grouped$loc))
#   as_DF(.data)
# }
