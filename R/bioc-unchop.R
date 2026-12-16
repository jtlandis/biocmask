#' @include bioc-.R

#' @title unchop a list of objects
#' @name bioc_unchop
#' @description
#' A generic version of [`vctrs::list_unchop`][vctrs::list_unchop] meant to
#' support S4 Vectors.
#' @param x a list
#' @param ptype the expected prototype of the output
#' @param ... unused arguments
#' @param indices optional list of integer vectors whose size is equal to that
#' of x. This maps the the final index of each element in the output.
#' @return an object of type `ptype` or the common ptype of elements of x.
#' @export
bioc_unchop <- S7::new_generic(
  "bioc_unchop",
  c("x", "ptype"),
  function(x, ptype = NULL, ..., indices = NULL) {
    S7::S7_dispatch()
  }
)


S7::method(
  bioc_unchop,
  list(x = S7::class_list, ptype = class_vec | class_vctrs_vec | class_df)
) <- function(x, ptype, ..., indices = NULL) {
  vctrs::list_unchop(x, indices = indices, ptype = ptype)
}

S7::method(
  bioc_unchop,
  list(x = class_CompressedList, ptype = NULL)
) <- function(x, ptype, ..., indices = NULL) {
  ptype <- bioc_slice(x@unlistData, 0L)
  # prevent recusion case
  if (is.null(ptype)) {
    return(NULL)
  }
  bioc_unchop(
    x,
    ptype = ptype,
    indices = indices
  )
}

S7::method(
  bioc_unchop,
  list(x = class_CompressedList, ptype = S7::class_any)
) <- function(x, ptype, ..., indices = NULL) {
  unlistData <- x@unlistData
  if (!is.null(indices)) {
    indices <- vctrs::list_unchop(indices)
    unlistData <- bioc_slice(unlistData, order(indices))
  }
  unlistData
}

S7::method(
  bioc_unchop,
  list(x = S7::class_list, ptype = NULL)
) <- function(x, ptype, ..., indices = NULL) {
  ptype <- bioc_ptype_common_list(x, NULL)
  # prevent recusion case
  if (is.null(ptype)) {
    return(NULL)
  }
  bioc_unchop(
    x,
    ptype = ptype,
    indices = indices
  )
}

S7::method(
  bioc_unchop,
  list(x = S7::class_list, ptype = S7::class_any)
) <- function(x, ptype, ..., indices = NULL) {
  vctrs::list_unchop(x, indices = indices, ptype = ptype)
}

S7::method(
  bioc_unchop,
  list(x = S7::class_list, ptype = class_s4_vec)
) <-
  function(x, ptype, ..., indices = NULL) {
    x <- lapply(x, bioc_cast, to = ptype)
    merged <- do.call("c", x)
    if (!is.null(indices)) {
      indices <- vctrs::list_unchop(indices)
      merged <- bioc_slice(merged, order(indices))
    }
    merged
  }

S7::method(
  bioc_unchop,
  list(x = S7::class_list, ptype = class_DF)
) <-
  function(x, ptype, ..., indices = NULL) {
    mcols <- S4Vectors::mcols(ptype)
    S4Vectors::mcols(ptype) <- NULL
    x <- lapply(x, bioc_cast, to = ptype)
    merged <- do.call("rbind", x)
    S4Vectors::mcols(merged) <- mcols
    if (!is.null(indices)) {
      indices <- vctrs::list_unchop(indices)
      merged <- bioc_slice(merged, order(indices))
    }
    merged
  }
