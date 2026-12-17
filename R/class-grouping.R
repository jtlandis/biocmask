#' @include utils.R bioc-size.R

# `indices` holds a layout (see ?`biocmask-layout`). By default this is a list
# of integer vectors, but any object implementing the layout generics is
# allowed, e.g. plyxp's 2D grouping of assays. Because `indices` is a parallel
# slot, subsetting an IndexGrouping requires `extractROWS()` support for the
# layout (lists and DataFrames already have it).
setClass(
  "IndexGrouping",
  contains = c("Vector"),
  slots = c("indices" = "ANY"),
  prototype = list(indices = list())
)

# the number of groups is defined by the layout. S4Vectors' Vector validity
# then ensures `mcols()` has one row per group.
setMethod("length", "IndexGrouping", function(x) bioc_size(x@indices))

abort_non_list_layout <- function(x, to) {
  rlang::abort(
    sprintf(
      "Can't convert an IndexGrouping with a <%s> layout to %s.",
      paste0(class(x@indices), collapse = "/"),
      to
    )
  )
}

setMethod(
  "as.list",
  "IndexGrouping",
  function(x, ...) {
    if (!is.list(x@indices)) {
      abort_non_list_layout(x, "a list")
    }
    x@indices
  }
)

setAs(
  "IndexGrouping",
  "List",
  function(from, to) {
    if (!is.list(from@indices)) {
      abort_non_list_layout(from, "a List")
    }
    S4Vectors::new2(
      "SimpleIntegerList",
      listData = from@indices,
      elementType = "integer",
      elementMetadata = S4Vectors::mcols(from),
      metadata = S4Vectors::metadata(from),
      check = FALSE
    )
  }
)

#' @export
IndexGrouping <- function(..., indices = list()) {
  dots <- Filter(function(x) !is.null(x), list(...))
  mcols <- if (length(dots) == 0) {
    S4Vectors::make_zero_col_DFrame(bioc_size(indices))
  } else {
    S4Vectors::DataFrame(dots)
  }
  grp <- new(
    "IndexGrouping",
    indices = indices,
    elementMetadata = mcols
  )
  grp
}

#' @export
as_index_grouping <- function(x) {
  x <- bioc_group_loc(x)
  mcols <- as(x[["key"]], "DataFrame")
  rownames(mcols) <- NULL
  S4Vectors::new2(
    "IndexGrouping",
    indices = x[["loc"]],
    elementMetadata = mcols,
    check = FALSE
  )
}

#' @export
setAs(
  "ANY",
  "IndexGrouping",
  function(from) as_index_grouping(from)
)


#' @export
setMethod(
  "parallel_slot_names",
  "IndexGrouping",
  function(x) {
    c("indices", "elementMetadata")
  }
)

setMethod(
  "show",
  "IndexGrouping",
  function(object) {
    mcols <- S4Vectors::mcols(object)
    cat(sprintf(
      "%s with %i groups and %i keys\n",
      class(object)[[1]],
      NROW(object),
      length(mcols)
    ))
    df <- S4Vectors::DataFrame(indices = S4Vectors::I(object@indices), mcols)
    out <- utils::capture.output(show(df))[-1L]
    cat(out, sep = "\n")
  }
)

setMethod(
  "$",
  "IndexGrouping",
  function(x, name) S4Vectors::mcols(x, use.names = FALSE)[[name]]
)

.DollarNames.IndexGrouping <- function(x, pattern = "") {
  grep(pattern, names(S4Vectors::mcols(x, use.names = FALSE)), value = TRUE)
}

# setMethod(
#   S4Vectors::extractROWS,
#   c("IndexGrouping", "ANY"),
#   function(x, i) {
#     x <- callNextMethod()
#     slot(x, "indices", check = FALSE) <- S4Vectors::extractROWS(
#       slot(x, "indices"), i
#     )
#     x
#   }
# )
