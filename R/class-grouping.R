#' @include utils.R bioc-size.R

# `layout` holds a layout (see ?`biocmask-layout`). By default this is a list
# of integer vectors, but any object implementing the layout generics is
# allowed, e.g. plyxp's 2D grouping of assays. Because `layout` is a parallel
# slot, subsetting an IndexGrouping requires `extractROWS()` support for the
# layout (lists and DataFrames already have it).
#' @exportClass IndexGrouping
setClass(
  "IndexGrouping",
  contains = c("Vector"),
  slots = c("layout" = "ANY"),
  prototype = list(layout = list())
)

# the number of groups is defined by the layout. S4Vectors' Vector validity
# then ensures `mcols()` has one row per group.
setMethod("length", "IndexGrouping", function(x) bioc_size(x@layout))

abort_non_list_layout <- function(x, to) {
  rlang::abort(
    sprintf(
      "Can't convert an IndexGrouping with a <%s> layout to %s.",
      paste0(class(x@layout), collapse = "/"),
      to
    )
  )
}

setMethod(
  "as.list",
  "IndexGrouping",
  function(x, ...) {
    if (!is.list(x@layout)) {
      abort_non_list_layout(x, "a list")
    }
    x@layout
  }
)

setAs(
  "IndexGrouping",
  "List",
  function(from, to) {
    if (!is.list(from@layout)) {
      abort_non_list_layout(from, "a List")
    }
    S4Vectors::new2(
      "SimpleIntegerList",
      listData = from@layout,
      elementType = "integer",
      elementMetadata = S4Vectors::mcols(from),
      metadata = S4Vectors::metadata(from),
      check = FALSE
    )
  }
)

#' @title Group indices with keys
#' @name IndexGrouping-class
#' @aliases IndexGrouping IndexGrouping-class IndexGrouping_OR_NULL-class
#' @description
#' An `IndexGrouping` describes how a mask's data is split into groups. Its
#' `layout` slot holds a layout (by default a list of integer vectors, see
#' ?`biocmask-layout`) and its `mcols()` hold the group keys, one row per
#' group. `IndexGrouping_OR_NULL` is a class union allowing `NULL` to mark an
#' ungrouped dimension, e.g. in `expand.grid()`.
#' @param ... group keys, coerced to the `mcols()` of the result.
#' @param layout a layout with one element per group.
#' @return an `IndexGrouping` object
#' @examples
#' IndexGrouping(id = 1:2, layout = list(c(1L, 3L), c(2L, 4L)))
#' @export
IndexGrouping <- function(..., layout = list()) {
  dots <- Filter(function(x) !is.null(x), list(...))
  mcols <- if (length(dots) == 0) {
    S4Vectors::make_zero_col_DFrame(bioc_size(layout))
  } else {
    S4Vectors::DataFrame(dots)
  }
  grp <- new(
    "IndexGrouping",
    layout = layout,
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
    layout = x[["loc"]],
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
    c("layout", "elementMetadata")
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
    df <- S4Vectors::DataFrame(layout = S4Vectors::I(object@layout), mcols)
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

#' @export
setClass(
  "GridLayout",
  contains = "DFrame",
  slots = c(nDims = "integer"),
  prototype = list(nDims = 0L)
)

new_grid_layout <- function(...) {
  names <- dot_names(...)
  ndim <- ...length()
  keep <- logical(ndim)
  out <- vector("list", ndim)
  is_empty <- TRUE
  cur_size <- 1L
  for (i in seq_len(...length())) {
    expr <- substitute(!missing(arg), list(arg = as.name(sprintf("..%i", i))))
    if (eval(expr)) {
      val <- ...elt(i)
      if (is.null(val)) {
        next
      }
      val_size <- bioc_size(val)
      if (!is_empty) {
        out[keep] <- lapply(out[keep], Replicated, times = val_size)
        val <- Replicated(val, times = cur_size, each = TRUE)
      }
      cur_size <- cur_size * val_size
      out[[i]] <- val
      keep[i] <- TRUE
      is_empty <- FALSE
    }
  }
  whichDim <- which(keep)
  if (length(whichDim) == 0L) {
    cur_size <- 0L
  }
  names <- names[whichDim]
  unnamed <- which(names == "")
  names[unnamed] <- sprintf("Dim%i", whichDim[unnamed])
  out <- out[whichDim]
  names(out) <- names
  new(
    "GridLayout",
    listData = out,
    elementMetadata = DataFrame(whichDim = whichDim),
    nrows = cur_size,
    nDims = ndim
  )
}


dot_names <- function(...) {
  names <- ...names()
  if (is.null(names)) {
    names <- character(...length())
  }
  names
}

# allows `NULL` to mark an ungrouped dimension in `expand.grid()`. S4
# dispatch on `...` requires every argument to extend the signature class.
#' @exportClass IndexGrouping_OR_NULL
setClassUnion("IndexGrouping_OR_NULL", c("IndexGrouping", "NULL"))

expand_grid_index_grouping <- function(
  ...,
  KEEP.OUT.ATTRS = TRUE,
  stringsAsFactors = TRUE
) {
  # all-NULL calls dispatch here too; keep base behavior for them
  if (!any(vapply(list(...), methods::is, logical(1), "IndexGrouping"))) {
    return(base::expand.grid(
      ...,
      KEEP.OUT.ATTRS = KEEP.OUT.ATTRS,
      stringsAsFactors = stringsAsFactors
    ))
  }
  grid <- new_grid_layout(...)
  mcols <- lapply(grid, function(data) {
    unreplicate(data, TRUE) <- mcols(unreplicate(data, TRUE))
    I(data)
  }) |>
    DataFrame()
  grid@listData <- lapply(grid, function(data) {
    unreplicate(data, TRUE) <- unreplicate(data, TRUE)@layout
    data
  })
  new(
    "IndexGrouping",
    layout = grid,
    elementMetadata = mcols
  )
}

# Both registrations are needed: with only the union, calls where every
# argument is an IndexGrouping select S4Vectors' closer "Vector" method.
#' @exportMethod expand.grid
setMethod("expand.grid", "IndexGrouping", expand_grid_index_grouping)
setMethod("expand.grid", "IndexGrouping_OR_NULL", expand_grid_index_grouping)

# setMethod(
#   S4Vectors::extractROWS,
#   c("IndexGrouping", "ANY"),
#   function(x, i) {
#     x <- callNextMethod()
#     slot(x, "layout", check = FALSE) <- S4Vectors::extractROWS(
#       slot(x, "layout"), i
#     )
#     x
#   }
# )
