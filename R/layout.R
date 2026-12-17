#' @include bioc-size.R bioc-recycle.R bioc-unchop.R
NULL

# Layout protocol ---------------------------------------------------------
#
# A "layout" is whatever object a mask receives through `.indices`: it
# describes how the source data is split into groups and how results are
# placed back. biocmask's default layout is a list of integer vectors (one
# per group, giving each group's locations in the source). Packages with
# other data shapes (e.g. plyxp's 2D assays) provide their own layout class
# and implement the generics below.
#
# Required for every layout:
#   bioc_size()           number of groups
#   layout_chop()         split source data into a list of per-group pieces
#   layout_group_sizes()  expected result size of each group ("group" contract)
#   layout_recycle()      validate / recycle a chop against the layout
#   layout_unchop()       place a chop's results in output arrangement
# Optional:
#   layout_select()       map group-local positions to source locations
#                         (needed by chops_to_loc(), i.e. filter / slice)
#   layout_from_sizes()   create an output layout from per-group sizes
#                         (needed by integer and "common" size contracts)

#' @title Group layouts
#' @name biocmask-layout
#' @description
#' A layout is the object passed to a mask through `.indices`. It describes
#' how data is split into groups and how evaluated results are placed back.
#' The default layout is a list of integer vectors, one per group. Other
#' layouts can be supported by implementing these S7 generics for their
#' class, plus [bioc_size()] returning the number of groups.
#'
#' Layouts are stored in the parallel `indices` slot of an `IndexGrouping`,
#' so `NROW()` of a layout must also equal its number of groups, and
#' subsetting an `IndexGrouping` requires `S4Vectors::extractROWS()` support
#' for the layout. Lists and `DataFrame`s (such as plyxp's grid of
#' `Replicated` row/column groupings) satisfy both already.
#'
#' * `layout_chop()`: split the source data `x` into a list with one element
#'   per group. Used by the mask to create chops of its data.
#' * `layout_group_sizes()`: the expected size of each group's result under
#'   the `"group"` contract. Used by the mask for `n()`.
#' * `layout_recycle()`: validate a chop (a list of results, one per group)
#'   against the layout, recycling where allowed. Must signal an error of class
#'   `biocmask_resolve_error` on invalid results.
#' * `layout_unchop()`: combine a chop into a single result arranged as the
#'   layout describes.
#' * `layout_select()`: given group-local positions for each group, return
#'   the corresponding locations in the source. Optional; required by
#'   [chops_to_loc()].
#' * `layout_from_sizes()`: create a new layout of the same kind where group
#'   `g` has `sizes[g]` consecutive elements. Optional; required by integer and
#'   `"common"` contracts of [bioc_resolve()]. Layouts that can't express
#'   their output with one size per group (e.g. 2D layouts) should leave this
#'   unimplemented and have callers pass a target layout to [bioc_resolve()]
#'   instead.
#'
#' @param layout a layout object
#' @param x source data to split into groups
#' @param chop a list with one element per group
#' @param name name of the result, for error messages
#' @param ptype optional prototype of the result
#' @param positions a list with one integer vector per group, giving
#' positions local to that group
#' @param sizes integer vector of sizes, one per group
#' @param call the execution environment for error reporting
#' @param ... unused
#' @return
#' * `layout_chop()`: a list, one element per group
#' * `layout_group_sizes()`: an integer vector, one element per group
#' * `layout_recycle()`: the validated chop
#' * `layout_unchop()`: the combined result
#' * `layout_select()`: an integer vector of source locations, in group order
#' * `layout_from_sizes()`: a new layout
NULL

abort_layout_unsupported <- function(layout, what, call) {
  cli::cli_abort(
    "{what} is not supported for layouts of class {.cls {class(layout)}}.",
    call = call,
    class = "biocmask_layout_unsupported"
  )
}

#' @rdname biocmask-layout
#' @export
layout_chop <- S7::new_generic(
  "layout_chop",
  "layout",
  function(layout, x, ...) S7::S7_dispatch()
)

S7::method(layout_chop, S7::class_list) <- function(layout, x, ...) {
  bioc_chop(x, indices = layout)
}

#' @rdname biocmask-layout
#' @export
layout_group_sizes <- S7::new_generic(
  "layout_group_sizes",
  "layout",
  function(layout, ...) S7::S7_dispatch()
)

S7::method(layout_group_sizes, S7::class_list) <- function(layout, ...) {
  lengths(layout)
}

#' @rdname biocmask-layout
#' @export
layout_recycle <- S7::new_generic(
  "layout_recycle",
  "layout",
  function(layout, chop, ..., name = "", call = rlang::caller_env()) {
    S7::S7_dispatch()
  }
)

S7::method(layout_recycle, S7::class_list) <- function(
  layout,
  chop,
  ...,
  name = "",
  call = rlang::caller_env()
) {
  recycle_chop(chop, lengths(layout), name = name, call = call)
}

#' @rdname biocmask-layout
#' @export
layout_unchop <- S7::new_generic(
  "layout_unchop",
  "layout",
  function(layout, chop, ..., ptype = NULL) S7::S7_dispatch()
)

S7::method(layout_unchop, S7::class_list) <- function(
  layout,
  chop,
  ...,
  ptype = NULL
) {
  bioc_unchop(chop, ptype = ptype, indices = layout)
}

#' @rdname biocmask-layout
#' @export
layout_select <- S7::new_generic(
  "layout_select",
  "layout",
  function(layout, positions, ..., call = rlang::caller_env()) {
    S7::S7_dispatch()
  }
)

S7::method(layout_select, S7::class_any) <- function(
  layout,
  positions,
  ...,
  call = rlang::caller_env()
) {
  abort_layout_unsupported(layout, "Selecting rows", call)
}

S7::method(layout_select, S7::class_list) <- function(
  layout,
  positions,
  ...,
  call = rlang::caller_env()
) {
  Map(\(idx, pos) idx[pos], layout, positions)
}

#' @rdname biocmask-layout
#' @export
layout_from_sizes <- S7::new_generic(
  "layout_from_sizes",
  "layout",
  function(layout, sizes, ..., call = rlang::caller_env()) {
    S7::S7_dispatch()
  }
)

S7::method(layout_from_sizes, S7::class_any) <- function(
  layout,
  sizes,
  ...,
  call = rlang::caller_env()
) {
  abort_layout_unsupported(
    layout,
    "Creating an output layout from per-group sizes",
    call
  )
}

S7::method(layout_from_sizes, S7::class_list) <- function(
  layout,
  sizes,
  ...,
  call = rlang::caller_env()
) {
  sizes_to_indices(sizes)
}

# helpers for the default (list) layout -----------------------------------

recycle_chop <- function(chop, expected, name, call) {
  # size_fn <- S7::method(bioc_size, object = .subset2(chop, 1L))
  sizes <- vapply(chop, bioc_size, 1L)
  if (any(not_eq <- sizes != expected)) {
    w <- which(not_eq)
    if (any(not_one <- sizes[w] != 1L)) {
      abort_recycle_chop(chop, w[not_one], expected, sizes, name, call)
    }
    chop[w] <- map2(chop[w], expected[w], bioc_recycle)
  }
  chop
}

# reports the first offending group, and how many others failed
abort_recycle_chop <- function(chop, bad, expected, sizes, name, call) {
  g <- bad[1L]
  exp_g <- expected[g]
  msg <- if (is.null(.subset2(chop, g))) {
    "{.code {name}} returned NULL in group {g} but not in every group."
  } else if (exp_g == 1L) {
    "{.code {name}} must be size 1 in group {g}, not {sizes[g]}."
  } else {
    "{.code {name}} must be size {exp_g} or 1 in group {g}, not {sizes[g]}."
  }
  n_other <- length(bad) - 1L
  if (n_other > 0L) {
    msg <- c(msg, i = "{n_other} other group{?s} also failed.")
  }
  cli::cli_abort(msg, call = call, class = "biocmask_resolve_error")
}

sizes_to_indices <- function(sizes) {
  ends <- cumsum(sizes)
  starts <- ends - sizes
  lapply(seq_along(sizes), \(g) starts[g] + seq_len(sizes[g]))
}
