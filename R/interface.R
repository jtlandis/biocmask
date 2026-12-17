#' @include class-grouping.R layout.R
NULL

# Reconstruction interface ------------------------------------------------
#
# Rebuilding an object from a mask is split into class-agnostic and
# class-specific layers:
#
#   0. layout generics  - (layout.R) how a mask's `.indices` splits data and
#                         places results back. Lists of integers by default.
#   1. bioc_resolve()   - validate/recycle chops against a size contract and
#                         compute where each group lands in the output.
#   1b. chops_to_loc()  - turn logical/integer chops into row locations.
#   2. bioc_assign()    - (class generic) add/replace/remove columns.
#      bioc_slice()     - (class generic, exists) subset rows.
#      bioc_construct() - (class generic) build a new object from columns.
#   3. biocmask_modify() / biocmask_subset() / biocmask_construct()
#                       - thin single-mask helpers composing the above.

# Layer 1 -----------------------------------------------------------------

#' @title Resolve chops under a size contract
#' @description
#' Chops are lists holding one evaluated result per group. `bioc_resolve()`
#' validates each group's result against a target layout, recycles results
#' where the layout allows it, and records where every group lands in the
#' reconstructed output.
#'
#' Validation and placement are delegated to the layout generics (see
#' [biocmask-layout]), so non-list layouts such as 2D groupings are
#' supported when they implement those generics.
#'
#' @param chops an `IndexGrouping` whose `@indices` are the input layout
#' and whose `mcols()` are named list-columns of chops, such as the
#' output of `biocmask$get_chops()` or `biocmask_manager$eval(bind = FALSE)`.
#' @param size the size contract, which determines the target (output) layout:
#'  * `"group"`: the target is the input layout. Results must match each
#'    group's size (size-1 results are recycled for list layouts), and
#'    original order is restored on unchop. Used by `mutate()` and `filter()`.
#'  * an integer vector of length 1 or one per group: fixed expected sizes.
#'    `1L` is the `summarise()` contract. The target is
#'    `layout_from_sizes(<input layout>, size)`, i.e. consecutive ranges in
#'    group order for list layouts.
#'  * `"common"`: the expected size of each group is the common size of all
#'    results within that group, determined at runtime. Used by `reframe()`.
#'    The target is created with [layout_from_sizes()].
#'  * a layout object: used directly as the target. Its [bioc_size()] must
#'    equal the number of groups. This is how layouts that cannot be described
#'    by one size per group (e.g. 2D summaries) declare their output shape.
#'  * `NULL`: no contract. Chops are returned untouched. Used by `slice()`.
#' @param call the execution environment for error reporting
#' @return an `IndexGrouping` where `@indices` is the target layout and
#' `mcols()` hold the checked and recycled chops. Columns whose results are
#' `NULL` for every group are kept as all-`NULL` chops, which
#' [bioc_columns()] reports as `NULL` (i.e. removal).
#' @seealso [bioc_columns()], [chops_to_loc()], [biocmask-layout]
#' @export
bioc_resolve <- function(chops, size = "group", call = rlang::caller_env()) {
  if (is.null(size)) {
    return(chops)
  }
  layout <- chops@indices
  n_groups <- bioc_size(layout)
  cols <- S4Vectors::mcols(chops, use.names = FALSE)@listData
  if (is.null(names(cols))) {
    names(cols) <- character(length(cols))
  }
  null_cols <- vapply(cols, is_null_chop, logical(1))

  target <- resolve_target_layout(
    size = size,
    layout = layout,
    cols = cols[!null_cols],
    n_groups = n_groups,
    call = call
  )

  for (k in which(!null_cols)) {
    cols[[k]] <- layout_recycle(
      target,
      cols[[k]],
      name = names(cols)[k],
      call = call
    )
  }

  new(
    "IndexGrouping",
    indices = target,
    elementMetadata = new_DF(cols, nrows = n_groups)
  )
}

is_null_chop <- function(chop) {
  length(chop) > 0L && all(vapply(chop, is.null, logical(1)))
}

resolve_target_layout <- function(size, layout, cols, n_groups, call) {
  if (is.character(size)) {
    size <- rlang::arg_match0(
      size,
      c("group", "common"),
      arg_nm = "size",
      error_call = call
    )
    if (identical(size, "group")) {
      return(layout)
    }
    sizes <- common_group_sizes(cols, n_groups, call)
    return(layout_from_sizes(layout, sizes, call = call))
  }
  if (is.numeric(size)) {
    if (anyNA(size) || any(size < 0)) {
      cli::cli_abort(
        "{.arg size} must be non-negative integers.",
        call = call
      )
    }
    if (!length(size) %in% c(1L, n_groups)) {
      cli::cli_abort(
        "{.arg size} must be length 1 or {n_groups} (the number of groups), not {length(size)}.",
        call = call
      )
    }
    sizes <- rep_len(as.integer(size), n_groups)
    return(layout_from_sizes(layout, sizes, call = call))
  }
  # a target layout
  target_groups <- bioc_size(size)
  if (target_groups != n_groups) {
    cli::cli_abort(
      "Target layout has {target_groups} group{?s}, but the chops have {n_groups}.",
      call = call
    )
  }
  size
}

common_group_sizes <- function(cols, n_groups, call) {
  sizes <- integer(n_groups)
  for (g in seq_len(n_groups)) {
    dots <- lapply(cols, .subset2, g)
    sizes[g] <- tryCatch(
      bioc_size_common_list(dots),
      error = function(cnd) {
        cli::cli_abort(
          c(
            "Results in group {g} do not have a common size.",
            i = "Sizes: {.val {vapply(dots, bioc_size, integer(1))}}",
            i = "Names: {.val {names(cols)}}"
          ),
          call = call,
          class = "biocmask_resolve_error",
          parent = cnd
        )
      }
    )
  }
  sizes
}

#' @title Unchop resolved results into columns
#' @description
#' Converts the output of [bioc_resolve()] into a named list of combined
#' results, placing each group's result as its layout describes (see
#' [layout_unchop()]).
#' @param resolved output of [bioc_resolve()]
#' @param ptypes optional named list of prototypes, used when there are no
#' groups and thus no results to infer a type from. `biocmask$ptype` is a
#' suitable value.
#' @return a named list. Elements are `NULL` for results that were `NULL` in
#' every group, indicating the column should be removed.
#' @export
bioc_columns <- function(resolved, ptypes = NULL) {
  layout <- resolved@indices
  cols <- S4Vectors::mcols(resolved, use.names = FALSE)@listData
  out <- vector("list", length(cols))
  names(out) <- names(cols)
  for (k in seq_along(cols)) {
    chop <- cols[[k]]
    nm <- names(cols)[k]
    if (is_null_chop(chop)) {
      next
    }
    if (length(chop) == 0L) {
      ptype <- if (!is.null(nm)) ptypes[[nm]]
      if (!is.null(ptype)) {
        out[[k]] <- bioc_slice(ptype, 0L)
      }
      next
    }
    out[k] <- list(layout_unchop(layout, chop))
  }
  out
}

# Layer 1b ----------------------------------------------------------------

#' @title Convert chops into row locations
#' @description
#' For subsetting verbs, the evaluated results describe *which* rows to keep
#' rather than new data. `chops_to_loc()` maps group-local results back to
#' locations of the original object via [layout_select()], so only layouts
#' implementing that generic are supported.
#'
#' * `type = "logical"` (`filter()`): every result must be a logical vector of
#'   its group's size. Columns are combined with `&` and `NA` is treated as
#'   `FALSE`.
#' * `type = "integer"` (`slice()`): each group's results are concatenated
#'   across columns. Positive values select, negative values drop, values
#'   beyond the group size, zeros, and `NA` are ignored. Positive and negative
#'   values may not be mixed within a group.
#'
#' @param chops an `IndexGrouping`, typically from [bioc_resolve()].
#' @param type either `"logical"` or `"integer"`
#' @param order the order of the output. `"original"` keeps the original row
#' order (`filter()` semantics), `"group"` orders rows by group
#' (`slice()` semantics). Defaults depend on `type`.
#' @param call the execution environment for error reporting
#' @return a list with:
#'  * `loc`: integer locations into the original object, suitable for
#'    [bioc_slice()].
#'  * `indices`: list of the new group indices, relative to the subsetted
#'    output, so grouping can be preserved without regrouping.
#' @export
chops_to_loc <- function(
  chops,
  type = c("logical", "integer"),
  order = switch(type, logical = "original", integer = "group"),
  call = rlang::caller_env()
) {
  type <- rlang::arg_match(type, error_call = call)
  order <- rlang::arg_match0(order, c("original", "group"), error_call = call)
  layout <- chops@indices
  group_sizes <- layout_group_sizes(layout)
  cols <- S4Vectors::mcols(chops, use.names = FALSE)@listData
  positions <- switch(
    type,
    logical = select_logical(cols, group_sizes, call),
    integer = select_integer(cols, group_sizes, call)
  )
  selected <- layout_select(layout, positions, call = call)
  sizes <- lengths(selected)
  flat <- as.integer(unlist(selected, use.names = FALSE))
  if (identical(order, "original")) {
    loc <- sort(flat)
    new_indices <- split_by_sizes(match(flat, loc), sizes)
  } else {
    loc <- flat
    new_indices <- sizes_to_indices(sizes)
  }
  list(loc = loc, indices = new_indices)
}

split_by_sizes <- function(x, sizes) {
  ends <- cumsum(sizes)
  lapply(seq_along(sizes), \(g) x[(ends[g] - sizes[g]) + seq_len(sizes[g])])
}

# returns group-local positions to keep
select_logical <- function(cols, group_sizes, call) {
  nms <- names(cols)
  lapply(seq_along(group_sizes), function(g) {
    n <- group_sizes[g]
    keep <- rep_len(TRUE, n)
    for (k in seq_along(cols)) {
      value <- .subset2(cols[[k]], g)
      if (!is.logical(value)) {
        cli::cli_abort(
          "{.code {nms[k]}} must be a logical vector in group {g}, not {.obj_type_friendly {value}}.",
          call = call,
          class = "biocmask_resolve_error"
        )
      }
      if (length(value) != n) {
        cli::cli_abort(
          c(
            "{.code {nms[k]}} must be size {n} in group {g}, not {length(value)}.",
            i = "Did you forget to call {.fn bioc_resolve} with {.code size = \"group\"}?"
          ),
          call = call,
          class = "biocmask_resolve_error"
        )
      }
      keep <- keep & !is.na(value) & value
    }
    which(keep)
  })
}

# returns group-local positions to keep
select_integer <- function(cols, group_sizes, call) {
  nms <- names(cols)
  lapply(seq_along(group_sizes), function(g) {
    n <- group_sizes[g]
    i <- lapply(cols, .subset2, g)
    bad <- !vapply(i, \(x) is.null(x) || is.numeric(x), logical(1))
    if (any(bad)) {
      cli::cli_abort(
        "{.code {nms[bad][1]}} must be an integer vector in group {g}.",
        call = call,
        class = "biocmask_resolve_error"
      )
    }
    i <- as.integer(unlist(i, use.names = FALSE))
    i <- i[!is.na(i) & i != 0L]
    if (!length(i)) {
      return(integer())
    }
    if (all(i > 0L)) {
      i[i <= n]
    } else if (all(i < 0L)) {
      seq_len(n)[i]
    } else {
      cli::cli_abort(
        "Can't mix positive and negative indices in group {g}.",
        call = call,
        class = "biocmask_resolve_error"
      )
    }
  })
}

# Layer 2 -----------------------------------------------------------------

#' @title Assign columns into an object
#' @description
#' Class generic for "modify" verbs such as `mutate()`. Adds or replaces
#' columns of `into` with `values`. A `NULL` value removes the column.
#' @param into the template object
#' @param values a named list of columns, each the size of `into`
#' @param ... unused
#' @return an object of the same class as `into`
#' @export
bioc_assign <- S7::new_generic(
  "bioc_assign",
  "into",
  function(into, values, ...) S7::S7_dispatch()
)

assign_by_name <- function(into, values, ...) {
  for (nm in names(values)) {
    into[[nm]] <- values[[nm]]
  }
  into
}

S7::method(bioc_assign, S7::class_list) <- assign_by_name
S7::method(bioc_assign, class_df) <- assign_by_name
S7::method(bioc_assign, class_DF) <- assign_by_name

#' @title Construct a new object from columns
#' @description
#' Class generic for "construct" verbs such as `summarise()` and `reframe()`.
#' `ptype` only determines the class of the output. `keys` are prepended to
#' `values`; a value with the same name as a key replaces it.
#' @param ptype the template object
#' @param values a named list of columns of a common size. `NULL` elements
#' are dropped.
#' @param keys optional named list (or data frame) of columns, typically group
#' keys already expanded to the output size.
#' @param ... unused
#' @return an object of the same class as `ptype`
#' @export
bioc_construct <- S7::new_generic(
  "bioc_construct",
  "ptype",
  function(ptype, values, keys = NULL, ...) S7::S7_dispatch()
)

construct_columns <- function(values, keys) {
  cols <- c(as_column_list(keys), values)
  cols <- cols[!vapply(cols, is.null, logical(1))]
  cols[!duplicated(names(cols), fromLast = TRUE)]
}

as_column_list <- function(x) {
  if (is.null(x)) {
    list()
  } else if (methods::is(x, "DataFrame")) {
    x@listData
  } else {
    as.list(x)
  }
}

S7::method(bioc_construct, S7::class_list) <- function(
  ptype,
  values,
  keys = NULL,
  ...
) {
  construct_columns(values, keys)
}

S7::method(bioc_construct, class_df) <- function(
  ptype,
  values,
  keys = NULL,
  ...
) {
  cols <- construct_columns(values, keys)
  out <- vctrs::new_data_frame(cols, n = bioc_size_common_list(cols))
  vctrs::vec_restore(out, bioc_slice(ptype, 0L))
}

S7::method(bioc_construct, class_DF) <- function(
  ptype,
  values,
  keys = NULL,
  ...
) {
  cols <- construct_columns(values, keys)
  new_DF(cols, nrows = bioc_size_common_list(cols))
}

# Layer 3 -----------------------------------------------------------------

#' @title Reconstruct objects from a biocmask
#' @description
#' Thin helpers composing [bioc_resolve()], [bioc_columns()],
#' [chops_to_loc()] and the class generics for single-mask objects.
#'
#' * `biocmask_modify()`: mutate-like. Results are group-sized and assigned
#'   into `into` with [bioc_assign()].
#' * `biocmask_subset()`: filter/slice-like. Results are row selectors and
#'   `into` is subset with [bioc_slice()]. The output's new group indices are
#'   not returned; call [chops_to_loc()] directly if you need them.
#' * `biocmask_construct()`: summarise/reframe-like. A new object of `into`'s
#'   class is built with [bioc_construct()].
#'
#' @param into the template object, typically the data the mask was built from
#' @param mask a `biocmask` R6 object
#' @param names names of bound results to collect. Defaults to the names
#' added to the mask.
#' @param chops for `biocmask_subset()`, an IndexGrouping of unbound results,
#' e.g. from `biocmask_manager$eval(bind = FALSE)`. Defaults to the chops of
#' `names` in `mask`.
#' @param type,order passed to [chops_to_loc()]
#' @param size the size contract passed to [bioc_resolve()]
#' @param keys if `TRUE` (default), the mask's group keys
#' (`mask$group_keys`) are expanded to the output size and prepended to the
#' results. Keys sharing a name with one of `names` are omitted, since that
#' name was explicitly requested as a new binding.
#' @param call the execution environment for error reporting
#' @name biocmask-reconstruct
NULL

#' @rdname biocmask-reconstruct
#' @export
biocmask_modify <- function(
  into,
  mask,
  names = mask$added,
  call = rlang::caller_env()
) {
  resolved <- bioc_resolve(mask$get_chops(names), size = "group", call = call)
  bioc_assign(into, bioc_columns(resolved, mask$ptype))
}

#' @rdname biocmask-reconstruct
#' @export
biocmask_subset <- function(
  into,
  mask,
  names = mask$added,
  chops = mask$get_chops(names),
  type = c("logical", "integer"),
  order = switch(type, logical = "original", integer = "group"),
  call = rlang::caller_env()
) {
  type <- rlang::arg_match(type, error_call = call)
  size <- switch(type, logical = "group", integer = NULL)
  resolved <- bioc_resolve(chops, size = size, call = call)
  loc <- chops_to_loc(resolved, type = type, order = order, call = call)
  bioc_slice(into, loc$loc)
}

#' @rdname biocmask-reconstruct
#' @export
biocmask_construct <- function(
  into,
  mask,
  names = mask$added,
  size = 1L,
  keys = TRUE,
  call = rlang::caller_env()
) {
  if (!rlang::is_bool(keys)) {
    cli::cli_abort("{.arg keys} must be `TRUE` or `FALSE`.", call = call)
  }
  resolved <- bioc_resolve(mask$get_chops(names), size = size, call = call)
  values <- bioc_columns(resolved, mask$ptype)
  key_cols <- NULL
  if (keys) {
    key_cols <- as_column_list(mask$group_keys)
    key_cols <- key_cols[!names(key_cols) %in% names]
    rows <- rep(
      seq_len(bioc_size(resolved@indices)),
      layout_group_sizes(resolved@indices)
    )
    key_cols <- lapply(key_cols, bioc_slice, i = rows)
  }
  bioc_construct(into, values, keys = key_cols)
}
