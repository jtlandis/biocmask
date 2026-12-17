# A minimal 2D layout, modelled on plyxp's assay grouping: groups are the
# cells of (row groups) x (col groups), with row groups varying fastest.
grid_layout <- S7::new_class(
  "grid_layout",
  properties = list(rows = S7::class_list, cols = S7::class_list),
  package = NULL
)

grid_cell <- function(layout, g) {
  n_r <- length(layout@rows)
  list(r = (g - 1L) %% n_r + 1L, c = (g - 1L) %/% n_r + 1L)
}

grid_dims <- function(layout) {
  g <- seq_len(bioc_size(layout))
  cell <- grid_cell(layout, g)
  cbind(
    nrow = lengths(layout@rows)[cell$r],
    ncol = lengths(layout@cols)[cell$c]
  )
}

S7::method(bioc_size, grid_layout) <- function(x, ...) {
  length(x@rows) * length(x@cols)
}

# layouts are a parallel slot of IndexGrouping, so NROW() must be the number
# of groups
registerS3method(
  "length",
  "grid_layout",
  function(x) length(x@rows) * length(x@cols),
  envir = baseenv()
)

S7::method(layout_chop, grid_layout) <- function(layout, x, ...) {
  lapply(seq_len(bioc_size(layout)), function(g) {
    cell <- grid_cell(layout, g)
    x[layout@rows[[cell$r]], layout@cols[[cell$c]], drop = FALSE]
  })
}

S7::method(layout_group_sizes, grid_layout) <- function(layout, ...) {
  dims <- grid_dims(layout)
  as.integer(dims[, "nrow"] * dims[, "ncol"])
}

S7::method(layout_recycle, grid_layout) <- function(
  layout,
  chop,
  ...,
  name = "",
  call = rlang::caller_env()
) {
  dims <- grid_dims(layout)
  for (g in seq_along(chop)) {
    value <- chop[[g]]
    expected <- dims[g, ]
    if (identical(as.integer(dim(value)), as.integer(expected))) {
      next
    }
    if (length(value) == 1L) {
      chop[[g]] <- matrix(value, expected[1], expected[2])
      next
    }
    cli::cli_abort(
      "{.code {name}} must be a {expected[1]}x{expected[2]} matrix in group {g}.",
      call = call,
      class = "biocmask_resolve_error"
    )
  }
  chop
}

S7::method(layout_unchop, grid_layout) <- function(layout, chop, ..., ptype = NULL) {
  out <- matrix(
    vctrs::vec_ptype(chop[[1]][0]),
    nrow = max(unlist(layout@rows)),
    ncol = max(unlist(layout@cols))
  )
  for (g in seq_along(chop)) {
    cell <- grid_cell(layout, g)
    out[layout@rows[[cell$r]], layout@cols[[cell$c]]] <- chop[[g]]
  }
  out
}

counts <- matrix(1:12, nrow = 4, ncol = 3)
# rows grouped into {1, 3} and {2, 4}; columns ungrouped
grid <- grid_layout(rows = list(c(1L, 3L), c(2L, 4L)), cols = list(1:3))

grid_mask <- function() {
  grouping <- new(
    "IndexGrouping",
    indices = grid,
    elementMetadata = S4Vectors::DataFrame(row_group = c("odd", "even"))
  )
  m <- biocmask$new(list(counts = counts), .indices = grouping)
  bm <- biocmask_manager$new(counts, .masks = list(assays = m))
  list(mask = m, manager = bm)
}

grid_eval <- function(x, ...) {
  biocmask_manager_evaluate(
    x$manager,
    biocmask_enquos(..., .ctx = "assays")
  )
  x$mask
}

# IndexGrouping ----------------------------------------------------------

test_that("IndexGrouping accepts non-list layouts", {
  g <- new(
    "IndexGrouping",
    indices = grid,
    elementMetadata = S4Vectors::make_zero_col_DFrame(2L)
  )
  expect_s4_class(g, "IndexGrouping")
  expect_identical(length(g), 2L)
  expect_error(as.list(g), "grid_layout")
  expect_error(as(g, "List"), "grid_layout")
  # default constructor still uses lists
  expect_identical(as.list(IndexGrouping(indices = list(1:2))), list(1:2))
})

test_that("IndexGrouping validates the layout against mcols", {
  expect_error(
    new(
      "IndexGrouping",
      indices = grid,
      elementMetadata = S4Vectors::make_zero_col_DFrame(3L)
    ),
    "not parallel"
  )
  expect_error(
    IndexGrouping(key = 1:3, indices = list(1L, 2L)),
    "not parallel"
  )
})

# default list layout ----------------------------------------------------

test_that("list layout methods implement the default behaviour", {
  lay <- list(c(1L, 3L), c(2L, 4L))
  expect_identical(layout_chop(lay, letters[1:4]), list(c("a", "c"), c("b", "d")))
  expect_identical(layout_group_sizes(lay), c(2L, 2L))
  expect_identical(layout_unchop(lay, list(c(1, 3), c(2, 4))), c(1, 2, 3, 4))
  expect_identical(layout_select(lay, list(2L, integer())), list(3L, integer()))
  expect_identical(layout_from_sizes(lay, c(1L, 0L, 2L)), list(1L, integer(), 2:3))
  expect_error(
    layout_recycle(lay, list(1:3, 1), name = "x"),
    class = "biocmask_resolve_error"
  )
})

test_that("optional generics error informatively for unsupported layouts", {
  expect_error(layout_select(grid, list()), class = "biocmask_layout_unsupported")
  expect_error(layout_from_sizes(grid, 1:2), class = "biocmask_layout_unsupported")
})

# 2D layout through the mask --------------------------------------------

test_that("a mask chops and sizes groups through a custom layout", {
  x <- grid_mask()
  m <- grid_eval(x, nn = n(), first = counts[1, 1])
  chops <- m$get_chops(c("counts", "nn", "first"))
  expect_identical(chops@indices, grid)
  expect_identical(chops$counts[[1]], counts[c(1, 3), , drop = FALSE])
  expect_identical(unlist(chops$nn), c(6L, 6L))
  expect_identical(unlist(chops$first), c(1L, 2L))
})

test_that("mutate-like reconstruction unchops through the layout", {
  x <- grid_mask()
  m <- grid_eval(x, doubled = counts * 2L, centered = counts - mean(counts))
  res <- bioc_resolve(m$get_chops(c("doubled", "centered")), "group")
  cols <- bioc_columns(res)
  expect_identical(cols$doubled, counts * 2L)
  expected <- counts
  expected[c(1, 3), ] <- counts[c(1, 3), ] - mean(counts[c(1, 3), ])
  expected[c(2, 4), ] <- counts[c(2, 4), ] - mean(counts[c(2, 4), ])
  expect_equal(cols$centered, expected)
  # the mask's own unchop uses the layout too
  expect_identical(m$unchop("doubled"), counts * 2L)
})

test_that("group contract recycles scalars using the layout's rules", {
  x <- grid_mask()
  m <- grid_eval(x, avg = mean(counts), bad = 1:2)
  res <- bioc_resolve(m$get_chops("avg"), "group")
  expect_equal(
    bioc_columns(res)$avg,
    matrix(c(6, 7, 6, 7), 4, 3)
  )
  expect_error(
    bioc_resolve(m$get_chops("bad"), "group"),
    "must be a 2x3 matrix in group 1"
  )
})

test_that("summarise-like reconstruction uses a target layout", {
  x <- grid_mask()
  m <- grid_eval(x, total = matrix(colSums(counts), nrow = 1L))
  # each row group collapses to a single output row
  target <- grid_layout(rows = list(1L, 2L), cols = list(1:3))
  res <- bioc_resolve(m$get_chops("total"), size = target)
  expect_identical(res@indices, target)
  expect_identical(
    bioc_columns(res)$total,
    rbind(colSums(counts[c(1, 3), ]), colSums(counts[c(2, 4), ]))
  )
  # results that don't fit the target are rejected
  m <- grid_eval(x, wrong = colSums(counts))
  expect_error(
    bioc_resolve(m$get_chops("wrong"), size = target),
    class = "biocmask_resolve_error"
  )
  # target must have the same number of groups
  expect_error(
    bioc_resolve(m$get_chops("total"), size = grid_layout(rows = list(1L), cols = list(1:3))),
    "1 group, but the chops have 2"
  )
})

test_that("per-group size contracts need layout_from_sizes()", {
  x <- grid_mask()
  m <- grid_eval(x, total = sum(counts))
  expect_error(
    bioc_resolve(m$get_chops("total"), size = 1L),
    class = "biocmask_layout_unsupported"
  )
  expect_error(
    chops_to_loc(bioc_resolve(m$get_chops("total"), NULL), "integer"),
    class = "biocmask_layout_unsupported"
  )
})
