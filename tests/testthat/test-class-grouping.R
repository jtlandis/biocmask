test_that("IndexGrouping constructor without keys", {
  g <- IndexGrouping(indices = list(1:2, 3:4))
  expect_s4_class(g, "IndexGrouping")
  expect_identical(length(g), 2L)
  expect_identical(as.list(g), list(1:2, 3:4))
  expect_identical(ncol(S4Vectors::mcols(g)), 0L)
  expect_identical(nrow(S4Vectors::mcols(g)), 2L)

  empty <- IndexGrouping()
  expect_identical(length(empty), 0L)
})

test_that("IndexGrouping constructor with keys drops NULL entries", {
  g <- IndexGrouping(key = c("a", "b"), other = NULL, indices = list(1:2, 3:4))
  expect_identical(names(S4Vectors::mcols(g)), "key")
  expect_identical(g$key, c("a", "b"))
  expect_null(g$missing)
  expect_identical(.DollarNames.IndexGrouping(g, "k"), "key")
  expect_identical(.DollarNames.IndexGrouping(g, "zzz"), character())
})

test_that("IndexGrouping subsets keys and indices in parallel", {
  g <- IndexGrouping(key = c("a", "b"), indices = list(1:2, 3:4))
  sub <- g[2]
  expect_s4_class(sub, "IndexGrouping")
  expect_identical(as.list(sub), list(3:4))
  expect_identical(sub$key, "b")
  expect_identical(parallel_slot_names(g), c("indices", "elementMetadata"))
})

test_that("IndexGrouping coerces to List", {
  g <- IndexGrouping(key = c("a", "b"), indices = list(1:2, 3:4))
  l <- as(g, "List")
  expect_s4_class(l, "SimpleIntegerList")
  expect_identical(as.list(l), list(1:2, 3:4))
  expect_identical(S4Vectors::mcols(l)$key, c("a", "b"))
})

test_that("as_index_grouping groups atomic vectors", {
  ig <- as_index_grouping(c("b", "a", "b", "c"))
  expect_s4_class(ig, "IndexGrouping")
  expect_identical(as.list(ig), list(c(1L, 3L), 2L, 4L))
  expect_identical(S4Vectors::mcols(ig)[[1]], c("b", "a", "c"))
  expect_null(rownames(S4Vectors::mcols(ig)))

  # setAs method delegates to as_index_grouping
  expect_identical(as(c("b", "a", "b", "c"), "IndexGrouping"), ig)
})

test_that("as_index_grouping groups data.frame-like objects", {
  ig <- as_index_grouping(df_simple[, c("condition", "group")])
  expect_identical(length(ig), 4L)
  expect_identical(names(S4Vectors::mcols(ig)), c("condition", "group"))
  expect_identical(
    as.list(ig),
    list(c(1L, 4L), c(2L, 3L), c(5L, 7L, 8L), 6L)
  )
  # every row appears exactly once
  expect_identical(sort(unlist(as.list(ig))), seq_len(nrow(df_simple)))
})

test_that("IndexGrouping show method", {
  g <- IndexGrouping(key = c("a", "b"), indices = list(1:2, 3:4))
  expect_output(show(g), "IndexGrouping with 2 groups and 1 keys")
  expect_output(
    show(IndexGrouping(indices = list(1L))),
    "IndexGrouping with 1 groups and 0 keys"
  )
})

test_that("expand.grid accepts NULL to mark ungrouped dimensions", {
  r <- as_index_grouping(c("a", "b", "a"))
  c2 <- as_index_grouping(c("x", "y"))
  both <- expand.grid(rows = r, cols = c2)
  expect_s4_class(both, "IndexGrouping")
  expect_length(both, 4L)

  one <- expand.grid(rows = r, cols = NULL)
  expect_s4_class(one, "IndexGrouping")
  expect_length(one, 2L)
  expect_identical(names(one@indices), "rows")
  expect_identical(one@indices@nDims, 2L)

  # calls without any IndexGrouping keep base behaviour
  expect_identical(expand.grid(NULL, NULL), base::expand.grid(NULL, NULL))
  expect_identical(
    expand.grid(x = 1:2, y = c("a", "b")),
    base::expand.grid(x = 1:2, y = c("a", "b"))
  )
})
