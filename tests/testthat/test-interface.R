ig <- function(..., indices) {
  new(
    "IndexGrouping",
    indices = indices,
    elementMetadata = new_DF(list(...), nrows = length(indices))
  )
}

grp_ind <- list(c(1L, 3L, 5L, 7L), c(2L, 4L, 6L, 8L))
grp <- IndexGrouping(id = 1:2, indices = grp_ind)

eval_into <- function(m, ...) {
  bm <- biocmask_manager$new(df_simple, .masks = list(default = m))
  biocmask_manager_evaluate(bm, biocmask_enquos(..., .ctx = "default"))
  m
}

# bioc_resolve -----------------------------------------------------------

test_that("bioc_resolve('group') recycles and keeps input indices", {
  x <- ig(a = list(1, 1:3), indices = list(1:2, 3:5))
  res <- bioc_resolve(x, "group")
  expect_identical(res@indices, list(1:2, 3:5))
  expect_identical(res$a, list(c(1, 1), 1:3))
})

test_that("bioc_resolve('group') errors on size mismatch", {
  x <- ig(a = list(1:2, 1:2), indices = list(1:2, 3:5))
  expect_error(bioc_resolve(x, "group"), class = "biocmask_resolve_error")
  many <- ig(a = list(1:2, 1:2, 1:2), indices = list(1:3, 4:6, 7:9))
  expect_error(bioc_resolve(many, "group"), "size 3 or 1 in group 1")
  expect_error(bioc_resolve(many, "group"), "2 other groups also failed")
  expect_error(
    bioc_resolve(ig(a = list(1:2), indices = list(1L)), 1L),
    "must be size 1 in group 1, not 2"
  )
})

test_that("bioc_resolve with integer size gives consecutive output indices", {
  x <- ig(a = list(10, 20, 30), indices = list(1:2, 3:5, integer()))
  res <- bioc_resolve(x, 1L)
  expect_identical(res@indices, list(1L, 2L, 3L))
  expect_error(
    bioc_resolve(ig(a = list(1:2), indices = list(1:2)), 1L),
    class = "biocmask_resolve_error"
  )
  # per-group sizes
  res <- bioc_resolve(ig(a = list(1, 1:2), indices = list(1L, 2L)), c(2L, 2L))
  expect_identical(res@indices, list(1:2, 3:4))
  expect_identical(res$a, list(c(1, 1), 1:2))
  expect_error(bioc_resolve(x, c(1L, 1L)), "length 1 or 3")
})

test_that("bioc_resolve('common') determines size per group at runtime", {
  x <- ig(a = list(1:3, 1), b = list(1, 1:2), indices = list(1:2, 3:4))
  res <- bioc_resolve(x, "common")
  expect_identical(res@indices, list(1:3, 4:5))
  expect_identical(res$b, list(c(1, 1, 1), 1:2))
  expect_identical(res$a, list(1:3, c(1, 1)))
  bad <- ig(a = list(1:3), b = list(1:2), indices = list(1:2))
  expect_error(bioc_resolve(bad, "common"), class = "biocmask_resolve_error")
})

test_that("bioc_resolve handles NULL results and NULL size", {
  x <- ig(a = list(NULL, NULL), indices = list(1L, 2L))
  expect_identical(bioc_resolve(x, 1L)$a, list(NULL, NULL))
  part <- ig(a = list(NULL, 1), indices = list(1L, 2L))
  expect_error(bioc_resolve(part, 1L), "returned NULL")
  expect_identical(bioc_resolve(part, NULL), part)
})

# bioc_columns -----------------------------------------------------------

test_that("bioc_columns unchops to output locations", {
  x <- ig(a = list(c(1, 3), c(2, 4)), gone = list(NULL, NULL),
          indices = list(c(1L, 3L), c(2L, 4L)))
  cols <- bioc_columns(bioc_resolve(x, "group"))
  expect_identical(cols, list(a = c(1, 2, 3, 4), gone = NULL))
})

test_that("bioc_columns falls back to ptypes with zero groups", {
  x <- ig(a = list(), indices = list())
  expect_identical(bioc_columns(x, list(a = 1L))$a, integer())
  expect_null(bioc_columns(x)$a)
})

# chops_to_loc -----------------------------------------------------------

test_that("chops_to_loc logical keeps original order and combines with &", {
  x <- ig(
    a = list(c(TRUE, TRUE, NA, TRUE), c(TRUE, FALSE, TRUE, TRUE)),
    b = list(c(TRUE, FALSE, TRUE, TRUE), c(TRUE, TRUE, TRUE, TRUE)),
    indices = grp_ind
  )
  loc <- chops_to_loc(x, "logical")
  expect_identical(loc$loc, c(1L, 2L, 6L, 7L, 8L))
  # group 1 kept rows 1, 7 -> output positions 1, 4
  expect_identical(loc$indices, list(c(1L, 4L), c(2L, 3L, 5L)))
  expect_error(
    chops_to_loc(ig(a = list(1), indices = list(1L)), "logical"),
    "must be a logical"
  )
})

test_that("chops_to_loc integer follows slice semantics", {
  x <- ig(a = list(c(1L, 9L, NA), -1L), b = list(4, NULL), indices = grp_ind)
  loc <- chops_to_loc(x, "integer")
  expect_identical(loc$loc, c(1L, 7L, 4L, 6L, 8L))
  expect_identical(loc$indices, list(1:2, 3:5))
  expect_error(
    chops_to_loc(ig(a = list(c(1L, -2L)), indices = list(1:3)), "integer"),
    "mix positive and negative"
  )
  orig <- chops_to_loc(x, "integer", order = "original")
  expect_identical(orig$loc, c(1L, 4L, 6L, 7L, 8L))
})

# class generics ---------------------------------------------------------

test_that("bioc_assign adds, replaces and removes columns", {
  values <- list(a = 1:2, x = NULL)
  df <- data.frame(x = 1:2, y = 3:4)
  expect_identical(bioc_assign(df, values), data.frame(y = 3:4, a = 1:2))
  expect_identical(
    bioc_assign(list(x = 1, y = 2), list(y = 3, x = NULL)),
    list(y = 3)
  )
  DF <- bioc_assign(S4Vectors::DataFrame(x = 1:2, y = 3:4), values)
  expect_identical(names(DF), c("y", "a"))
})

test_that("bioc_construct builds the template's class with keys first", {
  keys <- list(g = c("a", "b"))
  values <- list(n = 1:2, drop = NULL, g = c("A", "B"))
  expect_identical(
    bioc_construct(data.frame(z = 1), list(n = 1:2), keys),
    data.frame(g = c("a", "b"), n = 1:2)
  )
  # values override same-named keys
  expect_identical(
    bioc_construct(list(), values, keys),
    list(n = 1:2, g = c("A", "B"))
  )
  tbl <- bioc_construct(tibble::tibble(z = 1), list(n = 1:2), keys)
  expect_s3_class(tbl, "tbl_df")
  DF <- bioc_construct(df_simple, list(n = 1:2), S4Vectors::DataFrame(keys))
  expect_s4_class(DF, "DFrame")
  expect_identical(DF$g, keys$g)
})

# mask-level helpers -----------------------------------------------------

test_that("get_chops names columns and normalises ungrouped indices", {
  m <- biocmask$new(df_simple)
  chops <- m$get_chops(c("signal", "group"))
  expect_identical(names(mcols(chops)), c("signal", "group"))
  expect_identical(chops@indices, list(1:8))
})

test_that("biocmask_modify reconstructs a mutate in original order", {
  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, centered = signal - mean(signal), signal = NULL)
  out <- biocmask_modify(df_simple, m)
  expect_s4_class(out, "DFrame")
  expect_false("signal" %in% names(out))
  expected <- df_simple$signal -
    ave(df_simple$signal, rep(1:2, 4))
  expect_equal(out$centered, expected)
})

test_that("biocmask_subset reconstructs filter and slice", {
  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, keep = signal > mean(signal))
  out <- biocmask_subset(df_simple, m, "keep")
  expect_identical(rownames(out), c("row_3", "row_4", "row_5", "row_8"))

  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, i = n())
  out <- biocmask_subset(df_simple, m, "i", type = "integer")
  expect_identical(rownames(out), c("row_7", "row_8"))
})

test_that("biocmask_construct reconstructs summarise and reframe", {
  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, total = sum(signal))
  out <- biocmask_construct(df_simple, m)
  expect_identical(names(out), c("id", "total"))
  expect_identical(out$id, 1:2)
  expect_identical(out$total, c(14L + 80L + 92L + 58L, 51L + 90L + 24L + 93L))

  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, r = range(signal))
  out <- biocmask_construct(df_simple, m, size = "common")
  expect_identical(out$id, c(1L, 1L, 2L, 2L))
  expect_identical(out$r, c(14L, 92L, 24L, 93L))

  expect_error(
    biocmask_construct(df_simple, m, size = 1L),
    class = "biocmask_resolve_error"
  )
})

test_that("biocmask_construct keys = TRUE/FALSE and name clashes", {
  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, total = sum(signal))
  expect_identical(names(biocmask_construct(df_simple, m, keys = FALSE)), "total")
  expect_error(biocmask_construct(df_simple, m, keys = NULL), "TRUE` or `FALSE")

  # a requested binding with a key's name replaces the key
  m <- biocmask$new(df_simple, .indices = grp)
  eval_into(m, id = cur_group_id() * 10L, total = sum(signal))
  out <- biocmask_construct(df_simple, m)
  expect_identical(names(out), c("id", "total"))
  expect_identical(out$id, c(10L, 20L))

  # ungrouped masks have no keys and a single group
  m <- biocmask$new(df_simple)
  eval_into(m, total = sum(signal))
  out <- biocmask_construct(df_simple, m)
  expect_identical(names(out), "total")
  expect_identical(out$total, sum(df_simple$signal))
})

test_that("masks require an IndexGrouping and expose its keys", {
  expect_error(
    biocmask$new(df_simple, .indices = grp_ind),
    class = "rlang_error",
    regexp = "IndexGrouping"
  )
  m <- biocmask$new(df_simple, .indices = grp)
  expect_identical(m$group_keys, S4Vectors::mcols(grp))
  info <- m$environments@env_current_group_info
  expect_identical(info[["biocmask:::group:::keys"]], S4Vectors::mcols(grp))
  # the layout, not the IndexGrouping, is used for chopping
  expect_identical(info[[".indices"]], grp_ind)

  ungrouped <- biocmask$new(df_simple)
  expect_identical(dim(ungrouped$group_keys), c(1L, 0L))
})

test_that("manager eval with bind = FALSE returns unbound chops", {
  bm <- df_simple_grouped_mask()
  quos <- test_quos(signal > 50, signal < 90)
  res <- biocmask_manager_evaluate(bm, quos, bind = FALSE)
  expect_named(res, "default")
  expect_length(bm$ctx_mask$added, 0L)
  loc <- chops_to_loc(bioc_resolve(res$default, "group"))
  expect_identical(loc$loc, c(2L, 3L, 7L))
})
