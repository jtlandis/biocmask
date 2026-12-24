# Lazy code within masks never needs the parent of their top environment.
# See ?`biocmask-scoping`.

test_that("masks work with an empty top parent outside of evaluation", {
  m <- biocmask$new(df_simple, .indices = IndexGrouping(layout = list(1:4, 5:8)))
  expect_identical(
    parent.env(biocmask:::priv_impl(m, ".top_env")),
    rlang::empty_env()
  )
  chops <- m$get_chops(c("signal", "group"))
  expect_identical(chops@layout, list(1:4, 5:8))
  expect_identical(m$pull("signal")$signal, df_simple$signal)
})

test_that("bindings first read after evaluation still work", {
  bm <- df_simple_mask()
  biocmask_manager_evaluate(bm, test_quos(x = 1L))
  # `signal` was never forced during evaluation, and the top parents are
  # restored to empty on exit
  chops <- bm$masks$default$get_chops("signal")
  expect_identical(S4Vectors::mcols(chops)$signal, list(df_simple$signal))
})

test_that("top parents are restored after evaluation, even on error", {
  bm <- df_simple_mask()
  tops <- function() {
    lapply(bm$masks, \(m) parent.env(biocmask:::priv_impl(m, ".top_env")))
  }
  before <- tops()
  biocmask_manager_evaluate(bm, test_quos(x = signal + 1L))
  expect_identical(tops(), before)
  expect_error(biocmask_manager_evaluate(bm, test_quos(y = stop("boom"))))
  expect_identical(tops(), before)
})

test_that("user definitions do not hijack biocmask's internal code", {
  list <- function(...) stop("user list")
  .subset2 <- function(...) stop("user .subset2")
  layout_chop <- function(...) stop("user layout_chop")
  bioc_size <- function(...) stop("user bioc_size")
  m1 <- biocmask$new(
    df_simple,
    .indices = IndexGrouping(layout = base::list(1:4, 5:8))
  )
  m2 <- biocmask$new(dummy_list)
  bm <- biocmask_manager$new(
    df_simple,
    .masks = base::list(default = m1, metadata = m2)
  )
  bm$link_ctx(new_view_spec("metadata", "default", mapper = ~1L))
  biocmask_manager_evaluate(
    bm,
    test_quos(s = sum(signal), v = .metadata$value),
    env = environment()
  )
  res <- bm$results()$default
  expect_identical(
    res$s,
    rep(c(sum(df_simple$signal[1:4]), sum(df_simple$signal[5:8])), each = 4L)
  )
  expect_identical(res$v, rep(42, 8L))
})

# a "default" mask with a metadata context viewed through `spec`
spec_mask <- function(spec) {
  m1 <- biocmask$new(df_simple)
  m2 <- biocmask$new(dummy_list)
  bm <- biocmask_manager$new(
    df_simple,
    .masks = list(default = m1, metadata = m2)
  )
  bm$link_ctx(spec)
  bm
}

test_that("view specs work with inlined functions", {
  only_here <- function(x) x * 2
  spec <- new_view_spec(
    "metadata",
    "default",
    .twice = (!!only_here)(1),
    mapper = ~1L,
    reshape = rlang::inject(~ (!!only_here)(.x))
  )
  bm <- spec_mask(spec)
  biocmask_manager_evaluate(bm, test_quos(v = .metadata$value))
  expect_identical(bm$results()$default$v, 84)
})

test_that("view code calling functions by name fails outside evaluation", {
  only_here <- function(x) x * 2
  bm <- spec_mask(
    new_view_spec("metadata", "default", mapper = ~1L, reshape = ~ only_here(.x))
  )
  # reading the view outside of any evaluation: the top of the masks has an
  # empty parent, so `only_here` can't be found
  expect_error(
    bm$views[["metadata"]]$reshape_access$value,
    'could not find function "only_here"'
  )
})

test_that("view code can use the standard top environment by name", {
  bm <- spec_mask(
    new_view_spec(
      "metadata",
      "default",
      .two = base::as.numeric(2L),
      mapper = ~1L,
      reshape = ~ if (bioc_size(.x) > 0L) .x * .two else .x
    )
  )
  # read outside of any evaluation, when the top has an empty parent
  expect_identical(bm$views[["metadata"]]$reshape_access$value, 84)
})
