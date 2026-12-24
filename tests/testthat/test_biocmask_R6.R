gbm <- df_simple_grouped_mask()

test_that("evaluation works", {
  bm <- df_simple_mask()
  expect_error(bm$eval(rlang::quo("foo")), "requires quosure from")
  quo <- biocmask_quos(
    foo = rep(1L, 20L),
    metadata(foo = rep(1L, 5L)),
    .ctx = c("default", "metadata")
  )
  bm$eval(quo[[1]])
  bm$ctx <- "metadata"
  bm$eval(quo[[2]])
  res <- bm$results()
  expect_identical(sum(res$default$foo), 20L)
  expect_identical(sum(res$metadata$foo), 5L)
})

test_that("can see pronouns", {
  bm <- df_simple_mask()
  quo <- biocmask_quos(
    from_meta = .metadata$value,
    metadata(from_data = .data$condition),
    .ctx = c("default", "metadata")
  )
  # reading another context does not depend on the parent of its mask's top
  # environment, so this works outside of `biocmask_manager_evaluate()` too
  expect_no_error(bm$eval(quo[[1]]))

  expect_no_error(
    biocmask_manager_evaluate(
      bm,
      quo,
      rlang::current_env()
    )
  )

  res <- bm$results()
  expect_identical(
    res$default$from_meta,
    42
  )
  expect_identical(
    res$metadata$from_data,
    S4Vectors::Rle(c("cntrl", "drug"), c(4L, 4L))
  )
})
