test_that("new_bioc_top_env honours `parent`", {
  p <- rlang::env()
  expect_identical(rlang::env_parent(new_bioc_top_env(parent = p)), p)
  expect_identical(
    rlang::env_parent(new_bioc_top_env()),
    rlang::empty_env()
  )
})

test_that("new_bioc_top_env binds extra helpers via `...`", {
  e <- new_bioc_top_env(my_helper = identity)
  expect_identical(e$my_helper, identity)
})

test_that("a context can be read before it is first evaluated", {
  # eval_tidy() re-parents the mask top and never restores it, so an
  # unevaluated context still resolves functions through `parent`
  bm <- df_simple_mask()
  quos <- biocmask_quos(from_meta = .metadata$value, .ctx = "default")
  expect_no_error(biocmask_manager_evaluate(bm, quos))
  expect_identical(bm$results()$default$from_meta, 42)
})
