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

test_that("`...` replaces standard bindings", {
  e <- new_bioc_top_env(bioc_size = identity)
  expect_identical(e$bioc_size, identity)
})

test_that("syntax and the bioc_* API work with an empty parent", {
  e <- new_bioc_top_env()
  expr <- quote({
    f <- function(x) if (bioc_size(x) > 2L) x[[1L]] else base::length(x)
    bioc_c(f(1:3), f(1:2), .subset2(base::list(4L), 1L))
  })
  expect_identical(eval(expr, e), c(1L, 2L, 4L))
})

test_that("the standard set only binds primitives from base", {
  e <- new_bioc_top_env()
  base_fns <- intersect(names(e), ls(baseenv(), all.names = TRUE))
  is_prim <- vapply(base_fns, \(n) is.primitive(e[[n]]), NA)
  expect_true(all(is_prim), info = paste(base_fns[!is_prim], collapse = ", "))
  # common names that users bind themselves, and closures masked by
  # BiocGenerics, are not bound
  expect_false(any(c("c", "length", "names", "lapply", "match") %in% names(e)))
})
