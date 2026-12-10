bm <- df_simple_mask()
gbm <- df_simple_grouped_mask()

test_that("`biocmask_manager$new()` returns an R6 `biocmask_manager`", {
  expect_s3_class(bm, "R6")
  expect_s3_class(bm, "biocmask_manager")
  expect_s3_class(gbm, "R6")
  expect_s3_class(gbm, "biocmask_manager")
})

test_that("default context is `default` as specified", {
  expect_identical(bm$ctx, "default")
  expect_identical(gbm$ctx, "default")
})

test_that("context may be changed between `default` and `metadata`", {
  bm$ctx <- "metadata"
  expect_identical(bm$ctx, "metadata")
  bm$ctx <- "default"
  # shouldnt be able to change it to something else
  expect_error(bm$ctx <- "foo", "should be one of")
  # bm$ctx should still be "default" after the above failure
  expect_identical(bm$ctx, "default")
})

test_that("correct number of groups for ungrouped and grouped `df_simple`", {
  expect_identical(bm$n_groups, 1L)
  expect_identical(gbm$n_groups, 2L)
  gbm$ctx <- "metadata"
  expect_identical(gbm$n_groups, 1L)
  gbm$ctx <- "default"
})


test_that("new_biocmask_manager is not implemented", {
  expect_error(new_biocmask_manager(), "Can't find")
  expect_error(new_biocmask_manager(NULL), "Can't find")
  expect_error(new_biocmask_manager(list()), "Can't find")
  expect_error(new_biocmask_manager(iris), "Can't find")
})

test_that("biocmask_manager can make simple masks", {
  expect_no_error(mask <- new_biocmask(dummy_list))
  expect_s3_class(mask, "biocmask")
  expect_identical(mask$eval(quo(value)), 42)

  expect_no_error(mask <- new_biocmask(df_simple))
  expect_s3_class(mask, "biocmask")
  expect_identical(
    mask$eval(quo(condition)),
    S4Vectors::Rle(c("cntrl", "drug"), c(4, 4))
  )

  expect_no_error(
    mask <- new_biocmask(
      df_simple,
      as_index_grouping(df_simple$condition) |> as.list()
    )
  )
  # non-API - be warned!
  set_group_id <- function(mask, id) {
    id <- vctrs::vec_cast(id, integer())
    env <- mask$environments@env_current_group_info
    env[[
      "biocmask:::ctx:::group_id"
    ]] <- id
    invisible(mask)
  }

  expect_s3_class(mask, "biocmask")
  expect_identical(
    mask$eval(quo(condition)),
    S4Vectors::Rle(c("cntrl"), 4)
  )

  set_group_id(mask, 2L)

  expect_identical(
    mask$eval(quo(condition)),
    S4Vectors::Rle(c("drug"), 4)
  )

  set_group_id(mask, 3L)

  expect_error(
    mask$eval(quo(condition)),
    "subscript out of bounds"
  )
})


test_that("biocmask_manager_evaluate will handle all quos", {
  bm <- df_simple_mask()

  quos <- biocmask_quos(
    log_signal = log(signal),
    metadata(timestamp = as.Date(0)),
    .ctx = c("default", "metadata")
  )

  expect_no_error(
    bm2 <- biocmask_manager_evaluate(
      mask_manager = bm,
      quos = quos,
      env = rlang::current_env()
    )
  )

  expect_identical(
    bm2,
    bm
  )

  expect_identical(
    bm2$results(),
    list(
      default = list(
        log_signal = log(df_simple$signal)
      ),
      metadata = list(
        timestamp = as.Date(0)
      )
    )
  )

  bm <- df_simple_grouped_mask()

  quos <- biocmask_quos(
    log_signal = log(signal),
    metadata(timestamp = as.Date(0)),
    .ctx = c("default", "metadata")
  )

  expect_no_error(
    bm2 <- biocmask_manager_evaluate(
      mask_manager = bm,
      quos = quos,
      env = rlang::current_env()
    )
  )

  expect_identical(
    bm2,
    bm
  )

  expect_identical(
    bm2$results(),
    list(
      default = list(
        log_signal = log(df_simple$signal)
      ),
      metadata = list(
        timestamp = as.Date(0)
      )
    )
  )
})

test_that("biocmask_manager_evaluate reports errors", {
  bm <- df_simple_grouped_mask()

  quos <- biocmask_quos(
    log_signal = {
      if (cur_group_id() == 2L) {
        stop("forcing error in group 2")
      }
      log(signal)
    },
    metadata(timestamp = as.Date(0)),
    .ctx = c("default", "metadata")
  )

  expect_error(
    bm2 <- biocmask_manager_evaluate(
      mask_manager = bm,
      quos = quos,
      env = rlang::current_env()
    ),
    "an error occured in group 2 of `default` context"
  )

  quos <- biocmask_quos(
    log_signal = log(signal),
    metadata(timestamp = stop("forcing error")),
    .ctx = c("default", "metadata")
  )

  expect_error(
    bm2 <- biocmask_manager_evaluate(
      mask_manager = bm,
      quos = quos,
      env = rlang::current_env()
    ),
    "an error occured in group 1 of `metadata` context"
  )
})
