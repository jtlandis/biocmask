test_that("can find common size", {
  expect_error(
    bioc_size_common(
      1:3,
      1:6
    )
  )
  expect_identical(
    bioc_size_common(
      1,
      2
    ),
    1L
  )

  expect_identical(
    bioc_size_common(
      1:10,
      2
    ),
    10L
  )

  expect_error(
    bioc_size_common(
      numeric(),
      1:10
    )
  )
})

test_that("can combind DF and data.frame", {
  df <- data.frame(x = 1:3, y = letters[1:3])
  DF <- S4Vectors::DataFrame(y = letters[4:6], z = c(TRUE, FALSE, TRUE))
  ptype <- bioc_ptype_common(df, DF)
  expect_identical(
    dim(ptype),
    c(0L, 3L)
  )
  expect_identical(
    dim(bioc_c(df, DF)),
    c(6L, 3L)
  )
  expect_identical(
    dim(bioc_c(DF, df)),
    c(6L, 3L)
  )
})


test_that("Cannot lossy cast data frames", {
  DF <- S4Vectors::DataFrame(y = letters[1:3], z = c(TRUE, FALSE, TRUE))
  DF2 <- S4Vectors::DataFrame(y = letters[4:6])
  df <- data.frame(x = 1:3, y = letters[1:3])
  expect_error(
    bioc_cast(DF, DF2),
    "cannot lossy cast"
  )

  expect_error(
    bioc_cast(DF, df),
    "cannot lossy cast"
  )
  expect_error(
    bioc_cast(df, DF),
    "cannot lossy cast"
  )
})

test_that("Cannot init malformed DFrame", {
  # testthat::skip("Skipping - Unsure how to handle mcols yet")
  DF <- S4Vectors::DataFrame(y = letters[1:3], z = c(TRUE, FALSE, TRUE))
  S4Vectors::mcols(DF) <- S4Vectors::DataFrame(a = 1:2)
  expect_identical(
    S4Vectors::mcols(bioc_init(DF, 4L)),
    S4Vectors::mcols(DF)
  )
  DF@listData <- DF@listData[1L]
  expect_error(
    bioc_init(DF, 4L),
    "invalid rownames length"
  )
})


test_that("unchop S4 objects", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(
    bioc_unchop(
      list(rle, rle),
      indices = list(c(1:5, 11:15), c(6:10, 16:20))
    ),
    S4Vectors::Rle(rep(1L:2L, each = 10))
  )

  DF <- S4Vectors::DataFrame(
    x = rep(letters[1:5], each = 2),
    y = S4Vectors::Rle(rep(1:2, each = 5))
  )
  loc <- expect_no_error(
    bioc_group_loc(DF)$loc
  )
  chopped <- expect_no_error(
    bioc_chop(
      DF,
      loc
    )
  )
  expect_identical(
    bioc_unchop(chopped, indices = loc),
    DF
  )
})

test_that("bioc_unchop combines a list of matrices", {
  x <- list(matrix(1L), matrix(2L))
  expect_identical(bioc_unchop(x), vctrs::list_unchop(x))
})

test_that("bioc_chop of NULL gives one NULL per group", {
  expect_identical(bioc_chop(NULL, indices = list(1L, 2L)), list(NULL, NULL))
})
