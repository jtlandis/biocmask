test_that("bioc_size works on simple vectors", {
  expect_identical(bioc_size(integer(1L)), 1L)
  expect_identical(bioc_size(double(2L)), 2L)
  expect_identical(bioc_size(character(3L)), 3L)
  expect_identical(bioc_size(logical(4L)), 4L)
  expect_identical(bioc_size(vector("list", 5L)), 5L)
})

test_that("bioc_size works on data.frame like objects", {
  expect_identical(bioc_size(iris), 150L)
  expect_identical(bioc_size(df_simple), 8L)
})

test_that("bioc_size works on vctrs vectors", {
  .data <- vctrs::new_vctr(numeric(100L), class = "testing")
  expect_identical(
    bioc_size(.data),
    100L
  )
})

test_that("bioc_size works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(bioc_size(rle), 10L)
  expect_identical(bioc_size(compress(letters)), 26L)
  expect_identical(
    bioc_size(compress(letters, list(1:13, 14:26))),
    2L
  )
})

test_that("bioc_size of a matrix is its number of rows", {
  expect_identical(bioc_size(matrix(1:6, nrow = 3)), 3L)
})
