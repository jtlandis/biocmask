test_that("bioc_slice works on simple vectors", {
  expect_identical(bioc_slice(c(4L, 3L, 2L), 1L), 4L)
  expect_identical(bioc_slice(c(2, 3), 1L), 2)
  expect_identical(bioc_slice(c('foo', 'bar'), 1L), "foo")
  expect_identical(bioc_slice(c(TRUE, FALSE), 1L), TRUE)
  expect_identical(bioc_slice(list(3, NULL, 10L), 3L), list(10L))
})

test_that("bioc_slice works on data.frame like objects", {
  expect_identical(bioc_slice(iris, 1L), iris[1L, ])
  expect_identical(bioc_slice(df_simple, 1L), df_simple[1L, ])
})

test_that("bioc_slice works on vctrs vectors", {
  .data <- vctrs::new_vctr(numeric(100L), class = "testing")
  expect_identical(
    bioc_slice(.data, 1L),
    .data[1L]
  )
})

test_that("bioc_slice works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(bioc_slice(rle, 1L), S4Vectors::Rle(1L, 1L))
  expect_identical(
    bioc_slice(compress(letters), 1L),
    compress("a")
  )
  expect_identical(
    bioc_slice(
      IRanges::CharacterList(
        list(letters[1:13], letters[14:26]),
        compress = TRUE
      ),
      2L
    ),
    IRanges::CharacterList(list(letters[14:26]), compress = TRUE)
  )
})

test_that("bioc_slice keeps matrix dimensions", {
  m <- matrix(1:6, nrow = 3)
  expect_identical(bioc_slice(m, 2L), m[2L, , drop = FALSE])
  expect_identical(dim(bioc_slice(m, 0L)), c(0L, 2L))
})
