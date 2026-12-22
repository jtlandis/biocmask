test_that("bioc_recycle works on simple vectors", {
  expect_identical(bioc_recycle(4L, 3L), c(4L, 4L, 4L))
  expect_identical(bioc_recycle(c(4L, 4L, 4L), 3L), c(4L, 4L, 4L))
  expect_identical(bioc_recycle(4, 3L), c(4, 4, 4))
  expect_identical(bioc_recycle(c(4, 4, 4), 3L), c(4, 4, 4))
  expect_identical(bioc_recycle('foo', 2L), c('foo', 'foo'))
  expect_identical(bioc_recycle(c('foo', 'foo'), 2L), c('foo', 'foo'))
  expect_identical(bioc_recycle(FALSE, 2L), c(FALSE, FALSE))
  expect_identical(bioc_recycle(c(FALSE, FALSE), 2L), c(FALSE, FALSE))
  expect_identical(bioc_recycle(list(NULL), 2L), list(NULL, NULL))
  expect_identical(bioc_recycle(list(NULL, NULL), 2L), list(NULL, NULL))
})

test_that("bioc_recycle works on data.frame like objects", {
  expect_identical(bioc_recycle(iris, 150), iris)
  expect_identical(
    bioc_recycle(data.frame(x = 1, y = 2L), 3L),
    data.frame(
      x = c(1, 1, 1),
      y = c(2L, 2L, 2L)
    )
  )
  expect_identical(bioc_recycle(df_simple, 8L), df_simple)
  expect_identical(
    bioc_recycle(DataFrame(x = 1, y = 2L), 3L),
    DataFrame(
      x = c(1, 1, 1),
      y = c(2L, 2L, 2L)
    )
  )
})

test_that("bioc_recycle works on vctrs vectors", {
  .data <- vctrs::new_vctr(numeric(100L), class = "testing")
  expect_identical(
    bioc_recycle(vctrs::new_vctr(0, class = "testing"), 100L),
    .data
  )
  expect_identical(
    bioc_recycle(.data, 100L),
    .data
  )
})

test_that("bioc_recycle works on S4 vectors", {
  expect_identical(
    bioc_recycle(S4Vectors::Rle(1L, 1L), 10L),
    S4Vectors::Rle(1L, 10L)
  )
  expect_identical(
    bioc_recycle(S4Vectors::Rle(1L, 10L), 10L),
    S4Vectors::Rle(1L, 10L)
  )
  expect_identical(
    bioc_recycle(compress(letters), 26L),
    compress(letters)
  )
  expect_identical(
    bioc_recycle(compress("a"), 26L),
    compress(rep("a", 26L))
  )
  expect_identical(
    bioc_recycle(
      IRanges::CharacterList(
        list(letters[1:13], letters[14:26]),
        compress = TRUE
      ),
      2L
    ),
    IRanges::CharacterList(
      list(letters[1:13], letters[14:26]),
      compress = TRUE
    )
  )
})

test_that("bioc_recycle forwards x_arg for base vectors", {
  expect_identical(bioc_recycle(1, 3, x_arg = "nm"), c(1, 1, 1))
  expect_error(bioc_recycle(1:2, 3, x_arg = "nm"), "`nm`")
})
