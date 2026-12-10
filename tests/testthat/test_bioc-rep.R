test_that("bioc_rep works on simple vectors", {
  expect_identical(bioc_rep(c(4L, 3L, 2L), 2L), c(4L, 3L, 2L, 4L, 3L, 2L))
  expect_identical(bioc_rep(c(1, 2, 3), 2L), c(1, 2, 3, 1, 2, 3))
  expect_identical(
    bioc_rep(c('a', 'b', 'c'), 2L),
    c('a', 'b', 'c', 'a', 'b', 'c')
  )
  expect_identical(bioc_rep(c(TRUE, FALSE), 2L), c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(
    bioc_rep(list(0L, NULL, NA), 2L),
    list(0L, NULL, NA, 0L, NULL, NA)
  )
})

test_that("bioc_rep works on data.frame like objects", {
  expect_identical(bioc_rep(iris, 2L), rbind(iris, iris))
  expect_identical(bioc_rep(df_simple, 2L), rbind(df_simple, df_simple))
})

test_that("bioc_rep works on vctrs vectors", {
  .data <- vctrs::new_vctr(1:100, class = "testing")
  expect_identical(
    bioc_rep(.data, 2),
    vctrs::new_vctr(c(1:100, 1:100), class = "testing")
  )
})

test_that("bioc_rep works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(
    bioc_rep(rle, 2),
    S4Vectors::Rle(c(rep(1L:2L, each = 5), rep(1L:2L, each = 5)))
  )
  expect_identical(
    bioc_rep(compress(letters), 2L),
    compress(c(letters, letters))
  )
  cmp <- compress(letters, list(1:13, 14:26))
  expect_identical(
    bioc_rep(cmp, 2L),
    c(cmp, cmp)
  )
})


test_that("bioc_rep_each works on simple vectors", {
  expect_identical(bioc_rep_each(c(4L, 3L, 2L), 2L), c(4L, 4L, 3L, 3L, 2L, 2L))
  expect_identical(bioc_rep_each(c(1, 2, 3), 2L), c(1, 1, 2, 2, 3, 3))
  expect_identical(
    bioc_rep_each(c('a', 'b', 'c'), 2L),
    c('a', 'a', 'b', 'b', 'c', 'c')
  )
  expect_identical(
    bioc_rep_each(c(TRUE, FALSE), 2L),
    c(TRUE, TRUE, FALSE, FALSE)
  )
  expect_identical(
    bioc_rep_each(list(0L, NULL, NA), 2L),
    list(0L, 0L, NULL, NULL, NA, NA)
  )
})

test_that("bioc_rep_each works on data.frame like objects", {
  ind <- rep(seq_len(150L), each = 2L)
  expect_identical(
    bioc_rep_each(iris, 2L),
    df0(lapply(iris, `[`, ind), 300)
  )
  expect_identical(
    bioc_rep_each(df_simple, 2L),
    df_simple[rep(1:8, each = 2), ]
  )
})

test_that("bioc_rep_each works on vctrs vectors", {
  .data <- vctrs::new_vctr(1:100, class = "testing")
  expect_identical(
    bioc_rep_each(.data, 2),
    vctrs::new_vctr(rep(1:100, each = 2), class = "testing")
  )
})

test_that("bioc_rep_each works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(
    bioc_rep_each(rle, 2),
    S4Vectors::Rle(rep(1L:2L, each = 10))
  )
  expect_identical(
    bioc_rep_each(compress(letters), 2L),
    compress(rep(letters, each = 2))
  )
  cmp <- compress(letters, list(1:13, 14:26))
  expect_identical(
    bioc_rep_each(cmp, 2L),
    rep(cmp, each = 2)
  )
})
