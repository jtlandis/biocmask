test_that("bioc_cast works on simple vectors - integers", {
  expect_identical(bioc_cast(c(4L, 3L, 2L), 1L), c(4L, 3L, 2L))
  expect_identical(bioc_cast(c(4L, 3L, 2L), 1), c(4, 3, 2))
  expect_error(bioc_cast(c(4L, 3L, 2L), ""), "Can't convert")
  expect_error(bioc_cast(c(4L, 3L), TRUE), "Can't convert")
  expect_error(bioc_cast(c(4L, 3L), list()), "Can't convert")
})

test_that("bioc_cast works on simple vectors - doubles", {
  expect_identical(bioc_cast(c(4, 3, 2), 1), c(4, 3, 2))
  expect_identical(bioc_cast(c(4, 3, 2), 1L), c(4L, 3L, 2L))
  expect_error(bioc_cast(4.4, 1L), "loss of precision")
  expect_error(bioc_cast(c(4, 3, 2), ""), "Can't convert")
  expect_error(bioc_cast(c(4, 3), TRUE), "Can't convert")
  expect_error(bioc_cast(c(4, 3), list()), "Can't convert")
})

test_that("bioc_cast works on simple vectors - character", {
  expect_error(bioc_cast("a", 1), "Can't convert")
  expect_error(bioc_cast("a", 1L), "Can't convert")
  expect_identical(bioc_cast("a", ""), "a")
  expect_identical(
    bioc_cast("a", factor(letters)),
    factor("a", levels = letters)
  )
  expect_error(bioc_cast("a", factor(letters[-1])), "loss of generality")
  expect_identical(
    vctrs::allow_lossy_cast(bioc_cast("a", factor(letters[-1]))),
    factor(NA, letters[-1])
  )
  expect_error(bioc_cast("a", TRUE), "Can't convert")
  expect_error(bioc_cast("a", list()), "Can't convert")
})

test_that("bioc_cast works on simple vectors - logicals", {
  expect_identical(bioc_cast(c(TRUE, FALSE), 1), c(1, 0))
  expect_identical(bioc_cast(c(TRUE, FALSE), 1L), c(1L, 0L))
  expect_error(bioc_cast(c(TRUE, FALSE), ""), "Can't convert")
  expect_identical(bioc_cast(c(TRUE, FALSE), TRUE), c(TRUE, FALSE))
  expect_error(bioc_cast(c(TRUE, FALSE), list()), "Can't convert")
})

test_that("bioc_cast works on simple vectors - list", {
  expect_error(bioc_cast(list(), 1), "Can't convert")
  expect_identical(bioc_cast(list(1, 2), list()), list(1, 2))
})

test_that("bioc_cast works on data.frame like objects", {
  expect_identical(bioc_cast(iris, iris), iris)
  expect_error(bioc_cast(iris, iris["Species"]), "Can't convert")
  nas <- rep(NA_real_, 150)
  expect_identical(
    bioc_cast(iris["Species"], iris),
    df0(
      list(
        Sepal.Length = nas,
        Sepal.Width = nas,
        Petal.Length = nas,
        Petal.Width = nas,
        Species = iris$Species
      ),
      150L
    )
  )
  expect_identical(
    bioc_cast(df_simple, df_simple),
    df_simple
  )
  expect_error(
    bioc_cast(df_simple, df_simple["condition"]),
    "cannot lossy cast"
  )
  expect_identical(
    bioc_cast(df_simple["condition"], df_simple),
    DataFrame(
      signal = rep(NA_integer_, 8),
      condition = df_simple$condition,
      group = factor(
        rep(NA, 8),
        c("B", "C")
      ),
      row.names = sprintf("row_%i", 1:8)
    )
  )

  expect_identical(
    bioc_cast(as(iris["Species"], "DFrame"), iris),
    df0(
      list(
        Sepal.Length = nas,
        Sepal.Width = nas,
        Petal.Length = nas,
        Petal.Width = nas,
        Species = iris$Species
      ),
      150L
    )
  )

  expect_identical(
    bioc_cast(iris["Species"], as(iris, "DFrame")),
    DataFrame(
      Sepal.Length = nas,
      Sepal.Width = nas,
      Petal.Length = nas,
      Petal.Width = nas,
      Species = iris$Species,
      row.names = as.character(seq_len(150))
    )
  )
})


test_that("bioc_cast works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(
    bioc_cast(rle, 1L),
    c(1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L)
  )
  expect_identical(
    bioc_cast(rle, rle),
    rle
  )

  expect_identical(
    bioc_cast(c("a", "a", "b"), S4Vectors::Rle("")),
    S4Vectors::Rle(c("a", "b"), c(2L, 1L))
  )
})
