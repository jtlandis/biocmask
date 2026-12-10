DataFrame <- S4Vectors::DataFrame
I <- S4Vectors::I

test_that("bioc_group_id works on simple vectors", {
  expect_identical(bioc_group_id(c(4L, 3L, 2L)), structure(seq_len(3L), n = 3L))
  expect_identical(bioc_group_id(c(2, 3)), structure(seq_len(2L), n = 2L))
  expect_identical(
    bioc_group_id(c('foo', 'bar')),
    structure(seq_len(2L), n = 2L)
  )
  expect_identical(
    bioc_group_id(c(TRUE, FALSE)),
    structure(seq_len(2L), n = 2L)
  )
  expect_identical(
    bioc_group_id(list(3, NULL, 10L)),
    structure(seq_len(3L), n = 3L)
  )
})

test_that("bioc_group_id works on data.frame like objects", {
  expect_identical(
    bioc_group_id(iris["Species"]),
    vctrs::vec_rep_each(seq_len(3L), 50) |> structure(n = 3L)
  )
  expect_identical(
    bioc_group_id(df_simple["condition"]),
    structure(
      vctrs::vec_rep_each(seq_len(2L), 4L),
      n = 2L
    )
  )
})

test_that("bioc_group_id works on vctrs vectors", {
  .data <- vctrs::new_vctr(numeric(100L), class = "testing")
  expect_identical(
    bioc_group_id(.data),
    vctrs::vec_rep(1L, 100L) |> structure(n = 1L)
  )
})

test_that("bioc_group_id works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(
    bioc_group_id(rle),
    structure(
      vctrs::vec_rep_each(1L:2L, 5L),
      n = 2L
    )
  )
  expect_identical(
    bioc_group_id(compress(letters)),
    structure(seq_len(26L), n = 26L)
  )
  expect_identical(
    bioc_group_id(
      IRanges::CharacterList(
        list(letters[1:13], letters[14:26]),
        compress = TRUE
      )
    ),
    structure(seq_len(2L), n = 2L)
  )
})

test_that("bioc_group_loc return type", {
  out <- bioc_group_loc(c(4L, 3L, 2L))
  expect_s3_class(out, "data.frame")
  expect_identical(names(out), c("key", "loc"))
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  out <- bioc_group_loc(rle)
  expect_s4_class(out, "DFrame")
  expect_identical(names(out), c("key", "loc"))
})

test_that("bioc_group_loc works on simple vectors", {
  expect_identical(
    bioc_group_loc(c(4L, 3L, 2L)),
    df0(list(key = c(4L, 3L, 2L), loc = list(1L, 2L, 3L)), 3L)
  )
  expect_identical(
    bioc_group_loc(c(2, 3), 1L),
    df0(list(key = c(2, 3), loc = list(1L, 2L)), 2L)
  )
  expect_identical(
    bioc_group_loc(c('foo', 'bar'), 1L),
    df0(list(key = c("foo", "bar"), loc = list(1L, 2L)), 2L)
  )
  expect_identical(
    bioc_group_loc(c(TRUE, FALSE)),
    df0(list(key = c(TRUE, FALSE), loc = list(1L, 2L)), 2L)
  )
  expect_identical(
    bioc_group_loc(list(3, NULL, 10L), 3L),
    df0(list(key = list(3, NULL, 10L), loc = list(1L, 2L, 3L)), 3L)
  )
})

test_that("bioc_group_loc works on data.frame like objects", {
  expect_identical(
    bioc_group_loc(iris["Species"], 1L),
    df0(
      list(
        key = data.frame(Species = unique(iris$Species)),
        loc = list(seq(1L, 50L), seq(51L, 100L), seq(101L, 150L))
      ),
      3L
    )
  )
  expect_identical(
    bioc_group_loc(df_simple["condition"]),
    DataFrame(
      key = DataFrame(condition = as(unique(df_simple$condition), "Rle")) |>
        I(),
      loc = I(list(seq(1L, 4L), seq(5L, 8L)))
    )
  )
})

test_that("bioc_group_loc works on vctrs vectors", {
  .data <- vctrs::new_vctr(numeric(100L), class = "testing")
  expect_identical(
    bioc_group_loc(.data),
    df0(
      list(
        key = .data[1L],
        loc = list(seq_len(100L))
      ),
      1L
    )
  )
})

test_that("bioc_group_loc works on S4 vectors", {
  rle <- S4Vectors::Rle(rep(1L:2L, each = 5))
  expect_identical(
    bioc_group_loc(rle),
    DataFrame(
      key = as(unique(rle), "Rle"),
      loc = I(list(seq(1L, 5L), seq(6L, 10L)))
    )
  )
  expect_identical(
    bioc_group_loc(compress(letters)),
    DataFrame(
      key = compress(letters),
      loc = I(lapply(seq_len(26L), identity))
    )
  )
  expect_identical(
    bioc_group_loc(
      IRanges::CharacterList(
        list(letters[1:13], letters[14:26]),
        compress = TRUE
      )
    ),
    DataFrame(
      key = IRanges::CharacterList(
        list(letters[1:13], letters[14:26]),
        compress = TRUE
      ),
      loc = I(list(1L, 2L))
    )
  )
})
