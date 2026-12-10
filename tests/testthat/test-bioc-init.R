test_that("can init simiple vectors", {
  expect_identical(
    bioc_init(integer(), 2L),
    c(NA_integer_, NA_integer_)
  )
  expect_identical(
    bioc_init(double(), 2L),
    c(NA_real_, NA_real_)
  )
  expect_identical(
    bioc_init(character(), 2L),
    c(NA_character_, NA_character_)
  )
  expect_identical(
    bioc_init(logical(), 2L),
    c(NA, NA)
  )
  expect_identical(
    bioc_init(complex(), 2L),
    c(NA_complex_, NA_complex_)
  )
  expect_identical(
    bioc_init(list(), 2L),
    list(NULL, NULL)
  )
})

test_that("can init simiple vectors with na = FALSE", {
  expect_identical(
    bioc_init(integer(), 2L, na = FALSE),
    integer(2L)
  )
  expect_identical(
    bioc_init(double(), 2L, na = FALSE),
    double(2L)
  )
  expect_identical(
    bioc_init(character(), 2L, na = FALSE),
    character(2L)
  )
  expect_identical(
    bioc_init(logical(), 2L, na = FALSE),
    logical(2L)
  )
  expect_identical(
    bioc_init(complex(), 2L, na = FALSE),
    complex(2L)
  )
  expect_identical(
    bioc_init(list(), 2L, na = FALSE),
    vector("list", 2L)
  )
})

test_that("can init vctrs vectors", {
  .data <- vctrs::new_vctr(double(), class = "testing")
  expect_identical(
    bioc_init(.data, 2L),
    vctrs::new_vctr(c(NA_real_, NA_real_), class = "testing")
  )

  expect_identical(
    bioc_init(.data, 2L, na = FALSE),
    vctrs::new_vctr(double(2L), class = "testing")
  )
})

test_that("bioc init fails on non-vectors", {
  expect_error(
    bioc_init(identity, 2L),
    "No method to create"
  )
  fn <- S7::method(bioc_init, object = logical())
  expect_error(
    fn(identity, 2L),
    "`x` must be a vector"
  )
})


test_that("can init S4 vectors", {
  expect_identical(
    bioc_init(S4Vectors::Rle(integer()), 10),
    S4Vectors::Rle(NA_integer_, 10)
  )
  expect_identical(
    bioc_init(S4Vectors::Rle(double()), 10),
    S4Vectors::Rle(NA_real_, 10)
  )

  expect_warning(
    bioc_init(IRanges::IRanges(), 10),
    "Cannot initialize missing values for"
  )

  expect_identical(
    suppressWarnings(
      bioc_init(IRanges::IRanges(), 10)
    ),
    IRanges::IRanges(integer(10), width = integer(10))
  )

  expect_identical(
    bioc_init(IndexGrouping(), 10),
    IndexGrouping(indices = vector("list", 10))
  )
})
