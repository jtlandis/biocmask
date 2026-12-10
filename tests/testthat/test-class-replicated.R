test_that("Replicated constructs the right subclass", {
  r <- Replicated(1:3, 2L)
  e <- Replicated(1:3, 2L, each = TRUE)
  expect_s4_class(r, "ReplicatedTimes")
  expect_s4_class(e, "ReplicatedEach")
  expect_s4_class(r, "Replicated")
  expect_identical(r@times, 2L)
  # doubles are cast to integer
  expect_identical(Replicated(1:3, 2)@times, 2L)
})

test_that("Replicated validates its arguments", {
  expect_error(Replicated(1:3, c(1L, 2L)))
  expect_error(Replicated(1:3, 1.5))
  expect_error(Replicated(1:3, 2L, each = "yes"))
  expect_error(Replicated(1:3, 2L, compressed = NA_integer_))
})

test_that("length and as.vector expand the data", {
  r <- Replicated(1:3, 2L)
  e <- Replicated(1:3, 2L, each = TRUE)
  expect_identical(length(r), 6L)
  expect_identical(length(e), 6L)
  expect_identical(as.vector(r), c(1:3, 1:3))
  expect_identical(as.vector(e), rep(1:3, each = 2L))

  df_r <- Replicated(df_simple, 2L)
  expect_identical(length(df_r), 16L)
  expect_identical(as.vector(df_r), bioc_rep(df_simple, 2L))
})

test_that("Replicated compresses nested replications of the same kind", {
  r <- Replicated(1:3, 2L)
  rr <- Replicated(r, 3L)
  expect_s4_class(rr, "ReplicatedTimes")
  expect_identical(rr@times, 6L)
  expect_identical(rr@data, 1:3)
  expect_identical(as.vector(rr), rep(1:3, times = 6L))

  e <- Replicated(1:3, 2L, each = TRUE)
  ee <- Replicated(e, 3L, each = TRUE)
  expect_s4_class(ee, "ReplicatedEach")
  expect_identical(ee@times, 6L)
  expect_identical(as.vector(ee), rep(1:3, each = 6L))
})

test_that("Replicated compresses through one level of a different kind", {
  r <- Replicated(1:3, 2L)
  re <- Replicated(r, 2L, each = TRUE)
  expect_s4_class(re, "ReplicatedEach")
  expect_s4_class(re@data, "ReplicatedTimes")
  expected <- rep(rep(1:3, 2L), each = 2L)
  expect_identical(as.vector(re), expected)

  # times-replicating an Each-over-Times merges into the inner Times
  re2 <- Replicated(re, 3L)
  expect_s4_class(re2, "ReplicatedEach")
  expect_identical(re2@times, 2L)
  expect_identical(re2@data@times, 6L)
  expect_identical(as.vector(re2), rep(expected, 3L))
})

test_that("compressed = FALSE always nests", {
  r <- Replicated(1:3, 2L)
  nc <- Replicated(r, 3L, compressed = FALSE)
  expect_s4_class(nc@data, "ReplicatedTimes")
  expect_identical(nc@times, 3L)
  expect_identical(length(nc), 18L)
  expect_identical(as.vector(nc), rep(1:3, 6L))
})

test_that("bioc_rep and bioc_rep_each on Replicated objects", {
  r <- Replicated(1:3, 2L)
  e <- Replicated(1:3, 2L, each = TRUE)

  out <- bioc_rep(r, 2L)
  expect_s4_class(out, "ReplicatedTimes")
  expect_identical(out@times, 4L)
  expect_identical(as.vector(out), rep(1:3, 4L))

  out <- bioc_rep(e, 2L)
  expect_s4_class(out, "ReplicatedTimes")
  expect_identical(as.vector(out), rep(rep(1:3, each = 2L), 2L))

  out <- bioc_rep_each(r, 2L)
  expect_s4_class(out, "ReplicatedEach")
  expect_identical(as.vector(out), rep(rep(1:3, 2L), each = 2L))

  out <- bioc_rep_each(e, 2L)
  expect_s4_class(out, "ReplicatedEach")
  expect_identical(out@times, 4L)
  expect_identical(as.vector(out), rep(1:3, each = 4L))
})

test_that("`[` indexes into the virtual expanded vector", {
  r <- Replicated(1:3, 2L)
  e <- Replicated(1:3, 2L, each = TRUE)
  expect_identical(r[c(1, 4, 6)], c(1L, 1L, 3L))
  expect_identical(e[c(1, 4, 6)], c(1L, 2L, 3L))
  expect_identical(r[c(1, 4, 6)], as.vector(r)[c(1, 4, 6)])
  expect_identical(e[c(1, 4, 6)], as.vector(e)[c(1, 4, 6)])

  # nested replicated objects
  nc <- Replicated(r, 3L, compressed = FALSE)
  expect_identical(nc[c(1, 7, 18)], as.vector(nc)[c(1, 7, 18)])
  ne <- Replicated(r, 2L, each = TRUE)
  expect_identical(ne[c(1, 2, 3, 12)], as.vector(ne)[c(1, 2, 3, 12)])

  # data.frame-like data
  df_r <- Replicated(df_simple, 2L)
  expect_identical(df_r[c(1, 9)], df_simple[c(1, 1), ])
})

test_that("extractROWS returns a Replicated object", {
  r <- Replicated(1:3, 2L)
  out <- S4Vectors::extractROWS(r, 1:2)
  expect_s4_class(out, "ReplicatedTimes")
  expect_identical(out@times, 1L)
  expect_identical(as.vector(out), 1:2)
})

test_that("unreplicate returns underlying data", {
  r <- Replicated(1:3, 2L)
  nc <- Replicated(r, 3L, compressed = FALSE)
  expect_identical(unreplicate(r), 1:3)
  expect_identical(unreplicate(5), 5)
  expect_s4_class(unreplicate(nc), "ReplicatedTimes")
  expect_identical(unreplicate(nc, recursive = TRUE), 1:3)
})

test_that("unreplicate<- replaces underlying data", {
  r <- Replicated(1:3, 2L)
  unreplicate(r) <- 4:6
  expect_identical(as.vector(r), c(4:6, 4:6))

  nc <- Replicated(Replicated(1:3, 2L), 3L, compressed = FALSE)
  unreplicate(nc, recursive = TRUE) <- 7:9
  expect_s4_class(nc@data, "ReplicatedTimes")
  expect_identical(as.vector(nc), rep(7:9, 6L))

  expect_error(
    unreplicate(r) <- 1:2,
    "Replacement value must have the same length"
  )

  y <- 1
  unreplicate(y) <- 2
  expect_identical(y, 2)
})

test_that("show and showAsCell print Replicated objects", {
  r <- Replicated(1:3, 2L)
  expect_output(show(r), "<ReplicatedTimes> of length 6 \\(times = 2\\)")
  expect_identical(
    S4Vectors::showAsCell(r),
    as.character(c(1:3, 1:3))
  )
})
