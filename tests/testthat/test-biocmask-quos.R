test_that("enforce_named fills in missing names with labels", {
  out <- enforce_named(list(quote(x + 1), b = quote(y)))
  expect_identical(names(out), c("x + 1", "b"))
  out <- enforce_named(list(quote(z)))
  expect_identical(names(out), "z")
  # already fully named input is untouched
  input <- list(a = quote(x), b = quote(y))
  expect_identical(enforce_named(input), input)
})

test_that("as_trans_fn accepts functions and function calls only", {
  fn_call <- quote(function(x) x)
  expect_identical(as_trans_fn(fn_call), fn_call)
  expect_identical(as_trans_fn(mean), mean)
  expect_null(as_trans_fn(quote(mean)))
  expect_null(as_trans_fn(1))
  expect_null(as_trans_fn("mean"))
})

test_that("biocmask_quos validates its arguments", {
  expect_error(biocmask_quos(x), "`.ctx` must be specified!")
  expect_error(biocmask_quos(x, .ctx = "a", .trans = 1), "must be a list")
})

test_that("biocmask_quos expands optional contexts and tracks names", {
  q <- biocmask_quos(a = x, y + 1, cols(b = z, w), .ctx = c("rows", "cols"))
  expect_length(q, 4L)
  expect_identical(names(q), c("a", "y + 1", "b", "w"))
  expect_identical(biocmask_quos_ctxs(q), c("rows", "rows", "cols", "cols"))
  expect_identical(
    unname(quos_is_named(q)),
    c(TRUE, FALSE, TRUE, FALSE)
  )
  expect_identical(biocmask_quo_data(q[[1]])$name, "a")
  expect_identical(biocmask_quo_data(q[[3]])$name, "b")
  expect_identical(rlang::quo_get_expr(q[[3]]), quote(z))
  expect_true(all(vapply(q, is_biocmask_quo, logical(1))))
})

test_that("biocmask_quos supports dynamic names inside contexts", {
  nm <- "foo"
  q <- biocmask_quos(
    cols("{nm}" := y, !!nm := 1),
    .ctx = c("rows", "cols")
  )
  expect_identical(names(q), c("foo", "foo"))
  expect_identical(biocmask_quos_ctxs(q), c("cols", "cols"))
})

test_that("biocmask_quos handles empty arguments", {
  q <- biocmask_quos(a = x, , cols(), .ctx = c("rows", "cols"))
  expect_length(q, 1L)
  expect_identical(names(q), "a")

  q <- biocmask_quos(
    a = x,
    ,
    cols(),
    .ctx = c("rows", "cols"),
    .exclude_empty = FALSE,
    .named = FALSE
  )
  expect_length(q, 3L)
  expect_identical(biocmask_quos_ctxs(q), c("rows", "rows", "cols"))
  expect_identical(
    unname(vapply(q, rlang::quo_is_missing, logical(1))),
    c(FALSE, TRUE, TRUE)
  )
})

test_that("biocmask_quos respects `.named = FALSE`", {
  q <- biocmask_quos(x, .ctx = "rows", .named = FALSE)
  expect_identical(names(q), "")
})

test_that("biocmask_quos attaches transforms by context", {
  q <- biocmask_quos(
    a = x,
    cols(b = y),
    .ctx = c("rows", "cols"),
    .trans = list(
      cols = function(x) x * 2,
      rows = quote(function(x) x)
    )
  )
  expect_true(is.function(biocmask_quo_trans(q[[2]])))
  expect_identical(biocmask_quo_trans(q[[1]]), quote(function(x) x))
  # contexts without a transform get NULL
  q <- biocmask_quos(a = x, .ctx = c("rows", "cols"))
  expect_null(biocmask_quo_trans(q[[1]]))
})

test_that("biocmask_quos passes through existing biocmask quosures", {
  bq <- biocmask_quo(x + 1, ctx = "cols")
  q <- biocmask_quos(!!bq, .ctx = c("rows", "cols"))
  expect_identical(biocmask_quos_ctxs(q), "cols")
  expect_error(
    biocmask_quos(!!bq, .ctx = "rows"),
    "biocmask_quo with 'cols' context is not usable"
  )
})

test_that("biocmask_enquos captures dots from the calling function", {
  f <- function(...) biocmask_enquos(..., .ctx = c("rows", "cols"))
  q <- f(a = 1, b, cols(c = 2))
  expect_identical(names(q), c("a", "b", "c"))
  expect_identical(biocmask_quos_ctxs(q), c("rows", "rows", "cols"))

  q <- accepts_cols(x, cols(y))
  expect_identical(biocmask_quos_ctxs(q), c("foo", "cols"))
})

test_that("biocmask_quo and biocmask_enquo create contextual quosures", {
  bq <- biocmask_quo(x + 1, ctx = "cols", name = "a")
  expect_s3_class(bq, "quosure")
  expect_true(is_biocmask_quo(bq))
  expect_identical(rlang::quo_get_expr(bq), quote(x + 1))
  expect_identical(biocmask_quo_ctx(bq), "cols")
  expect_null(biocmask_quo_trans(bq))
  expect_identical(biocmask_quo_data(bq), list(name = "a"))

  f <- function(arg) biocmask_enquo(arg, ctx = "rows")
  eq <- f(a + b)
  expect_identical(rlang::quo_get_expr(eq), quote(a + b))
  expect_identical(biocmask_quo_ctx(eq), "rows")

  expect_false(is_biocmask_quo(rlang::quo(x)))
})

test_that("biocmask quosure attribute setters work", {
  bq <- biocmask_quo(x, ctx = "cols", name = "a", is_named = TRUE)

  biocmask_quo_ctx(bq) <- "rows"
  expect_identical(biocmask_quo_ctx(bq), "rows")

  biocmask_quo_trans(bq) <- identity
  expect_identical(biocmask_quo_trans(bq), identity)

  # data setter merges by name
  biocmask_quo_data(bq) <- list(name = "z")
  expect_identical(biocmask_quo_data(bq), list(name = "z", is_named = TRUE))

  biocmask_quo_data(bq) <- NULL
  expect_null(biocmask_quo_data(bq))

  expect_error(biocmask_quo_data(bq) <- 1)
})

test_that("biocmask_requo keeps attributes but swaps the expression", {
  q <- biocmask_quos(a = x, .ctx = c("rows", "cols"))
  rq <- biocmask_requo(q[[1]], foo * 2)
  expect_identical(rlang::quo_get_expr(rq), quote(foo * 2))
  expect_identical(biocmask_quo_ctx(rq), "rows")
  expect_identical(biocmask_quo_data(rq), biocmask_quo_data(q[[1]]))
})

test_that("quos_enforce_named marks all quosures as named", {
  q <- biocmask_quos(a = x, y, cols(z), .ctx = c("rows", "cols"))
  expect_identical(unname(quos_is_named(q)), c(TRUE, FALSE, FALSE))
  q <- quos_enforce_named(q, c("A", "B", "C"))
  expect_identical(unname(quos_is_named(q)), c(TRUE, TRUE, TRUE))
  expect_identical(
    unname(vapply(q, function(x) biocmask_quo_data(x)$name, "")),
    c("A", "B", "C")
  )
})

test_that("exclude_empty_quos drops NULL and missing quosures", {
  quos <- list(rlang::quo(x), NULL, rlang::quo())
  out <- exclude_empty_quos(quos)
  expect_length(out, 1L)
  expect_true(is_empty_quo(NULL))
  expect_true(is_empty_quo(rlang::quo()))
  expect_false(is_empty_quo(rlang::quo(x)))
})

test_that("exported quosure accessors read and modify attributes", {
  q <- biocmask_quo(x + 1, ctx = "default", trans = identity, is_named = FALSE)
  expect_true(is_biocmask_quo(q))
  expect_false(is_biocmask_quo(rlang::quo(x)))
  expect_identical(biocmask_quo_ctx(q), "default")
  expect_identical(biocmask_quo_trans(q), identity)
  biocmask_quo_ctx(q) <- "other"
  biocmask_quo_data(q) <- list(name = "y")
  expect_identical(biocmask_quo_ctx(q), "other")
  expect_identical(biocmask_quo_data(q), list(is_named = FALSE, name = "y"))
  q2 <- biocmask_requo(q, x * 2)
  expect_identical(rlang::quo_get_expr(q2), quote(x * 2))
  expect_identical(biocmask_quo_ctx(q2), "other")
  expect_identical(biocmask_quos_ctxs(list(q, q2)), c("other", "other"))
})
