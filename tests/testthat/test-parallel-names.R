pn_grp <- IndexGrouping(
  id = 1:2,
  layout = list(c(1L, 3L, 5L, 7L), c(2L, 4L, 6L, 8L))
)

pn_data <- function(names = rownames(df_simple)) {
  c(list(.features = names), as.list(df_simple))
}

pn_mask <- function(indices = NULL, names = rownames(df_simple)) {
  new_biocmask(
    pn_data(names),
    indices = indices,
    parallel_names = ".features"
  )
}

pn_eval <- function(m, ...) {
  bm <- biocmask_manager$new(df_simple, .masks = list(default = m))
  biocmask_manager_evaluate(bm, biocmask_enquos(..., .ctx = "default"))
  m
}

test_that("parallel names are bound but excluded from ptype", {
  m <- pn_mask()
  expect_identical(m$parallel_names, ".features")
  expect_true(".features" %in% m$names)
  expect_false(".features" %in% names(m$ptype))
  expect_identical(m$parallel_added, character())
  expect_identical(
    m$eval(biocmask_quo(.features, ctx = "default")),
    rownames(df_simple)
  )
})

test_that("default of parallel_names is NULL", {
  m <- new_biocmask(pn_data())
  expect_identical(m$parallel_names, character())
  expect_true(".features" %in% names(m$ptype))
})

test_that("parallel_names must name elements of .data", {
  expect_error(
    new_biocmask(as.list(df_simple), parallel_names = ".features"),
    "must name elements"
  )
  expect_error(
    new_biocmask(as.list(df_simple), parallel_names = 1),
    "character vector"
  )
})

test_that("parallel names are chopped by group", {
  m <- pn_mask(pn_grp)
  pn_eval(m, first = .features[1L])
  # group 1 is rows 1,3,5,7 and group 2 is rows 2,4,6,8
  expect_identical(m$unchop("first"), rep(c("row_1", "row_2"), 4L))
})

test_that("NULL parallel names evaluate to NULL, grouped or not", {
  m <- pn_mask(names = NULL)
  expect_null(m$eval(biocmask_quo(.features, ctx = "default")))
  gm <- pn_mask(pn_grp, names = NULL)
  pn_eval(gm, is_null = is.null(.features))
  expect_true(all(gm$unchop("is_null")))
})

test_that("across(everything()) skips parallel names", {
  for (indices in list(NULL, pn_grp)) {
    m <- pn_mask(indices)
    pn_eval(m, across(everything(), ~ paste(.x, "foo")))
    expect_identical(unname(m$added), names(df_simple))
    expect_false(".features" %in% m$added)
  }
})

test_that("rebinding a parallel name is tracked separately", {
  m <- pn_mask(pn_grp)
  pn_eval(m, .features = toupper(.features), signal = signal + 1L)
  expect_identical(m$parallel_added, c(.features = ".features"))
  expect_false(".features" %in% m$added)
  expect_false(".features" %in% names(m$ptype))
  expect_identical(m$unchop(".features"), toupper(rownames(df_simple)))
  # later expressions see the rebound value
  pn_eval(m, lower = tolower(.features))
  expect_identical(m$unchop("lower"), rownames(df_simple))
  # pull returns the rebound value, not the original
  expect_identical(
    m$pull(".features")[[1]],
    toupper(rownames(df_simple))
  )
  # and it is never written back as a column
  out <- biocmask_modify(df_simple, m)
  expect_false(".features" %in% names(out))
  expect_identical(rownames(out), rownames(df_simple))
})

test_that("parallel names are visible from linked contexts", {
  m1 <- pn_mask()
  m2 <- biocmask$new(dummy_list)
  bm <- biocmask_manager$new(
    df_simple,
    .masks = list(default = m1, metadata = m2)
  ) |>
    link_view_specs()
  quos <- biocmask_quos(
    metadata(n = length(.data$.features)),
    .ctx = c("default", "metadata")
  )
  biocmask_manager_evaluate(bm, quos)
  expect_identical(bm$results()$metadata$n, nrow(df_simple))
})

test_that("evaluating a grouped mask does not leak its group id", {
  gm <- pn_mask(pn_grp)
  pn_eval(gm, x = signal)
  m <- pn_mask()
  expect_identical(
    m$eval(biocmask_quo(signal, ctx = "default")),
    df_simple$signal
  )
})
