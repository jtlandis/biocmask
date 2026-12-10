test_that("across same context works", {
  bm <- df_simple_mask()
  quos <- test_quos(
    across(everything(), ~ paste(.x, "foo"))
  )

  # using across requires context set
  expect_error(
    bm$eval(quos[[1]]),
    "across called outside of masking context"
  )

  expect_no_error(
    biocmask_manager_evaluate(
      bm,
      quos,
      rlang::current_env()
    )
  )

  expect_identical(
    bm$results()$default,
    lapply(df_simple, \(.x) paste(.x, "foo"))
  )
})


test_that("across another context works", {
  bm <- df_simple_mask()
  quos <- test_quos(
    across(metadata(), ~ paste(.x, "foo"))
  )

  # using across requires context set
  expect_error(
    bm$eval(quos[[1]]),
    "across called outside of masking context"
  )

  expect_no_error(
    biocmask_manager_evaluate(
      bm,
      quos,
      rlang::current_env()
    )
  )

  expect_identical(
    bm$results()$default,
    lapply(dummy_list, \(.x) paste(.x, "foo"))
  )
})

test_that("across erros with bad args", {
  bm <- df_simple_mask()
  quos <- test_quos(
    across(~ identity(.x))
  )
  expect_error(
    biocmask_manager_evaluate(bm, quos),
    "You most likely meant: `across\\(everything\\(\\), ~identity\\(.x\\)\\)`"
  )

  quos <- test_quos(across(.fns = 1))

  expect_error(
    biocmask_manager_evaluate(bm, quos),
    "`.fns` must be a function, a formula, or a list of functions/formulas"
  )
  quos <- test_quos(across(.fns = list(1)))
  expect_error(
    biocmask_manager_evaluate(bm, quos),
    "`.fns` must be a function, a formula, or a list of functions/formulas"
  )

  quos <- test_quos(across(everything(), list()))
  expect_error(
    biocmask_manager_evaluate(bm, quos),
    "Unxpected argument for `.fns`. across\\(\\) expects one of"
  )
})

test_that("across .fns can accept variable names", {
  bm <- df_simple_mask()
  quos <- test_quos(
    across(signal, .fns = list(first = \(x) x + 1, \(y) y + 2))
  )
  expect_no_error(
    biocmask_manager_evaluate(bm, quos)
  )
  # unnamed
  quos <- test_quos(
    across(
      signal,
      .fns = list(
        \(x) x + 1,
        \(y) y + 2
      )
    )
  )
  expect_no_error(
    biocmask_manager_evaluate(bm, quos)
  )
})

test_that("across paths are fine", {
  bm <- df_simple_mask()
  quos <- test_quos(
    across(
      signal,
      .fns = list(
        inlinable_fn = \(x) x + 1,
        uninline_fn1 = \(x, ...) x + 1,
        uninline_fn2 = \(x) return(x + 1),
        inline_fml = ~ .x + 1,
        uninline_fml1 = ~ ..1 + 1,
        uninline_fml2 = ~ {
          return(.x + 1)
        },
        dot = ~.
      )
    )
  )
  expect_no_error(
    biocmask_manager_evaluate(bm, quos)
  )
})
