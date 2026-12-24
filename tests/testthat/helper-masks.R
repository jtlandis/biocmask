DataFrame <- S4Vectors::DataFrame
I <- S4Vectors::I

dummy_list <- list(tag = "hello world", value = 42)

# view code is evaluated lazily and may run when the masks' top environments
# have an empty parent, so it inlines the functions it calls, keeping the logic
# in a single function (see ?`biocmask-scoping`)
asis_df_from_meta <- function(x, is_grouped, ctx) {
  if (is_grouped) {
    bioc_unchop(x, indices = ctx[[".indices"]])
  } else {
    .subset2(x, 1L)
  }
}

link_view_specs <- function(bm) {
  view_df_from_meta <- new_view_spec(
    "default",
    "metadata",
    n_groups = (!!`[[`)(.ctx, "biocmask:::ctx:::n_groups"),
    is_grouped = (!!`[[`)(.ctx, ".is_grouped"),
    mapper = ~n_groups,
    asis = rlang::inject(~ (!!asis_df_from_meta)(.x, is_grouped, .ctx))
  )

  view_meta_from_df <- new_view_spec(
    "metadata",
    "default",
    mapper = ~1L, # all groups of df map to same chop
  )

  bm$link_ctx(view_df_from_meta, "data")
  bm$link_ctx(view_meta_from_df)
  bm
}

df_simple_mask <- function() {
  m1 <- biocmask$new(
    biocmask::df_simple,
    .indices = NULL
  )
  m2 <- biocmask$new(
    dummy_list,
    .indices = NULL
  )

  biocmask_manager$new(
    biocmask::df_simple,
    .masks = list(default = m1, metadata = m2)
  ) |>
    link_view_specs()
}

df_simple_grouped_mask <- function() {
  m1 <- biocmask$new(
    biocmask::df_simple,
    .indices = IndexGrouping(layout = list(c(1, 3, 5, 7), c(2, 4, 6, 8)))
  )
  m2 <- biocmask$new(
    dummy_list,
    .indices = NULL
  )
  biocmask_manager$new(
    biocmask::df_simple,
    .masks = list(default = m1, metadata = m2)
  ) |>
    link_view_specs()
}

test_quos <- function(...) {
  biocmask_enquos(..., .ctx = c("default", "metadata"))
}
