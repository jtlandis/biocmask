#' bioc_init
#' @description
#' create an object of some size. This generic does not have an equivalent
#' function from the vctrs pacakge however it was created to support the
#' funcitonality of `bioc_cast()` between two data.frame-like objects.
#'
#' The default behavior of `vctrs::vec_cast(x, to)` when x is a data.frame and
#' and `to` is another, potentially bigger data.frame, is to fill in the missing
#' names with missing prototype vectors.
#'
#' The vctrs pacakge provides a way to potentially cover any arbitrary case if
#' both vctrs::vec_proxy and vctrs::vec_restore are defined for the class.
#'
#' However, this is not always the case for S4Vectors::Vectors and other S4
#' classes. Thus, `bioc_init()` was created to provide developers a way to
#' create another default instance of their classes if dispatched upon.
#'
#'
#' @param x the prototype object. typically unused
#' @param size the size of the object to create
#' @param na intialize with missing values (default TRUE)
#' @param ... unused
#' @export
bioc_init <- S7::new_generic(
  "bioc_init",
  dispatch_args = "x",
  function(x, size = 0L, na = TRUE, ...) {
    # # this is very undesirable as we cannot assume x is a
    # # "vctrs_vctr" class, and S4 does not dispatch against S3
    # # subclasses
    size <- as.integer(size)
    S7_dispatch()
  }
)

S7::method(
  bioc_init,
  signature = S7::class_any
) <- function(x, size = 0L, na = TRUE, ...) {
  rlang::abort(
    sprintf(
      "No method to create <%s> of size %i",
      paste0(class(x), collapse = "/"),
      as.integer(size)
    )
  )
}

s3_init_default <- function(data, size) {
  switch(
    typeof(data),
    integer = integer(size),
    double = double(size),
    logical = logical(size),
    character = character(size),
    complex = complex(size),
    raw = raw(size),
    list = vector("list", size),
    stop("Not a supported type")
  )
}

S7::method(
  bioc_init,
  signature = class_vec |
    class_vctrs_vec |
    S7::class_factor |
    S7::new_S3_class(c("ordered", "factor"))
) <- function(x, size = 0L, na = TRUE, ...) {
  data <- vctrs::vec_init(x = x, n = size)
  if (!na) {
    data <- s3_init_default(data, size = size) |>
      vctrs::vec_restore(to = data)
  }
  data
}

S7::method(
  bioc_init,
  signature = class_vctrs_rcrd | class_df
) <- function(x, size = 0L, na = TRUE, ...) {
  data <- vctrs::vec_init(x = x, n = size)
  if (!na) {
    data <- lapply(
      vctrs::vec_proxy(data),
      s3_init_default,
      size = size
    ) |>
      df0(nrows = size) |>
      vctrs::vec_restore(to = data)
  }
  data
}

S7::method(
  bioc_init,
  signature = NULL
) <- function(x, size = 0L, na = TRUE, ...) {
  NULL
}

s4_init <- function(object, size = 0L, na = TRUE) {
  s4_class <- methods::getClass(class(object))
  if (s4_class@virtual) {
    stop("Cannot init virtual class")
  }
  class_name <- s4_class@className
  default_slots <- s4_class@slots
  required_slots <- S4Vectors::parallel_slot_names(object)
  required_slots <- default_slots[required_slots]
  optional_slots <- default_slots[
    !names(default_slots) %in% names(required_slots)
  ]

  attrs <- lapply(names(default_slots), \(name) slot(object, name))
  names(attrs) <- names(default_slots)
  # a cheaky solution is to just take the data
  # on the provided object as a valid template...
  # perhaps in the future, the optional_slots should do
  # lapply(attrs[names(optional_slots)], bioc_init, size = 0L)
  # The downside however, if the below "new" call fails,
  # I'm unsure of how the caller can retry except with the data
  # on the object already
  optional_slots <- attrs[names(optional_slots)]
  required_slots <- map2(
    required_slots,
    attrs[names(required_slots)],
    function(def, obj) {
      bioc_init(obj, size = size, na = na)
    }
  )
  do.call(
    methods::new,
    c(
      list(Class = class_name),
      required_slots,
      optional_slots
    )
  )
}

try_s4_init <- function(object, size = 0L, na = TRUE) {
  tryCatch(
    s4_init(object, size = size, na = na),
    error = function(cnd) {
      failed_class <- paste0(class(object), collapse = "/")
      if (na) {
        # retry with na = FALSE
        # if it succeeds, register fast path of no na method
        res <- try_s4_init(object, size = size, na = FALSE)
        S7::method(bioc_init, methods::getClass(failed_class)) <- .init_s4_no_na
        return(res)
      }
      rlang::abort(
        c(
          sprintf(
            "Failed to initialize object of class <%s> and size '%i'",
            failed_class,
            size
          ),
          i = sprintf(
            "consider registering a `bioc_init()` method for <%s>:",
            failed_class
          ),
          i = sprintf(
            "S7::method(biocmask::bioc_init, methods::getClass(\"%s\")) <- function(object, size = 0L, na = TRUE) {...}",
            failed_class
          )
        ),
        parent = cnd
      )
    }
  )
}


S7::method(
  bioc_init,
  signature = class_s4_vec
) <- function(x, size = 0L, na = TRUE, ...) {
  try_s4_init(object = x, size = size, na = na)
}


# S7::method(
#   bioc_init,
# ) <- function(x, size = 0L, ...) {
#   f <- rep(NA_integer_, size)
#   levels(f) <- levels(x)
#   class(f) <- "factor"
#   f
# }
#
#
# S7::method(
#   bioc_init,
#
# ) <- function(x, size = 0L, ...) {
#   f <- rep(NA_integer_, size)
#   levels(f) <- levels(x)
#   class(f) <- c("ordered", "factor")
#   f
# }

S7::method(
  bioc_init,
  signature = class_Rle
) <- function(x, size = 0L, na = TRUE, ...) {
  out <- S4Vectors::Rle(
    values = bioc_init(S4Vectors::runValue(x), size = size, na = na)
  )
  bioc_init_mcols(to = out, from = x, size = size, na = na)
}

# S7::method(
#   bioc_init,
#   signature = class_df
# ) <- function(x, size = 0L, ...) {
#   df <- vector("list", ncol(x))
#   names(df) <- names(x)
#   for (name in names(df)) {
#     df[[name]] <- bioc_init(x[[name]], size = size)
#   }
#   .rownames <- attr(x, "row.names")
#   attr(df, "row.names") <- if (
#     is.null(.rownames) ||
#       length(.rownames) != size
#   ) {
#     .set_row_names(size)
#   } else {
#     .rownames
#   }
#   class(df) <- "data.frame"
#   df
# }

bioc_init_mcols <- function(to, from, size, na = TRUE) {
  from_mcols <- mcols(from)
  if (!is.null(from_mcols)) {
    from_mcols <- bioc_init_DF(from_mcols, size = size, na = na)
  }
  S4Vectors::mcols(to) <- from_mcols
  to
}

bioc_init_DF <- function(x, size = 0L, na = TRUE, ...) {
  n <- ncol(x)
  df <- vector("list", n)
  names(df) <- names(x)
  for (name in names(df)) {
    df[[name]] <- bioc_init(x[[name]], size = size, na = na)
  }
  .rownames <- rownames(x)
  .rownames <- if (length(.rownames) != size) {
    NULL
  }
  out <- new_DF(
    .data = df,
    rownames = .rownames,
    nrows = size
  )
  if (!is.null(mcols <- S4Vectors::mcols(x))) {
    S4Vectors::mcols(out) <- mcols
  }
  out
}

S7::method(
  bioc_init,
  signature = class_DF
) <- bioc_init_DF


.init_s4_no_na <- function(x, size = 0L, na = TRUE, ...) {
  if (na) {
    rlang::warn(
      sprintf("Cannot initialize missing values for `%s` object", class(x))
    )
    na <- FALSE
  }
  s4_init(x, size = size, na = na)
}

S7::method(
  bioc_init,
  S7::new_union(
    methods::getClass("IRanges", where = "IRanges"),
    methods::getClass("IPos", where = "IRanges")
  )
) <- .init_s4_no_na
