# log_registration <- function(pkg) {
#   if (isTRUE(getOption("biocmask.verbose", FALSE))) {
#     rlang::inform(sprintf("registering methods for `%s`", pkg))
#   }
# }
register_with_package <- function(pkg, fn) {
  force(fn)
  force(pkg)
  f <- function(...) {
    fn()
  }
  if (isNamespaceLoaded(pkg)) {
    f()
  } else {
    setHook(packageEvent(pkg, "onLoad"), f)
  }
  invisible(NULL)
}


register_granges_init <- function() {
  S7::method(
    bioc_init,
    methods::getClass("GRanges", where = "GenomicRanges")
  ) <- function(x, n = 1L, na = TRUE, ...) {
    out <- GenomicRanges::GRanges(
      seqnames = S4Vectors::Rle(
        values = "NA",
        lengths = n
      ),
      ranges = bioc_init(IRanges::ranges(x), n = n),
      strand = S4Vectors::Rle(
        values = factor("*", levels = c("+", "-", "*")),
        lengths = n
      )
    )
    bioc_init_mcols(to = out, from = x, n = n)
  }
}
