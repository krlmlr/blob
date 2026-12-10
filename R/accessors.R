# The methods inherited from <list_of> cast the value to `raw()`,
# and a missing value cast to `raw()` is a zero byte.
# An untyped `NA` means a missing element, as it does for `vec_assign()`.

#' @export
`[<-.blob` <- function(x, i, value) {
  if (is_untyped_na(value)) {
    value <- vector("list", length(value))
  }
  NextMethod()
}

#' @export
`[[<-.blob` <- function(x, i, value) {
  # A logical, fractional or `NA` index falls through unchanged
  if (is_untyped_na(value, 1L) && !missing(i) && is_element_index(i)) {
    # `[[<-` removes the element if passed `NULL`
    x[i] <- list(NULL)
    return(x)
  }
  NextMethod()
}

#' @export
`$<-.blob` <- function(x, i, value) {
  if (is_untyped_na(value, 1L)) {
    # `$<-` removes the element if passed `NULL`
    x[i] <- list(NULL)
    return(x)
  }
  NextMethod()
}

# A bare logical vector or a <vctrs_unspecified>, without dimensions,
# that holds only `NA`, optionally of size `n`
is_untyped_na <- function(x, n = NULL) {
  is.logical(x) &&
    (!is.object(x) || inherits(x, "vctrs_unspecified")) &&
    is.null(dim(x)) &&
    length(x) > 0 &&
    (is.null(n) || length(x) == n) &&
    all(is.na(x))
}

is_element_index <- function(i) {
  is_string(i) || (is_scalar_integerish(i) && isTRUE(i >= 1))
}
