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
  if (is_untyped_na(value) && is_element_index(i)) {
    # `[[<-` removes the element if passed `NULL`
    x[i] <- list(NULL)
    return(x)
  }
  NextMethod()
}

#' @export
`$<-.blob` <- function(x, i, value) {
  if (is_untyped_na(value)) {
    # `$<-` removes the element if passed `NULL`
    x[i] <- list(NULL)
    return(x)
  }
  NextMethod()
}

is_untyped_na <- function(x) {
  is.logical(x) && !is.object(x) && length(x) > 0 && all(is.na(x))
}

is_element_index <- function(i) {
  is_string(i) || (is_scalar_integerish(i) && isTRUE(i >= 1))
}
