# From R 4.3.0, base R's matching functions
# (`match()`, `%in%`, `setdiff()`, `merge()`, ...)
# compare the result of `mtfrm()` for classed objects.
# The default method uses `as.character()`,
# which is the same for all non-missing blobs.
# Returns the hexadecimal representation of each element,
# `NA` for a missing element and `""` for a zero-length element.
# The generic exists from R 4.2.0, where `match()` already compares blobs
# by content without a method, so the method is only registered from R 4.3.0.
# The key is twice the size of the blob:
# `vctrs::vec_match()` and `vctrs::vec_in()` compare the bytes directly
# and are the faster choice for large blobs.
#' @rawNamespace if (getRversion() >= "4.3.0") S3method(mtfrm, blob)
#' @exportS3Method NULL
mtfrm.blob <- function(x) {
  vapply(
    vec_data(x),
    function(elt) {
      if (is.null(elt)) {
        NA_character_
      } else {
        rawToChar(hex_digits[, as.integer(elt) + 1L])
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# The two hexadecimal digits of each byte value, one column per value.
hex_digits <- vapply(
  as.raw(0:255),
  function(byte) charToRaw(as.character(byte)),
  raw(2)
)
