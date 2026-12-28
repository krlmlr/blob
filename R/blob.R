setOldClass(c("blob", "vctrs_list_of", "vctrs_vctr"))

#' Construct a blob object
#'
#' `new_blob()` is a low-level constructor that takes a list of raw vectors.
#' `blob()` constructs a blob from individual raw vectors.
#' `as_blob()` and `is_blob()` are simple forwarders to [vctrs::vec_cast()] and [inherits()], respectively.
#'
#' @section Missing values:
#' A missing element of a blob is represented by `NULL`,
#' and [is.na()] detects it.
#' `c(x, NA)`, `as_blob(NA)` and `as_blob(NA_character_)`
#' create a missing element.
#'
#' To make an existing element missing, use one of:
#'
#' - `x[i] <- list(NULL)`,
#' - `x[i] <- blob(NULL)`,
#' - `is.na(x) <- i`,
#' - `x <- vctrs::vec_assign(x, i, NA)`, see [vctrs::vec_assign()].
#'
#' Assigning a bare `NA` with `[<-`, `[[<-` or `$<-`
#' does *not* make an element missing.
#' `x[i] <- NA`, `x[[i]] <- NA` and `x$name <- NA`
#' store a single zero byte instead,
#' for which `is.na()` is `FALSE`.
#' Blobs inherit these assignment methods from [vctrs::list_of()].
#' The methods cast the value to a raw vector,
#' and a raw vector has no missing value,
#' so that `NA` becomes `as.raw(0)`.
#' The same holds for code that assigns this way,
#' such as [replace()] or `df$x[i] <- NA` for a blob column.
#'
#' Assigning a literal `NULL` with `[<-`, `[[<-` or `$<-`
#' removes the elements and shortens the blob, as for a list.
#'
#' @seealso [as.blob()] for the legacy interface for specifying casts.
#'
#' @param ... Individual raw vectors
#' @param x A list of raw vectors, or other object to coerce
#' @export
#' @examples
#' x1 <- charToRaw("Good morning")
#' x2 <- as.raw(c(0x48, 0x65, 0x6c, 0x6c, 0x6f))
#'
#' new_blob(list(x1, x2))
#' blob(x1, x2)
#'
#' as.blob(c("Good morning", "Good evening"))
#'
#' # A missing element is `NULL`, assign it with `list(NULL)` or `is.na<-`
#' x <- blob(x1, x2)
#' x[2] <- list(NULL)
#' x
#' is.na(x)
#'
#' # Assigning a bare `NA` stores a zero byte, not a missing element
#' x[1] <- NA
#' x[[1]]
#' is.na(x)
blob <- function(...) {
  x <- list2(...)
  validate_blob(x)
  new_blob(x)
}

#' @export
#' @rdname blob
new_blob <- function(x = list()) {
  new_list_of(x, ptype = raw(), class = "blob")
}

#' @export
#' @rdname blob
validate_blob <- function(x) {
  x_arg <- as_label(enexpr(x))
  check_raw_list(x, x_arg)
}

check_raw_list <- function(x, x_arg) {
  if (!is_raw_list(x)) {
    stop("`", x_arg, "` must be a list of raw vectors", call. = FALSE)
  }
}

#' @export
#' @rdname blob
as_blob <- function(x) {
  vec_cast(x, new_blob())
}

#' @export
#' @rdname blob
is_blob <- function(x) {
  vec_is(x, new_blob())
}

#' Deprecated generic
#'
#' The `as.blob()` generic has been deprecated in favor of the [as_blob()] function (for users)
#' and the [vec_cast.blob()] method (for implementers).
#' Implement a `vec_cast.blob.myclass()` method to support coercing objects of your class to blobs.
#' See [vctrs::vec_cast()] for more detail.
#'
#' @param x An object.
#' @param ... Passed on to methods.
#'
#' @export
#' @keywords internal
as.blob <- function(x, ...) {
  signal_soft_deprecated("as.blob() is deprecated, use as_blob().")
  UseMethod("as.blob")
}

#' @export
as.blob.default <- function(x, ...) {
  as_blob(x)
}
