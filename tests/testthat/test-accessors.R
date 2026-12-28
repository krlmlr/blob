test_that("subsetting blob returns blob", {
  x <- blob(!!!as.raw(1:5))
  expect_s3_class(x[1], "blob")
})

test_that("subsetting can return NA", {
  x <- blob(!!!as.raw(1:5))
  expect_identical(x[NA_integer_], blob(NULL))
  expect_identical(x[c(5, NA)], blob(as.raw(5L), NULL))
})

test_that("subset assignment works", {
  x <- blob(!!!as.raw(1:5))
  x[3] <- blob(raw(1))
  expect_identical(x, blob(!!!as.raw(c(1:2, 0L, 4:5))))
  x[[4]] <- raw(1)
  expect_identical(x, blob(!!!as.raw(c(1:2, 0L, 0L, 5L))))
  x[7] <- blob(raw(1))
  expect_identical(x, blob(!!!as.raw(c(1:2, 0L, 0L, 5L)), NULL, raw(1)))
})

test_that("can't insert objects of incorrect type", {
  x <- blob(!!!as.raw(1:5))

  expect_error(
    x[[1]] <- 1,
    regexp = "Can't convert `value` <double> to <raw>",
    class = "vctrs_error_incompatible",
    fixed = TRUE
  )
  expect_error(
    x[1] <- 1,
    regexp = "Can't convert `X[[i]]` <double> to <raw>",
    class = "vctrs_error_incompatible",
    fixed = TRUE
  )
})

test_that("can insert raw", {
  x <- blob(!!!as.raw(1:2))

  x[[1]] <- as.raw(0)
  x[2] <- list(as.raw(0))

  expect_equal(x, blob(as.raw(0), as.raw(0)))
})

test_that("`[<-` can insert missing values", {
  # With `list(NULL)`
  x <- blob(raw(1), raw(2), raw(3))
  x[c(1, 3)] <- list(NULL)
  expect_identical(x, blob(NULL, raw(2), NULL))

  # With `blob(NULL)`
  x <- blob(raw(1), raw(2), raw(3))
  x[c(1, 3)] <- blob(NULL)
  expect_identical(x, blob(NULL, raw(2), NULL))
})

test_that("`is.na<-` and `vec_assign()` can insert missing values", {
  # `is.na<-` takes a numeric index from vctrs 0.3.0
  skip_if_not_installed("vctrs", "0.3.0")

  x <- blob(raw(1), raw(2), raw(3))
  is.na(x) <- c(1, 3)
  expect_identical(x, blob(NULL, raw(2), NULL))

  x <- blob(raw(1), raw(2), raw(3))
  x <- vctrs::vec_assign(x, c(1, 3), NA)
  expect_identical(x, blob(NULL, raw(2), NULL))
  expect_identical(is.na(x), c(TRUE, FALSE, TRUE))
})

test_that("casting and combining `NA` gives a missing element", {
  expect_identical(as_blob(NA), blob(NULL))
  expect_identical(c(blob(raw(1)), NA), blob(raw(1), NULL))
})

# Assigning a logical `NA` with `[<-`, `[[<-` or `$<-` stores a zero byte.
# It does not make the element missing.
# <blob> inherits these methods from <list_of>.
# They cast the value to <raw>, which has no missing value.
# The tests below pin this on purpose, they do not endorse it.
# tidyverse/blob#65 decided that <blob> keeps the inherited semantics,
# and adds no assignment methods of its own.
# r-lib/vctrs#1726 proposes an "atomic list" class,
# for which `x[1] <- NA` would assign a missing element.
# Use `list(NULL)`, `blob(NULL)`, `is.na<-` or `vec_assign()` instead.

test_that("`[<-` stores a zero byte when inserting a logical `NA`", {
  # Inherited from <list_of> and pinned on purpose, see the comment above
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[2] <- NA
  expect_identical(x, blob(as.raw(1), as.raw(0), as.raw(3)))
  expect_identical(is.na(x), c(FALSE, FALSE, FALSE))

  # `NA` is chopped and each piece is cast
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[2:3] <- NA
  expect_identical(x, blob(as.raw(1), as.raw(0), as.raw(0)))
  expect_identical(is.na(x), c(FALSE, FALSE, FALSE))

  # By name
  x <- blob(a = as.raw(1), b = as.raw(2))
  x["b"] <- NA
  expect_identical(x, blob(a = as.raw(1), b = as.raw(0)))
})

test_that("`[[<-` stores a zero byte when inserting a logical `NA`", {
  # Inherited from <list_of> and pinned on purpose, see the comment above
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[[2]] <- NA
  expect_identical(x, blob(as.raw(1), as.raw(0), as.raw(3)))
  expect_identical(is.na(x), c(FALSE, FALSE, FALSE))

  x <- blob(a = as.raw(1), b = as.raw(2))
  x[["b"]] <- NA
  expect_identical(x, blob(a = as.raw(1), b = as.raw(0)))
})

test_that("`$<-` stores a zero byte when inserting a logical `NA`", {
  # Inherited from <list_of> and pinned on purpose, see the comment above
  x <- blob(a = as.raw(1), b = as.raw(2), c = as.raw(3))
  x$b <- NA
  expect_identical(x, blob(a = as.raw(1), b = as.raw(0), c = as.raw(3)))
  expect_identical(is.na(x), c(FALSE, FALSE, FALSE))
})

test_that("`replace()` stores a zero byte when inserting a logical `NA`", {
  # Inherited from <list_of> and pinned on purpose, see the comment above
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  out <- replace(x, 2, NA)
  expect_identical(out, blob(as.raw(1), as.raw(0), as.raw(3)))
  expect_identical(is.na(out), c(FALSE, FALSE, FALSE))
})

test_that("a logical `NA` stores a zero byte in a data frame column", {
  # Inherited from <list_of> and pinned on purpose, see the comment above
  df <- data.frame(id = 1:3)
  df$x <- blob(as.raw(1), as.raw(2), as.raw(3))
  df$x[2] <- NA
  expect_identical(df$x, blob(as.raw(1), as.raw(0), as.raw(3)))
  expect_identical(is.na(df$x), c(FALSE, FALSE, FALSE))

  # The supported way
  df$x[2] <- list(NULL)
  expect_identical(df$x, blob(as.raw(1), NULL, as.raw(3)))
  expect_identical(is.na(df$x), c(FALSE, TRUE, FALSE))
})

test_that("`[<-` shrinks the blob when inserting literal `NULL`", {
  # Because <blob> is implemented on <list_of> and inherits all list-like
  # qualities, for better or worse

  # `<list_of>` method threw an incomprehensible error before this
  skip_if_not_installed("vctrs", "0.6.5.9000")

  x <- blob(raw(1), raw(2))
  x[1] <- NULL
  expect_identical(x, blob(raw(2)))

  x <- blob(raw(1), raw(2), raw(3))
  x[2:3] <- NULL
  expect_identical(x, blob(raw(1)))

  # By name
  x <- blob(a = raw(1), b = raw(2), c = raw(3))
  x[c("b", "c")] <- NULL
  expect_identical(x, blob(a = raw(1)))

  # OOB
  x <- blob(raw(1))
  x[2] <- NULL
  expect_identical(x, blob(raw(1)))
})

test_that("`[[<-` shrinks the blob when inserting literal `NULL`", {
  # Because <blob> is implemented on <list_of> and inherits all list-like
  # qualities, for better or worse

  # `<list_of>` avoided shrinking the list before this, but we've changed that
  # to better align with base R lists
  skip_if_not_installed("vctrs", "0.6.5.9000")

  x <- blob(raw(1), raw(2))
  x[[1]] <- NULL
  expect_identical(x, blob(raw(2)))

  x <- blob(a = raw(1), b = raw(2), c = raw(3))
  x[["b"]] <- NULL
  expect_identical(x, blob(a = raw(1), c = raw(3)))

  # OOB
  x <- blob(raw(1))
  x[[2]] <- NULL
  expect_identical(x, blob(raw(1)))
})

test_that("`$<-` shrinks the blob when inserting literal `NULL`", {
  # Because <blob> is implemented on <list_of> and inherits all list-like
  # qualities, for better or worse

  x <- blob(a = raw(1), b = raw(2), c = raw(3))
  x$b <- NULL
  expect_identical(x, blob(a = raw(1), c = raw(3)))

  # OOB
  x <- blob(a = raw(1))
  x$b <- NULL
  expect_identical(x, blob(a = raw(1)))
})

test_that("can combine", {
  expect_identical(
    c(blob(raw(4), raw(5)), blob(raw(7))),
    blob(raw(4), raw(5), raw(7))
  )
  expect_identical(
    # Doesn't work with c()
    vec_c(list(raw(4), raw(5)), blob(raw(7))),
    blob(raw(4), raw(5), raw(7))
  )
  expect_identical(
    vec_c(list(raw(7)), blob(raw(4), raw(5)), list(raw(7))),
    blob(raw(7), raw(4), raw(5), raw(7))
  )
  expect_identical(
    vec_c(NA, blob()),
    blob(NULL)
  )
  expect_identical(
    c(blob(), NA),
    blob(NULL)
  )
  expect_error(
    c(blob(raw(4), raw(5)), raw(7))
  )
  expect_error(
    c(blob(raw(4), raw(5)), 7)
  )
})
