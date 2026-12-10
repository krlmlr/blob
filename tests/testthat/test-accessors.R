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

test_that("`[<-` makes elements missing when inserting `NA`", {
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[2] <- NA
  expect_identical(x, blob(as.raw(1), NULL, as.raw(3)))
  expect_identical(is.na(x), c(FALSE, TRUE, FALSE))

  # Recycled
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[2:3] <- NA
  expect_identical(x, blob(as.raw(1), NULL, NULL))

  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[c(1, 3)] <- c(NA, NA)
  expect_identical(x, blob(NULL, as.raw(2), NULL))

  # By name, keeping names
  x <- blob(a = as.raw(1), b = as.raw(2))
  x["b"] <- NA
  expect_identical(x, blob(a = as.raw(1), b = NULL))

  # OOB
  x <- blob(as.raw(1))
  x[3] <- NA
  expect_identical(x, blob(as.raw(1), NULL, NULL))
})

test_that("`[[<-` makes the element missing when inserting `NA`", {
  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  x[[2]] <- NA
  expect_identical(x, blob(as.raw(1), NULL, as.raw(3)))
  expect_null(x[[2]])

  x <- blob(a = as.raw(1), b = as.raw(2))
  x[["b"]] <- NA
  expect_identical(x, blob(a = as.raw(1), b = NULL))

  # OOB
  x <- blob(as.raw(1))
  x[[2]] <- NA
  expect_identical(x, blob(as.raw(1), NULL))
})

test_that("`$<-` makes the element missing when inserting `NA`", {
  x <- blob(a = as.raw(1), b = as.raw(2))
  x$b <- NA
  expect_identical(x, blob(a = as.raw(1), b = NULL))

  # OOB
  x <- blob(a = as.raw(1))
  x$b <- NA
  expect_identical(x, blob(a = as.raw(1), b = NULL))
})

test_that("inserting `NA` works in a data frame column and with `replace()`", {
  df <- data.frame(id = 1:3)
  df$x <- blob(as.raw(1), as.raw(2), as.raw(3))
  df$x[2] <- NA
  expect_identical(df$x, blob(as.raw(1), NULL, as.raw(3)))

  df[3, "x"] <- NA
  expect_identical(df$x, blob(as.raw(1), NULL, NULL))

  x <- blob(as.raw(1), as.raw(2), as.raw(3))
  expect_identical(replace(x, 2, NA), blob(as.raw(1), NULL, as.raw(3)))
})

test_that("inserting `NA` agrees with the other ways to insert missing values", {
  x <- blob(a = as.raw(1), b = as.raw(2), c = as.raw(3))
  expected <- blob(a = as.raw(1), b = NULL, c = as.raw(3))

  y <- x
  y[2] <- NA
  expect_identical(y, expected)

  expect_identical(vec_assign(x, 2, NA), expected)

  y <- x
  is.na(y) <- 2
  expect_identical(y, expected)

  y <- x
  y[2] <- list(NULL)
  expect_identical(y, expected)

  y <- x
  y[2] <- blob(NULL)
  expect_identical(y, expected)

  expect_identical(c(blob(as.raw(1)), NA), blob(as.raw(1), NULL))
})

test_that("only an untyped `NA` is special when inserting", {
  x <- blob(as.raw(1), as.raw(2))

  expect_error(x[1] <- NA_integer_, class = "vctrs_error_incompatible")
  expect_error(x[1] <- NA_character_, class = "vctrs_error_incompatible")
  expect_error(x[[1]] <- NA_integer_, class = "vctrs_error_incompatible")
  expect_error(x[[1]] <- NA_character_, class = "vctrs_error_incompatible")
  expect_error(x[1:2] <- c(TRUE, NA), class = "vctrs_error_incompatible")
  expect_error(x[1] <- "a", class = "vctrs_error_incompatible")
  expect_error(x[1] <- logical())
  expect_error(x[[1]] <- logical(), class = "vctrs_error_incompatible")

  x[[1]] <- raw()
  expect_identical(x, blob(raw(), as.raw(2)))
  x[[1]] <- as.raw(3:4)
  expect_identical(x, blob(as.raw(3:4), as.raw(2)))
  x[1:2] <- as.raw(5:6)
  expect_identical(x, blob(as.raw(5), as.raw(6)))
})

test_that("`[[<-` and `$<-` only treat a single `NA` as missing", {
  x <- blob(a = as.raw(1), b = as.raw(2))
  x[[2]] <- c(NA, NA)
  expect_identical(x, blob(a = as.raw(1), b = raw(2)))

  x <- blob(a = as.raw(1), b = as.raw(2))
  x$b <- c(NA, NA)
  expect_identical(x, blob(a = as.raw(1), b = raw(2)))
})

test_that("an `NA` with dimensions is not special when inserting", {
  x <- blob(a = as.raw(1), b = as.raw(2))

  expect_error(x[2] <- matrix(NA), class = "vctrs_error_incompatible")
  expect_error(x[[2]] <- matrix(NA), class = "vctrs_error_incompatible")
  expect_error(x$b <- matrix(NA), class = "vctrs_error_incompatible")
  expect_identical(x, blob(a = as.raw(1), b = as.raw(2)))
})

test_that("inserting an unspecified vector makes elements missing", {
  x <- blob(a = as.raw(1), b = as.raw(2), c = as.raw(3))
  x[2] <- vctrs::unspecified(1)
  expect_identical(x, blob(a = as.raw(1), b = NULL, c = as.raw(3)))

  x <- blob(a = as.raw(1), b = as.raw(2), c = as.raw(3))
  x[2:3] <- vctrs::unspecified(2)
  expect_identical(x, blob(a = as.raw(1), b = NULL, c = NULL))

  x <- blob(a = as.raw(1), b = as.raw(2), c = as.raw(3))
  x[[2]] <- vctrs::unspecified(1)
  expect_identical(x, blob(a = as.raw(1), b = NULL, c = as.raw(3)))

  x <- blob(a = as.raw(1), b = as.raw(2), c = as.raw(3))
  x$b <- vctrs::unspecified(1)
  expect_identical(x, blob(a = as.raw(1), b = NULL, c = as.raw(3)))
})

test_that("`[[<-` without an index fails as for a list when inserting `NA`", {
  x <- blob(as.raw(1), as.raw(2))
  y <- list(as.raw(1), as.raw(2))

  expect_error(
    x[[]] <- NA,
    conditionMessage(tryCatch(y[[]] <- NA, error = identity)),
    fixed = TRUE
  )
  expect_identical(x, blob(as.raw(1), as.raw(2)))

  # `[<-` without an index assigns to all elements
  x[] <- NA
  expect_identical(x, blob(NULL, NULL))
})

test_that("inserting `NA` works in a tibble column", {
  skip_if_not_installed("tibble")

  df <- tibble::tibble(id = 1:3, x = blob(as.raw(1), as.raw(2), as.raw(3)))
  df$x[2] <- NA
  expect_identical(df$x, blob(as.raw(1), NULL, as.raw(3)))

  df[3, "x"] <- NA
  expect_identical(df$x, blob(as.raw(1), NULL, NULL))

  df[[1, "x"]] <- NA
  expect_identical(df$x, blob(NULL, NULL, NULL))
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
