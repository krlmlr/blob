test_that("match() compares blobs by content", {
  x <- blob(as.raw(1), as.raw(c(1, 2)), as.raw(1), as.raw(c(2, 1)))
  expect_identical(match(x, x), c(1L, 2L, 1L, 4L))
  expect_identical(match(blob(as.raw(c(9, 9))), blob(as.raw(1))), NA_integer_)
  expect_identical(
    match(blob(as.raw(c(1, 2)), as.raw(3)), x, nomatch = 0L),
    c(2L, 0L)
  )
})

test_that("%in% compares blobs by content", {
  expect_false(blob(as.raw(2)) %in% blob(as.raw(1)))
  expect_identical(
    blob(as.raw(1), as.raw(2), as.raw(c(1, 2))) %in%
      blob(as.raw(c(1, 2)), as.raw(1)),
    c(TRUE, FALSE, TRUE)
  )
})

test_that("match() and %in% distinguish missing and zero-length elements", {
  x <- blob(as.raw(1), as.raw(c(1, 2)), NULL, raw(0), as.raw(1), NULL)
  expect_identical(match(x, x), c(1L, 2L, 3L, 4L, 1L, 3L))
  expect_identical(match(blob(NULL, raw(0), as.raw(0)), x), c(3L, 4L, NA))
  expect_identical(blob(NULL, raw(0)) %in% blob(as.raw(1)), c(FALSE, FALSE))
  expect_identical(blob(NULL, raw(0)) %in% blob(raw(0)), c(FALSE, TRUE))
  expect_identical(blob(NULL, raw(0)) %in% blob(NULL), c(TRUE, FALSE))
})

test_that("match() distinguishes elements with the same concatenated bytes", {
  x <- blob(as.raw(c(0x01, 0x23)), as.raw(0x01), as.raw(0x23), as.raw(0x12))
  expect_identical(match(x, x), 1:4)
})

test_that("match() ignores names", {
  x <- blob(a = as.raw(1), b = as.raw(2))
  expect_identical(match(blob(c = as.raw(2)), x), 2L)
})

test_that("mtfrm() returns the hexadecimal digits of each element", {
  skip_if_not(exists("mtfrm", baseenv()))
  mtfrm <- get("mtfrm", baseenv())

  x <- blob(
    NULL,
    raw(0),
    as.raw(0x00),
    as.raw(0xff),
    as.raw(c(0x00, 0x0a, 0x10, 0x7f, 0x80, 0xff)),
    a = as.raw(c(0xde, 0xad, 0xbe, 0xef))
  )
  expect_identical(
    mtfrm.blob(x),
    c(NA, "", "00", "ff", "000a107f80ff", "deadbeef")
  )
  expect_identical(mtfrm.blob(blob()), character())
  expect_identical(
    mtfrm.blob(blob(as.raw(0:255))),
    paste(sprintf("%02x", 0:255), collapse = "")
  )
  skip_if_not(getRversion() >= "4.3.0")
  expect_identical(mtfrm(x), mtfrm.blob(x))
})

test_that("vec_match() and vec_in() agree with match() and %in%", {
  x <- blob(as.raw(1), as.raw(c(1, 2)), NULL, raw(0), as.raw(1), NULL)
  table <- blob(raw(0), as.raw(c(1, 2)), NULL, as.raw(3))
  expect_identical(match(x, x), vec_match(x, x))
  expect_identical(match(x, table), vec_match(x, table))
  expect_identical(x %in% table, vec_in(x, table))
})

test_that("setdiff(), union() and intersect() compare blobs by content", {
  x <- blob(as.raw(1), as.raw(c(1, 2)), NULL, raw(0), as.raw(1), NULL)
  y <- blob(as.raw(1), raw(0), as.raw(3))

  expect_identical(setdiff(x, x[1]), blob(as.raw(c(1, 2)), NULL, raw(0)))
  expect_identical(setdiff(x, y), blob(as.raw(c(1, 2)), NULL))
  expect_identical(intersect(x, y), blob(as.raw(1), raw(0)))
  expect_identical(
    union(x, y),
    blob(as.raw(1), as.raw(c(1, 2)), NULL, raw(0), as.raw(3))
  )
})

test_that("merge() joins on the content of a blob key", {
  x <- data.frame(v = 1:3)
  x$k <- blob(as.raw(1), as.raw(2), as.raw(c(1, 2)))
  y <- data.frame(w = c("a", "b", "c"))
  y$k <- blob(as.raw(2), as.raw(9), as.raw(c(1, 2)))

  out <- merge(x, y, by = "k")
  out <- out[order(out$v), ]
  expect_identical(out$k, blob(as.raw(2), as.raw(c(1, 2))))
  expect_identical(out$v, 2:3)
  expect_identical(out$w, c("a", "c"))

  expect_identical(nrow(merge(x, y, by = "k", all = TRUE)), 4L)
})
