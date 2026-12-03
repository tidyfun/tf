test_that("tf_where basics work", {
  lin <- 1:2 *
    tfd(seq(-1, 1, length.out = 11), seq(-1, 1, length.out = 11)) +
    c(0, 0.1)
  expect_equal(
    tf_where(lin, value %inr% c(-1, -0.5)),
    list(c(-1.0, -0.8, -0.6), c(-0.4))
  )
  expect_equal(
    tf_where(lin, value > 0, "first"),
    c(0.2, 0)
  )
  expect_equal(
    tf_where(lin, value < 0, "last"),
    c(-0.2, -0.2)
  )
  expect_equal(
    tf_where(lin, value <= 0, "range"),
    data_frame(begin = -1, end = c(0, -0.2))
  )
  expect_equal(
    tf_where(lin, value < -1.5, "any"),
    c(FALSE, TRUE)
  )
  expect_identical(
    tf_where(lin, value < -1.5, "any"),
    tf_anywhere(lin, value < -1.5)
  )
  expect_equal(
    tf_where(lin, value < -2),
    list(numeric(0), numeric(0))
  )
  # scalar conditions recycle to all args, as under the old subset() semantics
  expect_equal(
    tf_where(lin, mean(value) < 0.05),
    list(tf_arg(lin), numeric(0))
  )
  expect_error(tf_where(lin, value + 1), "logical")
})

test_that("tf_where(return = 'range') with names matching rbind() formals (#322)", {
  y <- tfd(rbind(1:3, 4:6), arg = 1:3)
  names(y) <- c("deparse.level", "make.row.names")
  ranges <- tf_where(y, value > 2, "range")
  expect_identical(dim(ranges), c(2L, 2L))
  expect_named(ranges, c("begin", "end"))
  expect_identical(rownames(ranges), names(y))
  expect_equal(ranges$begin, c(3, 1))
  expect_equal(ranges$end, c(3, 3))
  expect_equal(
    tf_where(y, value > 2),
    list(deparse.level = 3L, make.row.names = 1:3)
  )
})

test_that("tf_where(return = 'range') row names for other names are as before (#322)", {
  x <- tfd(rbind(1:3, 4:6, 7:9), arg = 1:3)
  # expected row names: output of tf 0.5.1 (before #322)
  patterns <- list(
    list(names = NULL, rows = 1:3),
    list(names = c("a", "b", "c"), rows = c("a", "b", "c")),
    list(names = c("", "", ""), rows = 1:3),
    list(names = c("a", "", "c"), rows = c("a", "", "c")),
    list(names = c("a", "a", "b"), rows = c("a", "a.1", "b")),
    list(names = c("a", NA, "c"), rows = c("a", "", "c"))
  )
  for (p in patterns) {
    names(x) <- p$names
    ranges <- tf_where(x, value > 2, "range")
    expect_identical(attr(ranges, "row.names"), p$rows)
    expect_identical(ranges$begin, c(3L, 1L, 1L))
    expect_identical(ranges$end, c(3L, 3L, 3L))
  }
})
