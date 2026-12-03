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
