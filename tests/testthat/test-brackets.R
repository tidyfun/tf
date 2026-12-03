test_that("matrix indexing extracts (function, arg) pairs", {
  set.seed(42)
  x <- tf_rgp(5, arg = 1:5)
  x_mat <- as.matrix(x)

  # diagonal extraction matches as.matrix result
  idx <- cbind(1:5, 1:5)
  result <- x[idx]
  expect_equal(result, unname(x_mat[idx]))

  # single pair
  result <- x[cbind(1, 3)]
  expect_equal(result, unname(x_mat[cbind(1, 3)]))

  # arbitrary pairs
  idx <- cbind(c(1, 3, 5), c(2, 4, 1))
  result <- x[idx]
  expect_equal(result, unname(x_mat[idx]))
})

test_that("matrix indexing works with non-integer arg values", {
  set.seed(42)
  x <- tf_rgp(3, arg = seq(0, 1, length.out = 11))

  # interpolated arg values
  idx <- cbind(1:3, c(0.15, 0.55, 0.85))
  result <- x[idx]
  expect_length(result, 3)
  expect_type(result, "double")

  # should match individual evaluations
  expect_equal(result[1], x[1, 0.15][1])
  expect_equal(result[2], x[2, 0.55][1])
  expect_equal(result[3], x[3, 0.85][1])
})

test_that("matrix indexing errors for invalid inputs", {
  set.seed(42)
  x <- tf_rgp(3, arg = 1:5)

  # wrong number of columns
  expect_error(x[cbind(1:3, 1:3, 1:3)])

  # out-of-bounds row index
  expect_error(x[cbind(10, 1)])

  # j must not be given when i is a matrix
  expect_error(x[cbind(1:3, 1:3), 1:5])
})

test_that("matrix indexing respects interpolate = FALSE", {
  x <- tfd(1:5, arg = 1:5)

  # on-grid: returns value; off-grid: returns NA with warning
  expect_warning(
    result <- x[cbind(c(1, 1), c(3, 3.5)), interpolate = FALSE],
    "NA"
  )
  expect_equal(result[1], 3)
  expect_true(is.na(result[2]))
})

test_that("missing j with explicit matrix= evaluates on default grid", {
  set.seed(42)
  x <- tf_rgp(5, arg = 1:5)

  # matrix = FALSE defaults j to tf_arg(x), returns list of data.frames
  result <- x[1:3, , matrix = FALSE]
  expected <- x[1:3, tf_arg(x), matrix = FALSE]
  expect_identical(result, expected)

  # matrix = TRUE defaults j to tf_arg(x), returns matrix
  result <- x[1:3, , matrix = TRUE]
  expected <- x[1:3, tf_arg(x), matrix = TRUE]
  expect_identical(result, expected)
})

test_that("existing bracket behavior is preserved", {
  set.seed(42)
  x <- tf_rgp(5, arg = 1:5)

  # x[i] still returns a tf subset
  sub <- x[1:3]
  expect_s3_class(sub, "tfd")
  expect_length(sub, 3)

  # x[i, j] still returns a matrix by default
  result <- x[1:3, c(1, 3, 5)]
  expect_true(is.matrix(result))
  expect_equal(dim(result), c(3, 3))

  # x[i, j, matrix = FALSE] still returns list of data.frames
  result <- x[1:3, c(1, 3, 5), matrix = FALSE]
  expect_true(is.list(result))
  expect_length(result, 3)
  expect_s3_class(result[[1]], "data.frame")
})

test_that("x[i, j] with names matching rbind() formals (#322)", {
  y <- tfd(rbind(1:3, 4:6), arg = 1:3)
  names(y) <- c("deparse.level", "make.row.names")
  yb <- tfb(
    tfd(rbind(1:5, c(6, 9, 7, 8, 10)), arg = 1:5),
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  names(yb) <- names(y)
  for (f in list(y, yb)) {
    m <- f[, 1:3]
    expect_identical(dim(m), c(2L, 3L))
    expect_identical(rownames(m), names(y))
    expect_identical(colnames(m), c("1", "2", "3"))
    # same values as for the unnamed object
    m_ref <- setNames(f, NULL)[, 1:3]
    expect_null(rownames(m_ref))
    expect_identical(unname(m), unname(m_ref))
  }
  expect_equal(
    unname(y[, 1:3]),
    structure(rbind(c(1, 2, 3), c(4, 5, 6)), arg = 1:3)
  )
  # spline: independent reference from basis rows %*% coefficients
  X <- attr(yb, "basis")(1:3)
  expect_equal(
    unname(yb[, 1:3]),
    structure(
      unname(rbind(drop(X %*% coef(yb)[[1]]), drop(X %*% coef(yb)[[2]]))),
      arg = 1:3
    )
  )
  # tf_mv: component names matching cbind() formals, matrix i
  set.seed(322)
  mv <- tfd_mv(list(deparse.level = tf_rgp(2), make.row.names = tf_rgp(2)))
  at <- mv[cbind(1:2, c(0, 0.5))]
  expect_identical(dim(at), c(2L, 2L))
  expect_identical(colnames(at), c("deparse.level", "make.row.names"))
  mv_ref <- tfd_mv(setNames(tf_components(mv), c("u", "v")))
  at_ref <- mv_ref[cbind(1:2, c(0, 0.5))]
  expect_identical(colnames(at_ref), c("u", "v"))
  expect_identical(unname(at), unname(at_ref))
  expect_identical(at[, "deparse.level"], at_ref[, "u"])
  expect_identical(at[, "make.row.names"], at_ref[, "v"])
  # independent reference: scalar evaluation per (curve, arg) pair
  pairs <- list(c(1, 0), c(2, 0.5))
  for (comp in c("deparse.level", "make.row.names")) {
    expected <- map_dbl(pairs, \(p) {
      tf_evaluate(tf_component(mv, comp)[p[1]], arg = p[2])[[1]]
    })
    expect_equal(unname(at[, comp]), expected)
  }
})
