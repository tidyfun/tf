# Create test data
grid <- seq(0, 1, length.out = 21)
lin <- -3:3 * tfd(grid, grid)
parallel <- 0:4 + tfd(0 * grid, grid)

# Create irregular data
lin_irreg <- {
  tmp <- as.matrix(lin)
  tmp[1:3, 1] <- NA
  tfd(tmp)
}
lin_too_irreg <- lin_irreg |> tf_jiggle() #no common gridpoints --> most summaries will be empty

# NA values
lin_na <- c(lin, NA)

lin_b <- tfb(lin, k = 5) |> suppressMessages()
parallel_b <- tfb(parallel, k = 5) |> suppressMessages()

test_that("mean.tf works correctly", {
  mean_lin <- colMeans(as.matrix(lin))

  # Test regular tfd
  mean_lin_tf <- mean(lin)
  expect_s3_class(mean_lin_tf, "tfd")
  expect_equal(tf_evaluations(mean_lin_tf)[[1]], mean_lin, ignore_attr = TRUE)

  # Test irregular tfd
  expect_warning(mean(lin_irreg), "irregular")
  mean_lin_irreg <- mean(lin_irreg) |> suppressWarnings()
  expect_s3_class(mean_lin_irreg, "tfd_irreg")

  mean_lin_irreg <- mean(lin_irreg, na.rm = TRUE)
  expect_equal(
    tf_evaluations(mean_lin_irreg)[[1]],
    mean_lin,
    ignore_attr = TRUE
  )

  expect_warning(mean(lin_too_irreg), "NA")
  mean_lin_too_irreg <- mean(lin_too_irreg) |> suppressWarnings()
  expect_true(is.na(mean_lin_too_irreg))

  # Test tfd with NA
  expect_warning(mean(lin_na), "NA")
  mean_lin_na <- suppressWarnings(mean(lin_na))
  expect_s3_class(mean_lin_na, "tfd")
  expect_true(is.na(mean_lin_na))
  expect_equal(mean(lin_na, na.rm = TRUE), mean(lin))

  # Test tfb
  mean_lin_b <- mean(lin_b)
  expect_s3_class(mean_lin_b, "tfb")
  expect_equal(
    tf_evaluations(mean_lin_b)[[1]],
    mean_lin,
    tolerance = 1e-10,
    ignore_attr = TRUE
  )
})

test_that("summary.tf works correctly", {
  # Test on tfd
  parallel_summary <- summary(parallel)
  expect_s3_class(parallel_summary, "tfd")
  expect_length(parallel_summary, 6) # min, lower_mid, median, mean, upper_mid, max

  # Verify names
  expect_named(
    parallel_summary,
    c("min", "lower_mid", "median", "mean", "upper_mid", "max")
  )

  # Verify specific values
  # Min should be the first function (0 + grid)
  expect_equal(
    tf_evaluations(parallel_summary)[["min"]],
    tf_evaluations(parallel)[[1]],
    ignore_attr = TRUE
  )

  # Max should be the last function (4 + grid)
  expect_equal(
    tf_evaluations(parallel_summary)[["max"]],
    tf_evaluations(parallel)[[5]],
    ignore_attr = TRUE
  )

  # Mean should match manual calculation
  expect_equal(
    tf_evaluations(parallel_summary)[["mean"]],
    colMeans(as.matrix(parallel)),
    ignore_attr = TRUE
  )

  # Median should be the middle function (2 + grid)
  expect_equal(
    tf_evaluations(parallel_summary)[["median"]],
    tf_evaluations(parallel)[[3]],
    ignore_attr = TRUE
  )
  expect_equal(
    tf_evaluations(parallel_summary)[["lower_mid"]],
    tf_evaluations(parallel)[[2]],
    ignore_attr = TRUE
  )
  expect_equal(
    tf_evaluations(parallel_summary)[["upper_mid"]],
    tf_evaluations(parallel)[[4]],
    ignore_attr = TRUE
  )

  # NAs don't affect summary:
  expect_equal(summary(parallel), summary(c(parallel, NA)))

  # Test on tfb
  parallel_b_summary <- summary(parallel_b)
  expect_s3_class(parallel_b_summary, "tfb")
  expect_length(parallel_b_summary, 6)

  # Min should be the first function (0 + grid)
  expect_equal(
    tf_evaluations(parallel_b_summary)[["min"]],
    tf_evaluations(parallel_b)[[1]],
    ignore_attr = TRUE
  )

  # Max should be the last function (4 + grid)
  expect_equal(
    tf_evaluations(parallel_b_summary)[["max"]],
    tf_evaluations(parallel_b)[[5]],
    ignore_attr = TRUE
  )

  # Mean should match manual calculation
  expect_equal(
    tf_evaluations(parallel_b_summary)[["mean"]],
    colMeans(as.matrix(parallel_b)),
    ignore_attr = TRUE
  )

  # Median should be the middle function (2 + grid)
  expect_equal(
    tf_evaluations(parallel_b_summary)[["median"]],
    tf_evaluations(parallel_b)[[3]],
    ignore_attr = TRUE
  )
})

# see test-depth.R for median

test_that("cum* functions work for tfd objects", {
  # Test cumsum on tfd
  lin_cumsum <- cumsum(lin)
  expect_s3_class(lin_cumsum, "tfd")
  expect_length(lin_cumsum, length(lin))

  # Verify results match manual calculation
  lin_matrix <- as.matrix(lin)
  expected_cumsum <- apply(lin_matrix, 2, cumsum)
  for (i in seq_along(lin)) {
    expect_equal(
      tf_evaluations(lin_cumsum[i])[[1]],
      expected_cumsum[i, ],
      ignore_attr = TRUE
    )
  }

  # Test cummax on tfd
  lin_cummax <- cummax(lin)
  expect_s3_class(lin_cummax, "tfd")
  expect_length(lin_cummax, length(lin))

  # Verify results match manual calculation
  expected_cummax <- apply(lin_matrix, 2, cummax)
  for (i in seq_along(lin)) {
    expect_equal(
      tf_evaluations(lin_cummax[i])[[1]],
      expected_cummax[i, ],
      ignore_attr = TRUE
    )
  }

  # Test with NA values
  lin_na <- c(lin, NA)
  expect_warning(cumsum(lin_na))
  lin_na_cumsum <- suppressWarnings(cumsum(lin_na))

  # First elements should still be calculated
  for (i in seq_along(lin)) {
    expect_equal(
      tf_evaluations(lin_na_cumsum[i])[[1]],
      expected_cumsum[i, ],
      ignore_attr = TRUE
    )
  }
})

test_that("cum* functions work for tfb objects", {
  # Test cumsum on tfb
  lin_b_cumsum <- cumsum(lin_b)
  expect_s3_class(lin_b_cumsum, "tfb")
  expect_length(lin_b_cumsum, length(lin_b))

  # Verify results match manual calculation
  lin_b_matrix <- as.matrix(lin_b)
  expected_cumsum <- apply(lin_b_matrix, 2, cumsum)
  for (i in seq_along(lin_b)) {
    expect_equal(
      tf_evaluations(lin_b_cumsum[i])[[1]],
      expected_cumsum[i, ],
      ignore_attr = TRUE
    )
  }

  # Test cummax on tfd
  lin_b_cummax <- cummax(lin_b)
  expect_s3_class(lin_b_cummax, "tfb")
  expect_length(lin_b_cummax, length(lin_b))

  # Verify results match manual calculation
  expected_cummax <- apply(lin_b_matrix, 2, cummax)
  for (i in seq_along(lin_b)) {
    expect_equal(
      tf_evaluations(lin_b_cummax[i])[[1]],
      expected_cummax[i, ],
      ignore_attr = TRUE
    )
  }

  # # Test with NA values
  # lin_b_na <- c(lin_b, NA_real_*lin_b[1])
  # expect_warning(cumsum(lin_b_na))
  # lin_b_na_cumsum <- suppressWarnings(cumsum(lin_b_na))
  #
  #
  # # First elements should still be calculated
  # for (i in seq_along(lin_b)) {
  #   expect_equal(
  #     tf_evaluations(lin_b_na_cumsum[i])[[1]],
  #     expected_cumsum[i, ],
  #     ignore_attr = TRUE
  #   )
  # }
})

test_that("sd/var return visibly for tfb (#250)", {
  xb <- suppressWarnings(tfb(tf_rgp(5), verbose = FALSE))
  expect_true(withVisible(sd(xb))$visible)
  expect_true(withVisible(var(xb))$visible)
})

test_that("Summary.tf error messages do not crash cli (#247)", {
  x <- tf_rgp(3)
  expect_error(all(x), "not defined")
  expect_error(any(x), "not defined")
  # prod is a Summary-group generic but should not land in the error branch
  expect_no_error(prod(x))
})

test_that("fivenum(na.rm = TRUE) on an all-NA vector returns NA entries", {
  f <- tf_rgp(3)
  f[1:3] <- NA
  fn <- fivenum(f, na.rm = TRUE)
  expect_true(all(is.na(fn)))
  expect_equal(
    names(fn),
    c("min", "lower_hinge", "median", "upper_hinge", "max")
  )
})

test_that("Summary ops ignore names of tf operands (#322)", {
  set.seed(322)
  x <- tf_rgp(3, arg = 11L)
  y <- tf_rgp(3, arg = 11L)
  ref_sum <- sum(x, y)
  expect_equal(
    unname(tf_evaluations(ref_sum)),
    list(unname(colSums(rbind(as.matrix(x), as.matrix(y)))))
  )
  expect_identical(sum(x, recursive = y), ref_sum)
  expect_identical(sum(x, use.names = y), ref_sum)
  expect_identical(sum(a = x, b = y), ref_sum)
  expect_identical(max(a = x, b = y), max(x, y))
  expect_identical(prod(x, deparse.level = y), prod(x, y))
  # control arguments still work
  x_na <- x
  x_na[2] <- NA
  expect_identical(sum(a = x_na, na.rm = TRUE), sum(x_na, na.rm = TRUE))
  expect_identical(
    tf_evaluations(sum(x_na, na.rm = TRUE)),
    tf_evaluations(sum(x[c(1, 3)]))
  )
  # tf_mv
  mv <- tfd_mv(list(u = x, v = y))
  ref_mv <- sum(mv, mv)
  expect_identical(tf_component(ref_mv, "v"), sum(y, y))
  expect_identical(sum(mv, recursive = mv), ref_mv)
  expect_identical(sum(a = mv, b = mv), ref_mv)
  expect_identical(sum(mv, use.names = mv), ref_mv)
  mv_na <- mv
  suppressWarnings(mv_na[2] <- NA)
  expect_identical(sum(a = mv_na, na.rm = TRUE), sum(mv_na, na.rm = TRUE))
  for (comp in c("u", "v")) {
    expect_equal(
      tf_evaluations(tf_component(sum(a = mv_na, na.rm = TRUE), comp)),
      tf_evaluations(tf_component(sum(mv[c(1, 3)]), comp))
    )
  }
})

test_that("tf operands named like formals of internal helpers (#322)", {
  y <- tfd(rbind(1:6, 7:12))
  yb <- tfb(y, k = 4, penalized = FALSE, verbose = FALSE)
  operand_names <- c(
    "verbose",
    "op",
    "eval",
    ".ptype",
    ".name_repair",
    "recursive",
    "use.names",
    "deparse.level"
  )
  for (nm in operand_names) {
    named <- setNames(list(y, y), c("", nm))
    # sum(y, y) = 2 * (1:6 + 7:12); before #322 e.g. sum(y, verbose = y)
    # silently returned sum(y)
    expect_equal(
      unname(tf_evaluations(do.call(sum, named))),
      list(c(16, 20, 24, 28, 32, 36)),
      info = nm
    )
    named_b <- setNames(list(yb, yb), c("", nm))
    expect_equal(
      unname(tf_evaluations(do.call(sum, named_b))),
      list(c(16, 20, 24, 28, 32, 36)),
      tolerance = 1e-8,
      info = nm
    )
    # pointwise min / range
    lower <- setNames(list(y, y - 10), c("", nm))
    upper <- setNames(list(y, y + 10), c("", nm))
    expect_equal(
      unname(tf_evaluations(do.call(min, lower))),
      list(-9:-4 + 0),
      info = nm
    )
    expect_equal(
      unname(tf_evaluations(do.call(range, upper))),
      list(1:6 + 0, 17:22 + 0),
      info = nm
    )
  }
})

test_that("pointwise summaries of crossing curves with named operands (#322)", {
  x <- tfd(c(0, 0, 6, 0, 0, 0))
  y <- tfd(rep(2, 6))
  expected <- list(
    sum = list(c(2, 2, 8, 2, 2, 2)),
    prod = list(c(0, 0, 12, 0, 0, 0)),
    min = list(c(0, 0, 2, 0, 0, 0)),
    max = list(c(2, 2, 6, 2, 2, 2)),
    range = list(c(0, 0, 2, 0, 0, 0), c(2, 2, 6, 2, 2, 2))
  )
  operand_names <- c(
    "",
    "verbose",
    "op",
    "eval",
    "recursive",
    "use.names",
    "deparse.level",
    ".ptype",
    ".name_repair"
  )
  for (op in names(expected)) {
    for (nm in operand_names) {
      res <- do.call(op, setNames(list(x, y), c("", nm)))
      expect_s3_class(res, "tfd_reg")
      expect_null(names(res))
      expect_length(res, length(expected[[op]]))
      expect_equal(tf_arg(res), 1:6)
      expect_equal(
        unname(tf_evaluations(res)),
        expected[[op]],
        info = paste(op, nm)
      )
    }
  }
  # control arguments keep their meaning
  x_na <- c(x, NA)
  expect_equal(
    tf_evaluations(sum(x_na, y, na.rm = TRUE)),
    list(c(2, 2, 8, 2, 2, 2))
  )
  irreg <- tfd(list(c(1, 2, 3), c(4, 5)), arg = list(1:3, c(1, 3)))
  expect_warning(sum(irreg), "irregular")
  expect_no_warning(res <- sum(irreg, verbose = FALSE))
  expect_equal(tf_evaluations(res), list(c(5, 8)))
  expect_identical(tf_arg(res), list(c(1, 3)))
})

test_that("depth-based min / max / range are unchanged by #322", {
  x <- tfd(c(0, 0, 6, 0, 0, 0))
  y <- tfd(rep(2, 6))
  # MHI-based range returns observed curves, the pointwise one does not
  expect_equal(
    tf_evaluations(range(x, y, depth = "MHI")),
    list(c(0, 0, 6, 0, 0, 0), c(2, 2, 2, 2, 2, 2))
  )
  expect_equal(
    tf_evaluations(range(x, y)),
    list(c(0, 0, 2, 0, 0, 0), c(2, 2, 6, 2, 2, 2))
  )
  # outer names reach the depth function, as before
  d <- function(z) match(names(z), c("second", "first"))
  res <- min(first = x, second = y, depth = d)
  expect_length(res, 1)
  expect_equal(tf_evaluations(res), list(c(2, 2, 2, 2, 2, 2)))
  # vec_c() control arguments still apply on the depth path
  res <- max(x, depth = "MHI", .ptype = y)
  expect_length(res, 1)
  expect_equal(tf_evaluations(res), list(c(0, 0, 6, 0, 0, 0)))
  expect_s3_class(max(x, depth = "MHI"), "tfd_reg")
  expect_s3_class(max(x, depth = "MHI", .ptype = as.tfd_irreg(x)), "tfd_irreg")
})

test_that("pointwise summaries don't evaluate language operands (#322)", {
  # a quoted call is forwarded to the pointwise `sum()` and evaluated there,
  # once per arg value (as before #322), not once up front
  set.seed(322)
  draws <- as.numeric(replicate(6, sample.int(1e6, 1)))
  set.seed(322)
  res <- sum(tfd(rep(0, 6)), quote(sample.int(1e6, 1)))
  expect_equal(tf_evaluations(res), list(draws))
  expect_gt(length(unique(draws)), 1)
  # error calls don't carry deparsed tf objects
  err <- tryCatch(sum(tfd(rep(0, 6)), "a"), error = identity)
  expect_lt(nchar(paste(deparse(conditionCall(err)), collapse = "")), 50)
})
