test_that("fwise summaries work for tfd_reg", {
  x <- tf_rgp(3, arg = seq(0, 5, length.out = 101))
  # use non-unit length to verify scaling
  x_clamp <- (x - tf_fmin(x)) / (tf_fmax(x) - tf_fmin(x))
  expect_equal(tf_fmin(x_clamp), c(0, 0, 0), ignore_attr = TRUE)
  expect_equal(tf_fmax(x_clamp), c(1, 1, 1), ignore_attr = TRUE)

  x_std <- (x - tf_fmean(x)) / tf_fsd(x)
  expect_equal(tf_fmean(x_std), c(0, 0, 0), ignore_attr = TRUE)
  expect_equal(tf_fsd(x_std), c(1, 1, 1), ignore_attr = TRUE)

  expect_equal(tf_crosscov(x, x), tf_fvar(x))
  expect_equal(tf_crosscor(x, -x), c(-1, -1, -1), ignore_attr = TRUE)
})

test_that("fwise summaries work for tfd_irreg", {
  set.seed(1221)
  x <- tf_rgp(3, arg = 201L) |>
    tf_jiggle() |>
    tfd(evaluator = tf_approx_fill_extend)

  x_clamp <- (x - tf_fmin(x)) / (tf_fmax(x) - tf_fmin(x))
  expect_equal(tf_fmin(x_clamp), c(0, 0, 0), ignore_attr = TRUE)
  expect_equal(tf_fmax(x_clamp), c(1, 1, 1), ignore_attr = TRUE)

  x_std <- (x - tf_fmean(x)) / tf_fsd(x)
  expect_equal(
    tf_fmean(x_std),
    c(0, 0, 0),
    ignore_attr = TRUE,
    tolerance = 0.01
  )
  expect_equal(tf_fsd(x_std), c(1, 1, 1), ignore_attr = TRUE, tolerance = 0.01)

  expect_equal(tf_crosscov(x, x), tf_fvar(x))
  expect_equal(tf_crosscor(x, -x), c(-1, -1, -1), ignore_attr = TRUE)
})

test_that("fwise summaries work for tfb_spline", {
  suppressMessages(x <- tf_rgp(3) |> tfb(k = 35))

  x_clamp <- ((x - tf_fmin(x)) / (tf_fmax(x) - tf_fmin(x))) |>
    suppressWarnings()
  expect_equal(
    tf_fmin(x_clamp),
    c(0, 0, 0),
    ignore_attr = TRUE,
    tolerance = 0.001
  )
  expect_equal(tf_fmax(x_clamp), c(1, 1, 1), ignore_attr = TRUE)

  x_std <- ((x - tf_fmean(x)) / tf_fsd(x)) |> suppressWarnings()
  expect_equal(tf_fmean(x_std), c(0, 0, 0), ignore_attr = TRUE)
  expect_equal(
    tf_fsd(x_std) |> suppressWarnings(),
    c(1, 1, 1),
    ignore_attr = TRUE
  )

  expect_equal(tf_crosscov(x, x), tf_fvar(x))
})

test_that("fwise summaries work for tfb_fpc", {
  set.seed(1212)
  x <- (tf_rgp(20, arg = 501L) |> tfb_fpc(k = 10, pve = 0.999))[1:3]

  x_clamp <- ((x - tf_fmin(x)) / (tf_fmax(x) - tf_fmin(x))) |>
    suppressWarnings()
  expect_equal(
    tf_fmin(x_clamp),
    c(0, 0, 0),
    ignore_attr = TRUE,
    tolerance = 0.05
  ) #!! uh oh
  expect_equal(
    tf_fmax(x_clamp),
    c(1, 1, 1),
    ignore_attr = TRUE,
    tolerance = 0.05
  ) #!! uh oh

  x_std <- ((x - tf_fmean(x)) / tf_fsd(x)) |> suppressWarnings()
  expect_equal(
    tf_fmean(x_std),
    c(0, 0, 0),
    ignore_attr = TRUE,
    tolerance = 0.05
  ) #!! uh oh
  expect_equal(tf_fsd(x_std), c(1, 1, 1), ignore_attr = TRUE, tolerance = 0.05) #!! uh oh

  expect_equal(tf_crosscov(x, x), tf_fvar(x))
})

test_that("function-wise scalar summaries work componentwise for tf_mv", {
  x <- tfd(rbind(c(0, 1, 2), c(1, 2, 3)), arg = 0:2)
  y <- tfd(rbind(c(0, 2, 4), c(2, 4, 6)), arg = 0:2)
  fm <- tfd_mv(list(x = x, y = y))
  names(fm) <- c("a", "b")

  expected_mean <- cbind(x = tf_fmean(fm$x), y = tf_fmean(fm$y))
  expected_var <- cbind(x = tf_fvar(fm$x), y = tf_fvar(fm$y))
  expected_sd <- cbind(x = tf_fsd(fm$x), y = tf_fsd(fm$y))
  rownames(expected_var) <- names(fm)
  rownames(expected_sd) <- names(fm)

  expect_equal(tf_fmean(fm), expected_mean)
  expect_equal(tf_fvar(fm), expected_var)
  expect_equal(tf_fsd(fm), expected_sd)

  custom_arg <- seq(0, 2, length.out = 5)
  expect_equal(
    tf_fmean(fm, arg = custom_arg),
    cbind(
      x = tf_fmean(fm$x, arg = custom_arg),
      y = tf_fmean(fm$y, arg = custom_arg)
    )
  )
})

test_that("function-wise scalar summaries use per-component args for tf_mv", {
  x_arg <- seq(0, 1, length.out = 3)
  y_arg <- seq(0, 1, length.out = 5)
  x <- tfd(rbind(a = x_arg, b = x_arg^2), arg = x_arg)
  y <- tfd(rbind(a = sin(y_arg), b = cos(y_arg)), arg = y_arg)
  fm <- tfd_mv(list(x = x, y = y))

  expected <- cbind(x = tf_fmean(x), y = tf_fmean(y))
  expected_var <- cbind(x = tf_fvar(x), y = tf_fvar(y))
  expected_sd <- cbind(x = tf_fsd(x), y = tf_fsd(y))
  rownames(expected) <- names(fm)
  rownames(expected_var) <- names(fm)
  rownames(expected_sd) <- names(fm)

  expect_equal(tf_fmean(fm), expected)
  expect_equal(tf_fvar(fm), expected_var)
  expect_equal(tf_fsd(fm), expected_sd)
})

test_that("tf_fwise works componentwise for tf_mv", {
  x <- tfd(rbind(c(0, 1, 2), c(1, 2, 3)), arg = 0:2)
  y <- tfd(rbind(c(0, 2, 4), c(2, 4, 6)), arg = 0:2)
  fm <- tfd_mv(list(x = x, y = y))
  names(fm) <- c("a", "b")

  out <- tf_fwise(fm, \(df) max(df$value))

  expect_named(out, c("a", "b"))
  expect_named(out[[1]], c("x", "y"))
  expect_equal(
    out,
    list(
      a = list(
        x = tf_fwise(fm$x, \(df) max(df$value))[[1]],
        y = tf_fwise(fm$y, \(df) max(df$value))[[1]]
      ),
      b = list(
        x = tf_fwise(fm$x, \(df) max(df$value))[[2]],
        y = tf_fwise(fm$y, \(df) max(df$value))[[2]]
      )
    )
  )
})

test_that("tf_crosscov/tf_crosscor recycle a single function for per-function args", {
  set.seed(318)
  x <- tf_rgp(3) |> tf_jiggle() |> tfd(evaluator = tf_approx_fill_extend)
  y <- tf_rgp(3)
  for (f in list(tf_crosscov, tf_crosscor)) {
    expect_equal(
      f(x, y[1]),
      c(f(x[1], y[1]), f(x[2], y[1]), f(x[3], y[1])),
      ignore_attr = TRUE
    )
    expect_equal(
      f(y[1], x),
      c(f(y[1], x[1]), f(y[1], x[2]), f(y[1], x[3])),
      ignore_attr = TRUE
    )
  }
})

# direct trapezoid-rule computation of function-wise (cross-)moments from
# evaluations, independent of tf_integrate()/tf_fmean()
fwise_moments_oracle <- function(x, y, arg) {
  arg <- if (is.list(arg)) arg else rep(list(arg), max(length(x), length(y)))
  evaluate <- function(f) {
    if (length(f) == 1) {
      return(lapply(arg, \(a) tf_evaluate(f, arg = a)[[1]]))
    }
    tf_evaluate(f, arg = arg)
  }
  vx <- evaluate(x)
  vy <- evaluate(y)
  t(mapply(
    \(a, ex, ey) {
      w <- (c(diff(a), 0) + c(0, diff(a))) / 2
      len <- diff(range(a))
      cx <- ex - sum(w * ex) / len
      cy <- ey - sum(w * ey) / len
      c(
        cov = sum(w * cx * cy) / len,
        cor = sum(w * cx * cy) / sqrt(sum(w * cx^2) * sum(w * cy^2)),
        mean_x = sum(w * ex) / len,
        var_x = sum(w * cx^2) / len
      )
    },
    arg,
    vx,
    vy
  ))
}

test_that("tf_crosscov/tf_crosscor/tf_fvar give hand-computed values", {
  arg <- c(0, 0.5, 1)
  x <- tfd(arg, arg = arg)
  y <- tfd(2 * arg, arg = arg)
  expect_equal(tf_fvar(x), 0.125, ignore_attr = TRUE)
  expect_equal(tf_fvar(y), 0.5, ignore_attr = TRUE)
  expect_equal(tf_crosscov(x, y), 0.25, ignore_attr = TRUE)
  expect_equal(tf_crosscor(x, y), 1, ignore_attr = TRUE)
})

test_that("function-wise moments of tfb use each function's own arg (#318)", {
  set.seed(3181)
  xi <- tf_rgp(3) |> tf_jiggle() |> tfd(evaluator = tf_approx_fill_extend)
  yb <- suppressMessages(tfb(tf_rgp(3), k = 10))
  arg_i <- tf_arg(xi)
  oracle <- fwise_moments_oracle(xi, yb, arg_i)
  expect_equal(tf_crosscov(xi, yb), oracle[, "cov"], ignore_attr = TRUE)
  expect_equal(tf_crosscor(xi, yb), oracle[, "cor"], ignore_attr = TRUE)
  oracle_1 <- fwise_moments_oracle(xi, yb[1], arg_i)
  expect_equal(tf_crosscov(xi, yb[1]), oracle_1[, "cov"], ignore_attr = TRUE)
  expect_equal(tf_crosscor(xi, yb[1]), oracle_1[, "cor"], ignore_attr = TRUE)
  # tf_fmean / tf_fvar of a tfb on per-function arg
  oracle_y <- fwise_moments_oracle(yb, yb, arg_i)
  expect_equal(
    tf_fmean(yb, arg = arg_i),
    oracle_y[, "mean_x"],
    ignore_attr = TRUE
  )
  expect_equal(
    tf_fvar(yb, arg = arg_i),
    oracle_y[, "var_x"],
    ignore_attr = TRUE
  )
  # arg on a subinterval of the domain
  arg_sub <- seq(0.2, 0.8, length.out = 31)
  oracle_sub <- fwise_moments_oracle(yb, rev(yb), arg_sub)
  expect_equal(
    tf_crosscov(yb, rev(yb), arg = arg_sub),
    oracle_sub[, "cov"],
    ignore_attr = TRUE
  )
  expect_equal(
    tf_fvar(yb, arg = arg_sub),
    oracle_sub[, "var_x"],
    ignore_attr = TRUE
  )
})

test_that("tf_crosscov/tf_crosscor handle empty inputs and equal domains", {
  set.seed(3182)
  x <- tf_rgp(2)
  expect_identical(tf_crosscov(x[1], x[0]), numeric(0))
  expect_identical(tf_crosscor(x[0], x[1]), numeric(0))
  # integer and double domain endpoints are the same domain
  expect_equal(
    tf_crosscov(tfd(0:2, arg = 0:2), tfd(c(0, 1, 2), arg = c(0, 1, 2))),
    tf_fvar(tfd(0:2, arg = 0:2)),
    ignore_attr = TRUE
  )
  expect_error(
    tf_crosscov(x, tf_rgp(2, arg = seq(0, 2, length.out = 21))),
    "same domain"
  )
})

test_that("function-wise moments agree for equivalent forms of arg (#318)", {
  set.seed(3185)
  yb <- suppressMessages(tfb(tf_rgp(3), k = 10))
  a <- c(0, 0.13, 0.2, 0.38, 0.51, 0.7, 0.83, 1)
  for (f in list(tf_fmean, tf_fvar)) {
    ref <- f(yb, arg = a)
    expect_equal(f(yb, arg = list(a)), ref)
    expect_equal(f(yb, arg = rep(list(a), 3)), ref)
  }
  for (f in list(tf_crosscov, tf_crosscor)) {
    ref <- f(yb, rev(yb), arg = a)
    expect_equal(f(yb, rev(yb), arg = list(a)), ref)
    expect_equal(f(yb, rev(yb), arg = rep(list(a), 3)), ref)
  }
  # also for an antiderivative basis, whose values depend on the evaluation
  # grid (#328)
  g <- seq(0, 1, length.out = 11)
  x <- tfd(rbind(sin(2 * pi * g), cos(2 * pi * g), sin(3 * pi * g)), arg = g)
  z <- suppressMessages(
    tf_derive(tfb(x, bs = "cr", k = 6, penalized = FALSE), order = -1)
  )
  for (f in list(tf_fmean, tf_fvar)) {
    expect_equal(f(z, arg = rep(list(a), 3)), f(z, arg = a))
  }
  for (f in list(tf_crosscov, tf_crosscor)) {
    expect_equal(f(z, rev(z), arg = rep(list(a), 3)), f(z, rev(z), arg = a))
  }
  # empty FPC prototype with explicit arg
  p <- suppressMessages(tfb_fpc(NULL, domain = c(0, 1)))
  expect_identical(tf_fmean(p, arg = c(0, 0.5, 1)), numeric(0))
  expect_identical(tf_fvar(p, arg = c(0, 0.5, 1)), numeric(0))
})
